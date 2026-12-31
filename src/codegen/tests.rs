use std::{
    net::IpAddr,
    sync::{
        Arc,
        atomic::{AtomicI32, AtomicUsize, Ordering},
    },
};

use crate::{
    Context, Runtime, library,
    load::{FileSpec, FileTree},
    pipeline::Blob,
    runtime::context::{NoCtx, OptCtx},
    source_file, src,
    value::{List, Map, RotoString, Val, Verdict},
};
use inetnum::{addr::Prefix, asn::Asn};

#[track_caller]
fn compile(f: FileTree) -> Blob<NoCtx> {
    let runtime = Runtime::new();
    compile_with_runtime(f, runtime)
}

#[track_caller]
fn compile_with_runtime<Ctx: OptCtx>(
    f: FileTree,
    runtime: Runtime<Ctx>,
) -> Blob<Ctx> {
    #[cfg(feature = "logger")]
    let _ = env_logger::try_init();

    let res = runtime.compile(f);

    match res {
        Ok(x) => x,
        Err(err) => {
            println!("{err}");
            panic!("Compilation error: see above");
        }
    }
}

#[cfg(all(target_arch = "x86_64", target_os = "linux"))]
mod far_jit_memory {
    use std::{
        io, ptr,
        sync::{Arc, Mutex},
    };

    use cranelift::module::ModuleResult;
    use cranelift_jit::{BranchProtection, JITMemoryKind, JITMemoryProvider};

    #[derive(Default)]
    pub(super) struct AllocationAddresses {
        pub(super) executable: Vec<usize>,
        pub(super) read_only: Vec<usize>,
    }

    struct ReservedAddressSpace {
        base: usize,
        len: usize,
        page_size: usize,
    }

    impl ReservedAddressSpace {
        fn new() -> Self {
            let page_size =
                usize::try_from(unsafe { libc::sysconf(libc::_SC_PAGESIZE) })
                    .unwrap();
            let len = (i32::MAX as usize)
                .checked_add(16 * 1024 * 1024)
                .unwrap()
                .next_multiple_of(page_size);
            let mapping = unsafe {
                libc::mmap(
                    ptr::null_mut(),
                    len,
                    libc::PROT_NONE,
                    libc::MAP_PRIVATE
                        | libc::MAP_ANONYMOUS
                        | libc::MAP_NORESERVE,
                    -1,
                    0,
                )
            };
            assert_ne!(mapping, libc::MAP_FAILED);
            Self {
                base: mapping.addr(),
                len,
                page_size,
            }
        }
    }

    impl Drop for ReservedAddressSpace {
        fn drop(&mut self) {
            let result = unsafe {
                libc::munmap(self.base as *mut libc::c_void, self.len)
            };
            assert_eq!(result, 0);
        }
    }

    #[derive(Clone, Copy)]
    enum FinalProtection {
        Executable,
        Immutable,
        Mutable,
    }

    struct Allocation {
        addr: usize,
        len: usize,
        final_protection: FinalProtection,
    }

    /// Places executable and read-only allocations at opposite ends of a
    /// virtual address reservation so they deterministically exceed x86_64's
    /// signed 32-bit relative addressing range.
    pub(super) struct FarMemoryProvider {
        space: ReservedAddressSpace,
        low_offset: usize,
        high_offset: usize,
        allocations: Vec<Allocation>,
        addresses: Arc<Mutex<AllocationAddresses>>,
    }

    impl FarMemoryProvider {
        pub(super) fn new() -> (Self, Arc<Mutex<AllocationAddresses>>) {
            let space = ReservedAddressSpace::new();
            let high_offset = space.len;
            let addresses =
                Arc::new(Mutex::new(AllocationAddresses::default()));
            (
                Self {
                    space,
                    low_offset: 0,
                    high_offset,
                    allocations: Vec::new(),
                    addresses: Arc::clone(&addresses),
                },
                addresses,
            )
        }

        fn allocate_at(
            &mut self,
            size: usize,
            align: u64,
            high: bool,
            final_protection: FinalProtection,
        ) -> io::Result<*mut u8> {
            assert!(usize::try_from(align).unwrap() <= self.space.page_size);
            let len = size
                .next_multiple_of(self.space.page_size)
                .max(self.space.page_size);
            let addr = if high {
                self.high_offset -= len;
                self.space.base + self.high_offset
            } else {
                let addr = self.space.base + self.low_offset;
                self.low_offset += len;
                addr
            };
            assert!(self.low_offset <= self.high_offset);
            let result = unsafe {
                libc::mprotect(
                    addr as *mut libc::c_void,
                    len,
                    libc::PROT_READ | libc::PROT_WRITE,
                )
            };
            assert_eq!(result, 0);
            self.allocations.push(Allocation {
                addr,
                len,
                final_protection,
            });
            Ok(addr as *mut u8)
        }
    }

    impl JITMemoryProvider for FarMemoryProvider {
        fn allocate(
            &mut self,
            size: usize,
            align: u64,
            kind: JITMemoryKind,
        ) -> io::Result<*mut u8> {
            let (high, final_protection) = match kind {
                JITMemoryKind::Executable => {
                    (false, FinalProtection::Executable)
                }
                JITMemoryKind::ReadOnly => (true, FinalProtection::Immutable),
                JITMemoryKind::Writable => (false, FinalProtection::Mutable),
            };
            let ptr =
                self.allocate_at(size, align, high, final_protection)?;
            let mut addresses = self.addresses.lock().unwrap();
            match kind {
                JITMemoryKind::Executable => {
                    addresses.executable.push(ptr.addr())
                }
                JITMemoryKind::ReadOnly => {
                    addresses.read_only.push(ptr.addr())
                }
                JITMemoryKind::Writable => {}
            }
            Ok(ptr)
        }

        unsafe fn free_memory(&mut self) {
            self.allocations.clear();
        }

        fn finalize(
            &mut self,
            _branch_protection: BranchProtection,
        ) -> ModuleResult<()> {
            for allocation in &self.allocations {
                let protection = match allocation.final_protection {
                    FinalProtection::Executable => {
                        libc::PROT_READ | libc::PROT_EXEC
                    }
                    FinalProtection::Immutable => libc::PROT_READ,
                    FinalProtection::Mutable => {
                        libc::PROT_READ | libc::PROT_WRITE
                    }
                };
                let result = unsafe {
                    libc::mprotect(
                        allocation.addr as *mut libc::c_void,
                        allocation.len,
                        protection,
                    )
                };
                assert_eq!(result, 0);
            }
            Ok(())
        }
    }
}

#[cfg(all(target_arch = "x86_64", target_os = "linux"))]
#[test]
/// Exercises the Roto compilation path that originally exposed
/// out-of-range x86_64 symbol-address relocations in Cranelift's JIT.
fn far_jit_data_address() {
    use crate::load::Load;
    let source = src!(
        r#"
        fn main() -> String {
            "far away"
        }
    "#
    );
    let runtime = Runtime::new();
    let (memory_provider, addresses) =
        far_jit_memory::FarMemoryProvider::new();

    let mut package = source
        .load()
        .unwrap()
        .resolve(&runtime)
        .unwrap()
        .parse()
        .unwrap()
        .typecheck(&runtime)
        .unwrap()
        .lower_to_mir()
        .lower_to_lir()
        .codegen_with_memory_provider(Box::new(memory_provider));

    let addresses = addresses.lock().unwrap();
    assert!(
        !addresses.executable.is_empty(),
        "the test program did not allocate executable memory"
    );
    assert!(
        !addresses.read_only.is_empty(),
        "the test program did not allocate read-only memory"
    );
    assert!(
        addresses.executable.iter().any(|executable| {
            addresses.read_only.iter().any(|read_only| {
                executable.abs_diff(*read_only) > i32::MAX as usize
            })
        }),
        "the test memory provider did not exceed the signed 32-bit relative addressing range"
    );
    drop(addresses);

    let main = package.get_function::<fn() -> RotoString>("main").unwrap();
    assert_eq!(main.call(), "far away".into());
}

#[test]
fn unit() {
    let s = src!(
        "
        fn unit_expression() {
            if true {
                ()
            } else {
                ()
            }
        }
    "
    );
    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> ()>("unit_expression")
        .expect("No function found (or mismatched types)");

    f.call();
}

#[test]
fn unit_type() {
    let s = src!(
        "
        fn unit_type() -> () {
            let x: () = ();
            x
        }
    "
    );
    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> ()>("unit_type")
        .expect("No function found (or mismatched types)");

    f.call();
}

#[test]
fn accept() {
    let s = src!(
        "
        filtermap main() {
            accept
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> Verdict<(), ()>>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call();
    assert_eq!(res, Verdict::Accept(()));
}

#[test]
fn accept_with_semicolon() {
    let s = src!(
        "
        filtermap main() {
            accept;
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> Verdict<(), ()>>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call();
    assert_eq!(res, Verdict::Accept(()));
}

#[test]
fn reject() {
    let s = src!(
        "
        filtermap main() {
            reject
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> Verdict<(), ()>>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call();
    assert_eq!(res, Verdict::Reject(()));
}

#[test]
fn equal_to_10() {
    let s = src!(
        "
        filtermap main(x: u32) {
            if x == 10 {
                accept
            } else {
                reject
            }
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(u32) -> Verdict<(), ()>>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call(5);
    assert_eq!(res, Verdict::Reject(()));

    let res = f.call(10);
    assert_eq!(res, Verdict::Accept(()));
}

#[test]
fn equal_to_10_with_function() {
    let s = src!(
        "
        fn is_10(x: i32) -> bool {
            x == 10
        }

        filtermap main(x: i32) {
            if is_10(x) {
                accept
            } else {
                reject
            }
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(i32) -> Verdict<(), ()>>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call(5);
    assert_eq!(res, Verdict::Reject(()));

    let res = f.call(10);
    assert_eq!(res, Verdict::Accept(()));
}

#[test]
fn integer_suffix() {
    let s = src!(
        "
        fn main() -> i64 {
            10i64
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> i64>("main")
        .expect("No function found (or mismatched types)");

    assert_eq!(f.call(), 10);
}

#[test]
fn float_suffix_1() {
    let s = src!(
        "
        fn main() -> f32 {
            10f32
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> f32>("main")
        .expect("No function found (or mismatched types)");

    assert_eq!(f.call(), 10.0);
}

#[test]
fn float_suffix_2() {
    let s = src!(
        "
        fn main() -> f32 {
            10.1f32
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> f32>("main")
        .expect("No function found (or mismatched types)");

    assert_eq!(f.call(), 10.1);
}

#[test]
fn float_suffix_3() {
    let s = src!(
        "
        fn main() -> f32 {
            10.1e1f32
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> f32>("main")
        .expect("No function found (or mismatched types)");

    assert_eq!(f.call(), 101.0);
}

#[test]
fn float_literals() {
    for lit in [
        "10000.0",
        "10000.",
        "10000.0f32",
        "10_000.0f32",
        "10__00__0.0__f32",
        "100e2f32",
        "100e___2___f32",
    ] {
        let s = src!(&format!(
            "
            fn main() -> f32 {{
                {lit}
            }}
            "
        ));

        let mut p = compile(s);
        let f = p
            .get_function::<fn() -> f32>("main")
            .expect("No function found (or mismatched types)");

        assert_eq!(f.call(), 10000.0);
    }
}

#[test]
fn integer_underscores() {
    let s = src!(
        "
        fn main() -> i64 {
            10_000
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> i64>("main")
        .expect("No function found (or mismatched types)");

    assert_eq!(f.call(), 10_000);
}

#[test]
fn integer_strange_underscores() {
    let s = src!(
        "
        fn main() -> i64 {
            1_0_0______0_0__
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> i64>("main")
        .expect("No function found (or mismatched types)");

    assert_eq!(f.call(), 10_000);
}

#[test]
fn float_underscores() {
    let s = src!(
        "
        fn main() -> f64 {
            10_000.0
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> f64>("main")
        .expect("No function found (or mismatched types)");

    assert_eq!(f.call(), 10_000.0);
}

#[test]
fn equal_to_10_with_two_functions() {
    let s = src!(
        "
        fn equals(x: u32, y: u32) -> bool {
            x == y
        }

        fn is_10(x: u32) -> bool {
            equals(x, 10)
        }

        filtermap main(x: u32) {
            if is_10(x) {
                accept
            } else if equals(x, 20) {
                accept
            } else {
                reject
            }
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(u32) -> Verdict<(), ()>>("main")
        .expect("No function found (or mismatched types)");

    assert_eq!(f.call(5), Verdict::Reject(()));
    assert_eq!(f.call(10), Verdict::Accept(()));
    assert_eq!(f.call(15), Verdict::Reject(()));
    assert_eq!(f.call(20), Verdict::Accept(()));
}

#[test]
fn negated_literal() {
    let s = src!(
        "
        fn negate() -> i32 {
            -5
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> i32>("negate")
        .expect("No function found (or mismatched types)");
    let res = f.call();
    assert_eq!(res, -5)
}

#[test]
fn negation() {
    let s = src!(
        "
        fn negate(x: i32) -> i32 {
            -x
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(i32) -> i32>("negate")
        .expect("No function found (or mismatched types)");
    let res = f.call(5);
    assert_eq!(res, -5)
}

#[test]
fn inversion() {
    let s = src!(
        "
        filtermap main(x: i32) {
            if !(x == 10) {
                accept
            } else {
                reject
            }
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(i32) -> Verdict<(), ()>>("main")
        .expect("No function found (or mismatched types)");

    for x in 0..20 {
        let res = f.call(x);
        let exp = if x != 10 {
            Verdict::Accept(())
        } else {
            Verdict::Reject(())
        };
        assert_eq!(res, exp, "{x}");
    }
}

#[test]
fn not_not() {
    let s = src!(
        "
        fn main(x: i32) -> bool {
            !!(x == 10)
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(i32) -> bool>("main")
        .expect("No function found (or mismatched types)");

    for x in 0..20 {
        let res = f.call(x);
        assert_eq!(res, x == 10, "{x}");
    }
}

#[test]
fn a_bunch_of_comparisons() {
    let s = src!(
        "
        filtermap main(x: i32) {
            if (
                (x > 10 && x < 20)
                || (x >= 30 && x <= 40)
                || x == 55
            ){
                accept
            } else {
                reject
            }
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(i32) -> Verdict<(), ()>>("main")
        .expect("No function found (or mismatched types)");

    for x in 0..100 {
        #[allow(clippy::manual_range_contains)]
        let expected =
            if (x > 10 && x < 20) || (x >= 30 && x <= 40) || x == 55 {
                Verdict::Accept(())
            } else {
                Verdict::Reject(())
            };

        let res = f.call(x);
        assert_eq!(res, expected);
    }
}

#[test]
fn record() {
    let s = src!(
        "
        record Foo { a: i32, b: i32 }

        filtermap main(x: i32) {
            let foo = Foo { a: x, b: 20 };
            if foo.a == foo.b {
                accept
            } else {
                reject
            }
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(i32) -> Verdict<(), ()>>("main")
        .expect("No function found (or mismatched types)");

    for x in 0..100 {
        let expected = if x == 20 {
            Verdict::Accept(())
        } else {
            Verdict::Reject(())
        };
        let res = f.call(x);
        assert_eq!(res, expected);
    }
}

#[test]
fn record_with_fields_flipped() {
    let s = src!(
        "
        record Foo { a: i32, b: i32 }

        filtermap main(x: i32) {
            // These are flipped, to ensure that the order in which
            // the fields are given doesn't matter:
            let foo = Foo { b: 20, a: x };
            if foo.a == foo.b {
                accept
            } else {
                reject
            }
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(i32) -> Verdict<(), ()>>("main")
        .expect("No function found (or mismatched types)")
        .into_func();

    for x in 0..100 {
        let expected = if x == 20 {
            Verdict::Accept(())
        } else {
            Verdict::Reject(())
        };
        let res = f(x);
        assert_eq!(res, expected);
    }
}

#[test]
fn nested_record() {
    let s = src!(
        "
        record Foo { x: Bar, y: Bar }
        record Bar { a: i32, b: i32 }

        filtermap main(x: i32) {
            let bar = Bar { a: 20, b: x };
            let foo = Foo { x: bar, y: bar };
            if foo.x.a == foo.y.b {
                accept
            } else {
                reject
            }
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(i32) -> Verdict<(), ()>>("main")
        .expect("No function found (or mismatched types)");

    for x in 0..100 {
        let expected = if x == 20 {
            Verdict::Accept(())
        } else {
            Verdict::Reject(())
        };
        let res = f.call(x);
        assert_eq!(res, expected, "for {x}");
    }
}

#[test]
fn misaligned_fields() {
    // A record where the second field should be aligned
    let s = src!(
        "
        record Foo { a: i16, b: i32 }

        filtermap main(x: i32) {
            let foo = Foo { a: 10, b: x };
            if foo.b == 20 {
                accept
            } else {
                reject
            }
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(i32) -> Verdict<(), ()>>("main")
        .expect("No function found (or mismatched types)");

    for x in 0..100 {
        let expected = if x == 20 {
            Verdict::Accept(())
        } else {
            Verdict::Reject(())
        };
        let res = f.call(x);
        assert_eq!(res, expected, "for {x}");
    }
}

#[test]
fn arithmetic() {
    let s = src!(
        "
        filtermap main(x: i32) {
            if x + 10 * 20 < 250 {
                accept
            } else {
                reject
            }
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(i32) -> Verdict<(), ()>>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call(5);
    assert_eq!(res, Verdict::Accept(()));

    let res = f.call(20);
    assert_eq!(res, Verdict::Accept(()));

    let res = f.call(100);
    assert_eq!(res, Verdict::Reject(()));
}

#[test]
fn exp_right_associative() {
    let s = src!("fn main() -> i32 { 2 ** 3 ** 2 }");
    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> i32>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call();
    assert_eq!(res, 512);
}

#[test]
fn call_runtime_function() {
    let s = src!(
        "
        filtermap main(x: u32) {
            if pow(x, 2) > 100 {
                accept
            } else {
                reject
            }
        }
    "
    );

    let rt = Runtime::from_lib(library! {
        fn pow(x: u32, y: u32) -> u32 {
            x.pow(y)
        }
    })
    .unwrap();

    let mut p = compile_with_runtime(s, rt);
    let f = p
        .get_function::<fn(u32) -> Verdict<(), ()>>("main")
        .expect("No function found (or mismatched types)");

    for (value, expected) in
        [(5, Verdict::Reject(())), (11, Verdict::Accept(()))]
    {
        let res = f.call(value);
        assert_eq!(res, expected);
    }
}

#[test]
fn call_runtime_method() {
    let s = src!(
        "
        filtermap main(x: u32) {
            if x.is_even() {
                accept
            } else {
                reject
            }
        }
    "
    );

    let rt = Runtime::from_lib(library! {
        impl u32 {
            fn is_even(self) -> bool {
                self.is_multiple_of(2)
            }
        }
    })
    .unwrap();

    let mut p = compile_with_runtime(s, rt);
    let f = p
        .get_function::<fn(u32) -> Verdict<(), ()>>("main")
        .expect("No function found (or mismatched types)");

    for (value, expected) in
        [(5, Verdict::Reject(())), (10, Verdict::Accept(()))]
    {
        let res = f.call(value);
        assert_eq!(res, expected);
    }
}

#[test]
fn call_generic_runtime_function_with_vtable_and_value() {
    let s = src!(
        "
        fn main(x: u32) -> u64 {
            size_plus_value(x)
        }
    "
    );

    let rt = Runtime::from_lib(library! {
        #[sig = "fn[T](T) -> u64"]
        #[vtables(T)]
        fn size_plus_value(
            vtable: crate::value::VTable,
            v: crate::value::DynVal,
        ) -> u64 {
            // SAFETY: the test only calls this with a `u32`
            let value = unsafe { *(v.0 as *const u32) };
            vtable.size() as u64 + u64::from(value)
        }
    })
    .unwrap();

    let mut p = compile_with_runtime(s, rt);
    let f = p
        .get_function::<fn(u32) -> u64>("main")
        .expect("No function found (or mismatched types)");

    assert_eq!(f.call(5), 9);
}

#[test]
fn int_var() {
    let s = src!(
        "
        filtermap main() {
            accept 32
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> Verdict<i32, ()>>("main")
        .expect("No function found (or mismatched types)");

    assert_eq!(f.call(), Verdict::Accept(32));
}

#[test]
fn issue_52() {
    #[derive(Clone, Hash, PartialEq, Eq, Debug)]
    struct Foo {
        _x: i32,
    }

    let rt = Runtime::from_lib(library! {
        /// A Foo!
        #[clone] type Foo = Val<Foo>;

        impl Val<Foo> {
            fn bar(_x: u32) -> u32 {
                2
            }
        }
    })
    .unwrap();

    let s = src!(
        "
        filtermap main(foo: Foo) {
            Foo.bar(1);
            accept
        }
    "
    );

    let _p = compile_with_runtime(s, rt);
}

#[test]
fn register_with_non_registered_type() {
    #[derive(Clone, Hash, PartialEq, Eq, Debug)]
    struct Foo {
        _x: i32,
    }

    Runtime::from_lib(library! {
        fn bar(_foo: Val<Foo>, _x: u32) {}
    })
    .unwrap_err();
}

#[test]
fn asn() {
    let s = src!(
        "
        filtermap main(x: Asn) {
            if x == AS1000 {
                accept x
            } else {
                reject x
            }
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(Asn) -> Verdict<Asn, Asn>>("main")
        .expect("No function found (or mismatched types)");

    assert_eq!(
        f.call(Asn::from_u32(1000)),
        Verdict::Accept(Asn::from_u32(1000))
    );
    assert_eq!(
        f.call(Asn::from_u32(2000)),
        Verdict::Reject(Asn::from_u32(2000))
    );
}

#[test]
fn mismatched_types() {
    let s = src!(
        "
        filtermap main(x: i32) {
            accept x
        }
    "
    );

    let mut p = compile(s);

    let err = p
        .get_function::<fn(i8) -> Verdict<i8, ()>>("main")
        .unwrap_err();

    eprintln!("{err}");
    assert!(err.to_string().contains("do not match"));
}

#[test]
fn multiply() {
    let s = src!(
        "
        filtermap main(x: u8) {
            if x > 10 {
                accept 2 * x
            } else {
                reject
            }
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(u8) -> Verdict<u8, ()>>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call(20);
    assert_eq!(res, Verdict::Accept(40));
}

#[test]
fn remainder() {
    let s = src!(
        "
        fn remainder(x: u64, y: u64) -> u64 {
            while x > y {
                x = x - y;
            }
            x
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(u64, u64) -> u64>("remainder")
        .expect("No function found (or mismatched types)");

    let res = f.call(55, 10);
    assert_eq!(res, 5);
}

#[test]
fn modulo_signed() {
    let s = src!(
        "
        fn mod(x: i8, y: i8) -> i8 {
            x % y
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(i8, i8) -> i8>("mod")
        .expect("No function found (or mismatched types)");

    for i in i8::MIN..i8::MAX {
        for j in i8::MIN..i8::MAX {
            if j == 0 {
                continue;
            }
            let out = i.wrapping_rem(j);
            let res = f.call(i, j);
            assert_eq!(res, out);
        }
    }
}

#[test]
fn modulo_unsigned() {
    let s = src!(
        "
        fn mod(x: u8, y: u8) -> u8 {
            x % y
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(u8, u8) -> u8>("mod")
        .expect("No function found (or mismatched types)");

    for i in u8::MIN..u8::MAX {
        for j in u8::MIN..u8::MAX {
            if j == 0 {
                continue;
            }
            let out = i % j;
            let res = f.call(i, j);
            assert_eq!(res, out);
        }
    }
}

#[test]
fn factorial() {
    let s = src!(
        "
        fn factorial(x: u64) -> u64 {
            let i = 1;
            let n = 1;
            while i <= x {
                n = n * i;
                i = i + 1;
            }
            n
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(u64) -> u64>("factorial")
        .expect("No function found (or mismatched types)");

    let res = f.call(5);
    assert_eq!(res, 120);
}

#[test]
fn nested_while_loop() {
    let s = src!(
        "
        fn nested_while_loop() -> u64 {
            let res = 0;
            let x = 0;
            while x < 10 {
                let y = 0;
                while y < 10 {
                    res = res + 1;
                    y = y + 1;
                }
                x = x + 1;
            }
            res
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> u64>("nested_while_loop")
        .expect("No function found (or mismatched types)");

    let res = f.call();
    assert_eq!(res, 100);
}

#[test]
fn repeat_string_manually() {
    let s = src!(
        "
        fn repeat(s: String, n: u64) -> String {
            let res = \"\";
            while n > 0 {
                res = res + s;
                n = n - 1;
            }
            res
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(RotoString, u64) -> RotoString>("repeat")
        .expect("No function found (or mismatched types)");

    let res = f.call("foo".into(), 6);
    assert_eq!(res, "foofoofoofoofoofoo".into());
}

#[test]
fn float_mul() {
    let s = src!(
        "
        filtermap main(x: f32) {
            accept 2.0 * x
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(f32) -> Verdict<f32, ()>>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call(20.0);
    assert_eq!(res, Verdict::Accept(40.0));
}

#[test]
fn float_add() {
    let s = src!(
        "
        filtermap main(x: f32) {
            accept 2.0 + x
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(f32) -> Verdict<f32, ()>>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call(20.0);
    assert_eq!(res, Verdict::Accept(22.0));
}

#[test]
fn float_sub() {
    let s = src!(
        "
        filtermap main(x: f32) {
            accept 20.0 - x
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(f32) -> Verdict<f32, ()>>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call(2.0);
    assert_eq!(res, Verdict::Accept(18.0));
}

#[test]
fn float_cmp() {
    let s = src!(
        "
        filtermap main(x: f32) {
            accept x == 20.0
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(f32) -> Verdict<bool, ()>>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call(20.0);
    assert_eq!(res, Verdict::Accept(true));
}

#[test]
fn float_div_zero() {
    let s = src!(
        "
        filtermap main(x: f32) {
            accept x / 0.0
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(f32) -> Verdict<f32, ()>>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call(20.0);
    assert_eq!(res, Verdict::Accept(f32::INFINITY));

    let res = f.call(-20.0);
    assert_eq!(res, Verdict::Accept(-f32::INFINITY));

    let Verdict::Accept(res) = f.call(0.0) else {
        panic!("should have returned accept")
    };
    assert!(res.is_nan());
}

#[test]
fn float_floor() {
    let s = src!("fn floor(x: f32) -> f32 { x.floor() }");
    let mut p = compile(s);
    let f = p
        .get_function::<fn(f32) -> f32>("floor")
        .expect("No function found (or mismatched types)");

    let res = f.call(20.5);
    assert_eq!(res, 20.0);
    let res = f.call(-20.5);
    assert_eq!(res, -21.0);
}

#[test]
fn float_ceil() {
    let s = src!("fn ceil(x: f32) -> f32 { x.ceil() }");
    let mut p = compile(s);
    let f = p
        .get_function::<fn(f32) -> f32>("ceil")
        .expect("No function found (or mismatched types)");

    let res = f.call(20.5);
    assert_eq!(res, 21.0);
    let res = f.call(-20.5);
    assert_eq!(res, -20.0);
}

#[test]
fn float_round() {
    let s = src!("fn round(x: f32) -> f32 { x.round() }");
    let mut p = compile(s);
    let f = p
        .get_function::<fn(f32) -> f32>("round")
        .expect("No function found (or mismatched types)");

    let res = f.call(20.6);
    assert_eq!(res, 21.0);
    let res = f.call(20.4);
    assert_eq!(res, 20.0);
}

#[test]
fn float_pow() {
    let s = src!("fn pow(x: f32, y: f32) -> f32 { x.pow(y) }");
    let mut p = compile(s);
    let f = p
        .get_function::<fn(f32, f32) -> f32>("pow")
        .expect("No function found (or mismatched types)");

    let res = f.call(2.0, 2.0);
    assert_eq!(res, 4.0);
    let res = f.call(25.0, 0.5);
    assert_eq!(res, 5.0);
}

#[test]
fn float_exp() {
    let s = src!("fn main(x: f32, y: f32) -> f32 { x ** y }");
    let mut p = compile(s);
    let f = p
        .get_function::<fn(f32, f32) -> f32>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call(2.0, 3.0);
    assert_eq!(res, 8.0);
    let res = f.call(25.0, 0.5);
    assert_eq!(res, 5.0);
    let res = f.call(2.0, -1.0);
    assert_eq!(res, 0.5);
}

#[test]
fn int_exp() {
    let s = src!("fn main(x: i32, y: u32) -> i32 { x ** y }");
    let mut p = compile(s);
    let f = p
        .get_function::<fn(i32, u32) -> i32>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call(3, 4);
    assert_eq!(res, 81);
    let res = f.call(3, 5);
    assert_eq!(res, 243);
    let res = f.call(2, 10);
    assert_eq!(res, 1024);
}

#[test]
fn float_scientific_notation_one() {
    let s = src!("fn main() -> f32 { 20.0e4 }");

    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> f32>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call();
    assert_eq!(res, 20.0e4);
}

#[test]
fn float_scientific_notation_two() {
    let s = src!("fn main() -> f32 { 20.0e-4 }");

    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> f32>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call();
    assert_eq!(res, 20.0e-4);
}

#[test]
fn float_add_f64() {
    let s = src!(
        "
        filtermap main(x: f64) {
            accept x + 20.0
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(f64) -> Verdict<f64, ()>>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call(20.0);
    assert_eq!(res, Verdict::Accept(40.0));
}

#[test]
fn ip_output() {
    let s = src!(
        "
        filtermap main() {
            accept 1.2.3.4
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> Verdict<IpAddr, ()>>("main")
        .expect("No function found (or mismatched types)");

    let ip = IpAddr::from([1, 2, 3, 4]);
    let res = f.call();
    assert_eq!(res, Verdict::Accept(ip));
}

#[test]
fn ip_passthrough() {
    let s = src!(
        "
        filtermap main(x: IpAddr) {
            accept x
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(IpAddr) -> Verdict<IpAddr, ()>>("main")
        .expect("No function found (or mismatched types)");

    let ip = IpAddr::from([1, 2, 3, 4]);
    let res = f.call(ip);
    assert_eq!(res, Verdict::Accept(ip));
}

#[test]
fn ipv4_compare() {
    let s = src!(
        "
        filtermap main(x: IpAddr) {
            if x == 0.0.0.0 {
                accept x
            } else if x == 192.168.0.0 {
                accept x
            } else {
                reject x
            }
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(IpAddr) -> Verdict<IpAddr, IpAddr>>("main")
        .expect("No function found (or mismatched types)");

    let ip = IpAddr::from([0, 0, 0, 0]);
    let res = f.call(ip);
    assert_eq!(res, Verdict::Accept(ip));
    let ip = IpAddr::from([192, 168, 0, 0]);
    let res = f.call(ip);
    assert_eq!(res, Verdict::Accept(ip));

    let ip = IpAddr::from([1, 2, 3, 4]);
    let res = f.call(ip);
    assert_eq!(res, Verdict::Reject(ip));

    let ip = IpAddr::from([0, 0, 0, 0, 0, 0, 0, 0]);
    let res = f.call(ip);
    assert_eq!(res, Verdict::Reject(ip));
}

#[test]
fn ipv6_compare() {
    let s = src!(
        "
        filtermap main(x: IpAddr) {
            if x == :: {
                accept x
            } else if x == 192.168.0.0 {
                accept x
            } else if x == ::1 {
                accept x
            } else {
                reject x
            }
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(IpAddr) -> Verdict<IpAddr, IpAddr>>("main")
        .expect("No function found (or mismatched types)");

    let ip = IpAddr::from([0, 0, 0, 0, 0, 0, 0, 0]);
    let res = f.call(ip);
    assert_eq!(res, Verdict::Accept(ip));

    let ip = IpAddr::from([0, 0, 0, 0, 0, 0, 0, 1]);
    let res = f.call(ip);
    assert_eq!(res, Verdict::Accept(ip));

    let ip = IpAddr::from([192, 168, 0, 0]);
    let res = f.call(ip);
    assert_eq!(res, Verdict::Accept(ip));

    let ip = IpAddr::from([1, 2, 3, 4]);
    let res = f.call(ip);
    assert_eq!(res, Verdict::Reject(ip));
}

#[test]
fn construct_prefix() {
    let s = src!(
        "
        filtermap main() {
            accept 192.168.0.0 / 16
        }
    "
    );
    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> Verdict<Prefix, ()>>("main")
        .expect("No function found (or mismatched types)");

    let p = Prefix::new("192.168.0.0".parse().unwrap(), 16).unwrap();
    let res = f.call();
    assert_eq!(res, Verdict::Accept(p));
}

#[test]
fn function_returning_unit() {
    let rt = Runtime::from_lib(library! {
        fn unit_unit() {}
    })
    .unwrap();

    let s = src!(
        "
        filtermap main() {
            accept unit_unit()
        }
    "
    );

    let mut p = compile_with_runtime(s, rt);
    let f = p
        .get_function::<fn() -> Verdict<(), ()>>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call();
    assert_eq!(res, Verdict::Accept(()));
}

#[test]
fn to_string() {
    let s = src!(
        r#"
        fn foo() -> String {
            let a: u8 = 10;
            let b: i32 = 20;
            let c: f64 = 15.5;
            let d = false;
            let e = 1.1.1.1;
            let f = 1.1.0.0 / 16;
            let g = AS1000;
            let h = "foo";

            a.to_string()
            + " "
            + b.to_string()
            + " "
            + c.to_string()
            + " "
            + d.to_string()
            + " "
            + e.to_string()
            + " "
            + f.to_string()
            + " "
            + g.to_string()
            + " "
            + h.to_string()
        }
    "#
    );

    let mut p = compile(s);
    let f = p.get_function::<fn() -> RotoString>("foo").unwrap();

    let res = f.call();
    assert_eq!(res, "10 20 15.5 false 1.1.1.1 1.1.0.0/16 AS1000 foo".into());
}

#[test]
fn simple_f_string() {
    let s = src!(
        r#"
        fn foo(name: String) -> String {
            f"Hello {name}!"
        }
    "#
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(RotoString) -> RotoString>("foo")
        .unwrap();

    let res = f.call("John".into());
    assert_eq!(res, "Hello John!".into());
}

#[test]
fn simple_f_string_number() {
    let s = src!(
        r#"
        fn foo(x: i32) -> String {
            f"Hello {x}!"
        }
    "#
    );

    let mut p = compile(s);
    let f = p.get_function::<fn(i32) -> RotoString>("foo").unwrap();

    let res = f.call(10);
    assert_eq!(res, "Hello 10!".into());
}

#[test]
fn complex_f_string() {
    let s = src!(
        r#"
        fn foo() -> String {
            f"This is a string with { f"another string which prints {true}" }, isn't that wonderful?"
        }
        "#
    );

    let mut p = compile(s);
    let f = p.get_function::<fn() -> RotoString>("foo").unwrap();

    let res = f.call();
    assert_eq!(res, "This is a string with another string which prints true, isn't that wonderful?".into());
}

#[test]
fn escape_curly_in_f_string() {
    let s = src!(
        r#"
        fn foo() -> String {
            f"Here is a single curly {{ and a closing one }}"
        }
        "#
    );

    let mut p = compile(s);
    let f = p.get_function::<fn() -> RotoString>("foo").unwrap();

    let res = f.call();
    assert_eq!(res, "Here is a single curly { and a closing one }".into());
}

#[test]
fn unicode_val_in_f_string() {
    let s = src!(
        r#"
        fn foo() -> String {
            f"Here is an uppercase \u{41} and a lowercase \u{61}."
        }
        "#
    );

    let mut p = compile(s);
    let f = p.get_function::<fn() -> RotoString>("foo").unwrap();

    let res = f.call();
    assert_eq!(res, "Here is an uppercase A and a lowercase a.".into());
}

#[test]
fn f_string_and_int_var_1() {
    let s = src!(
        r#"
        fn foo() -> String {
            let x = 10;
            f"This should just work: {x}"
        }
        "#
    );

    let mut p = compile(s);
    let f = p.get_function::<fn() -> RotoString>("foo").unwrap();

    let res = f.call();
    assert_eq!(res, "This should just work: 10".into());
}

#[test]
fn f_string_and_int_var_2() {
    let s = src!(
        r#"
        fn foo() -> String {
            let x = 10;
            let s = f"This should just work: {x}";
            let y: u8 = x;
            s
        }
        "#
    );

    let mut p = compile(s);
    let f = p.get_function::<fn() -> RotoString>("foo").unwrap();

    let res = f.call();
    assert_eq!(res, "This should just work: 10".into());
}

#[test]
fn f_string_and_float_var_1() {
    let s = src!(
        r#"
        fn foo() -> String {
            let x = 10.0;
            f"This should just work: {x}"
        }
        "#
    );

    let mut p = compile(s);
    let f = p.get_function::<fn() -> RotoString>("foo").unwrap();

    let res = f.call();
    assert_eq!(res, "This should just work: 10".into());
}

#[test]
fn f_string_and_float_var_2() {
    let s = src!(
        r#"
        fn foo() -> String {
            let x = 10.0;
            let s = f"This should just work: {x}";
            let y: f32 = x;
            s
        }
        "#
    );

    let mut p = compile(s);
    let f = p.get_function::<fn() -> RotoString>("foo").unwrap();

    let res = f.call();
    assert_eq!(res, "This should just work: 10".into());
}

#[test]
fn arc_type() {
    use std::hash::Hash;
    use std::sync::atomic::Ordering;

    static CLONES: AtomicUsize = AtomicUsize::new(0);
    static DROPS: AtomicUsize = AtomicUsize::new(0);

    #[derive(Debug)]
    struct CloneDrop {
        clones: &'static AtomicUsize,
        drops: &'static AtomicUsize,
    }

    impl Hash for CloneDrop {
        fn hash<H>(&self, _hasher: &mut H) {
            unreachable!("not used in this test")
        }
    }

    impl PartialEq for CloneDrop {
        fn eq(&self, _other: &Self) -> bool {
            false
        }
    }

    impl Clone for CloneDrop {
        fn clone(&self) -> Self {
            self.clones.fetch_add(1, Ordering::Relaxed);
            Self {
                clones: self.clones,
                drops: self.drops,
            }
        }
    }

    impl Drop for CloneDrop {
        fn drop(&mut self) {
            self.drops.fetch_add(1, Ordering::Relaxed);
        }
    }

    let rt = Runtime::from_lib(library! {
        /// A special type for which we track the number of clones and drops
        #[clone] type CloneDrop = Val<CloneDrop>;
    })
    .unwrap();

    let s = src!(
        "
        filtermap main(choose: bool, x: CloneDrop, y: CloneDrop) {
            if choose {
                accept x
            } else {
                accept y
            }
        }
    "
    );

    let mut p = compile_with_runtime(s, rt);
    let f = p
        .get_function::<fn(
            bool,
            Val<CloneDrop>,
            Val<CloneDrop>,
        ) -> Verdict<Val<CloneDrop>, ()>>("main")
        .unwrap();

    let input = CloneDrop {
        clones: &CLONES,
        drops: &DROPS,
    };

    println!("{input:?}");

    let output = f.call(true, Val(input.clone()), Val(input));

    let output = output.into_result().unwrap().0;
    println!("{output:?}");
    assert_eq!(
        output.clones.load(Ordering::Relaxed),
        output.drops.load(Ordering::Relaxed)
    );
}

#[test]
fn use_constant() {
    let s = src!(
        "
        filtermap main() {
            let safi = 127.0.0.1;
            if safi == IpAddr.LOCALHOSTV4 {
                reject
            }
            accept
        }"
    );

    let mut p = compile(s);
    let f = p.get_function::<fn() -> Verdict<(), ()>>("main").unwrap();
    let output = f.call();
    assert_eq!(output, Verdict::Reject(()));
}

#[test]
fn import_associated_constant() {
    let s = src!(
        "
        import IpAddr.LOCALHOSTV4;

        filtermap main() {
            let safi = 127.0.0.1;
            if safi == LOCALHOSTV4 {
                reject
            }
            accept
        }"
    );

    let mut p = compile(s);
    let f = p.get_function::<fn() -> Verdict<(), ()>>("main").unwrap();
    let output = f.call();
    assert_eq!(output, Verdict::Reject(()));
}

#[test]
fn registered_constant() {
    let rt = Runtime::from_lib(library! {
        const PI: f64 = std::f64::consts::PI;
    })
    .unwrap();

    let s = src!(
        "
        fn circumference(radius: f64) -> f64 {
            2.0 * PI * radius
        }"
    );

    let mut p = compile_with_runtime(s, rt);
    let f = p.get_function::<fn(f64) -> f64>("circumference").unwrap();
    let output = f.call(2.0);

    let exp = 2.0 * std::f64::consts::PI * 2.0;
    assert!(exp - 0.1 < output && output < exp + 0.1);
}

#[test]
fn registered_constant_overridden() {
    let rt = Runtime::from_lib(library! {
        const PI: f64 = std::f64::consts::PI;
    })
    .unwrap();

    let s = src!(
        "
        const PI: f64 = 3.0; // oops we're breaking maths
        fn circumference(radius: f64) -> f64 {
            2.0 * PI * radius
        }"
    );

    let mut p = compile_with_runtime(s, rt);
    let f = p.get_function::<fn(f64) -> f64>("circumference").unwrap();
    let output = f.call(2.0);

    let exp = 2.0 * 3.0 * 2.0;
    assert!(exp - 0.1 < output && output < exp + 0.1);
}

#[test]
fn use_context() {
    #[derive(Clone, Context)]
    struct Ctx {
        pub foo: i32,
        pub bar: bool,
    }

    let rt = Runtime::new().with_context_type::<Ctx>().unwrap();

    let s = src!(
        "
        filtermap main() {
            if bar {
                accept foo + 1
            } else {
                accept foo
            }
        }"
    );

    let mut p = compile_with_runtime(s, rt);

    // And then with the correct ctx type
    let f = p.get_function::<fn() -> Verdict<i32, ()>>("main").unwrap();

    let mut ctx = Ctx { foo: 9, bar: false };
    let output = f.call(&mut ctx);
    assert_eq!(output, Verdict::Accept(9));

    let mut ctx = Ctx { foo: 10, bar: true };
    let output = f.call(&mut ctx);
    assert_eq!(output, Verdict::Accept(11));
}

#[test]
fn use_a_roto_function() {
    let s = src!(
        "
        fn double(x: i32) -> i32 {
            2 * x
        }"
    );

    let mut p = compile(s);
    let f = p.get_function::<fn(i32) -> i32>("double").unwrap();
    let output = f.call(2);
    assert_eq!(output, 4);

    let output = f.call(16);
    assert_eq!(output, 32);
}

#[test]
fn use_a_test() {
    let s = src!(
        "
        fn double(x: i32) -> i32 {
            x // oops! not correct
        }

        test check_double {
            if double(4) != 8 {
                reject;
            }
            if double(16) != 32 {
                reject;
            }
            accept
        }
        "
    );

    let mut p = compile(s);
    p.run_tests().unwrap_err();

    let s = src!(
        "
        fn double(x: i32) -> i32 {
            2 * x
        }

        test check_double {
            if double(4) != 8 {
                reject;
            }
            if double(16) != 32 {
                reject;
            }
            accept
        }
        "
    );

    let mut p = compile(s);
    p.run_tests().unwrap();
}

#[test]
fn get_tests() {
    let s = src!(
        "
        test check_output {
            accept
        }
        "
    );

    let mut p = compile(s);
    let tests: Vec<_> = p.get_tests().collect();

    assert!(!tests.is_empty());
    assert!(tests[0].name().contains("check_output"));
    tests[0].run(&mut NoCtx).unwrap();
}

#[test]
fn get_no_tests() {
    let s = src!(
        "
        fn double(x: i32) -> i32 {
          2 * x
        }
        "
    );

    let mut p = compile(s);
    let tests = p.get_tests();
    assert_eq!(tests.count(), 0);
}

#[test]
fn string() {
    let s = src!(
        r#"
        filtermap main() {
            accept "hello"
        }
    "#
    );

    let mut p = compile(s);

    let f = p
        .get_function::<fn() -> Verdict<RotoString, ()>>("main")
        .unwrap();

    let res = f.call();
    assert_eq!(res, Verdict::Accept("hello".into()));
}

#[test]
fn escape_string() {
    let s = src!(
        r#"
        fn main() -> String {
            "\t\tfoo"
        }
    "#
    );

    let mut p = compile(s);

    let f = p.get_function::<fn() -> RotoString>("main").unwrap();

    let res = f.call();
    assert_eq!(res, "\t\tfoo".into());
}

#[test]
fn string_append() {
    let s = src!(
        r#"
        filtermap main(name: String) {
            accept "Hello ".append(name).append("!")
        }
    "#
    );

    let mut p = compile(s);

    let f = p
        .get_function::<fn(RotoString) -> Verdict<RotoString, ()>>("main")
        .unwrap();

    let res = f.call("Martin".into());
    assert_eq!(res, Verdict::Accept("Hello Martin!".into()));
}

#[test]
fn string_append_as_function_call() {
    let s = src!(
        r#"
        fn main(name: String) -> String {
            String.append("Hello ", name)
        }
    "#
    );

    let mut p = compile(s);

    let f = p
        .get_function::<fn(RotoString) -> RotoString>("main")
        .unwrap();

    let res = f.call("Martin".into());
    assert_eq!(res, "Hello Martin".into());
}

#[test]
fn string_append_as_imported_function() {
    let s = src!(
        r#"
        import String.append;

        fn main(name: String) -> String {
            append("Hello ", name)
        }
    "#
    );

    let mut p = compile(s);

    let f = p
        .get_function::<fn(RotoString) -> RotoString>("main")
        .unwrap();

    let res = f.call("Martin".into());
    assert_eq!(res, "Hello Martin".into());
}

#[test]
fn string_plus_operator() {
    let s = src!(
        r#"
        filtermap main(name: String) {
            accept "Hello " + name + "!"
        }
    "#
    );

    let mut p = compile(s);

    let f = p
        .get_function::<fn(RotoString) -> Verdict<RotoString, ()>>("main")
        .unwrap();

    let res = f.call("Martin".into());
    assert_eq!(res, Verdict::Accept("Hello Martin!".into()));
}

#[test]
fn string_contains() {
    let s = src!(
        r#"
        filtermap main(s: String) {
            if "incomprehensibilities".contains(s) {
                accept
            } else {
                reject
            }
        }
    "#
    );

    let mut p = compile(s);

    let f = p
        .get_function::<fn(RotoString) -> Verdict<(), ()>>("main")
        .unwrap();

    let res = f.call("incompre".into());
    assert_eq!(res, Verdict::Accept(()));

    let res = f.call("hensi".into());
    assert_eq!(res, Verdict::Accept(()));

    let res = f.call("bilities".into());
    assert_eq!(res, Verdict::Accept(()));

    let res = f.call("nananana".into());
    assert_eq!(res, Verdict::Reject(()));
}

#[test]
fn string_starts_with() {
    let s = src!(
        r#"
        filtermap main(s: String) {
            if "incomprehensibilities".starts_with(s) {
                accept
            } else {
                reject
            }
        }
    "#
    );

    let mut p = compile(s);

    let f = p
        .get_function::<fn(RotoString) -> Verdict<(), ()>>("main")
        .unwrap();

    let res = f.call("incompre".into());
    assert_eq!(res, Verdict::Accept(()));

    let res = f.call("hensi".into());
    assert_eq!(res, Verdict::Reject(()));

    let res = f.call("bilities".into());
    assert_eq!(res, Verdict::Reject(()));

    let res = f.call("nananana".into());
    assert_eq!(res, Verdict::Reject(()));
}

#[test]
fn string_ends_with() {
    let s = src!(
        r#"
        filtermap main(s: String) {
            if "incomprehensibilities".ends_with(s) {
                accept
            } else {
                reject
            }
        }
    "#
    );

    let mut p = compile(s);

    let f = p
        .get_function::<fn(RotoString) -> Verdict<(), ()>>("main")
        .unwrap();

    let res = f.call("incompre".into());
    assert_eq!(res, Verdict::Reject(()));

    let res = f.call("hensi".into());
    assert_eq!(res, Verdict::Reject(()));

    let res = f.call("bilities".into());
    assert_eq!(res, Verdict::Accept(()));

    let res = f.call("nananana".into());
    assert_eq!(res, Verdict::Reject(()));
}

#[test]
fn string_to_lowercase_and_uppercase() {
    let s = src!(
        r#"
        filtermap main(lower: bool, s: String) {
            if lower {
                accept s.to_lowercase()
            } else {
                accept s.to_uppercase()
            }
        }
    "#
    );

    let mut p = compile(s);

    let f = p
        .get_function::<fn(bool, RotoString) -> Verdict<RotoString, ()>>(
            "main",
        )
        .unwrap();

    let res = f.call(true, "WHISPER THIS!".into());
    assert_eq!(res, Verdict::Accept("whisper this!".into()));

    let res = f.call(false, "now shout this!".into());
    assert_eq!(res, Verdict::Accept("NOW SHOUT THIS!".into()));
}

#[test]
fn string_repeat() {
    let s = src!(
        r#"
        filtermap main(s: String) {
            let exclamation = (s + "!").to_uppercase();
            accept (exclamation + " ").repeat(4) + exclamation
        }
    "#
    );

    let mut p = compile(s);

    let f = p
        .get_function::<fn(RotoString) -> Verdict<RotoString, ()>>("main")
        .unwrap();

    let res = f.call("boo".into());
    assert_eq!(res, Verdict::Accept("BOO! BOO! BOO! BOO! BOO!".into()));
}

#[test]
fn match_option_value() {
    let s = src!(
        "
        fn or_fortytwo(x: u32?) -> u32 {
            match x {
                Some(x) => x,
                None => 42,
            }
        }
        "
    );

    let mut p = compile(s);

    let f = p
        .get_function::<fn(Option<u32>) -> u32>("or_fortytwo")
        .unwrap();

    let res = f.call(Some(10));
    assert_eq!(res, 10);
    let res = f.call(None);
    assert_eq!(res, 42);
}

#[test]
fn match_option_string() {
    let s = src!(
        "
        fn foo() -> String? {
            Option.Some(\"Foobar\")
        }

        fn bar() -> Verdict[String, String] {
            match foo() {
                Some(v) => accept v,
                _ => reject \"nope\",
            }
        }
        "
    );

    let mut p = compile(s);

    let f = p
        .get_function::<fn() -> Verdict<RotoString, RotoString>>("bar")
        .unwrap();

    let res = f.call();
    assert_eq!(res, Verdict::Accept("Foobar".into()));
}

#[test]
fn match_on_string_with_guards() {
    let s = src!(
        r#"
        fn foo(s: String?, x: i32) -> String {
            match s {
                Some(s) if s == "hello" => "hey!",
                _ if x == 5 => "x is 5",
                Some(s) if s.starts_with("lorem ipsum") => {
                    "You've generated lorem ipsum: " + s
                }
                _ => "Can't recognize",
            }
        }
        "#
    );

    let mut p = compile(s);

    let f = p
        .get_function::<fn(Option<RotoString>, i32) -> RotoString>("foo")
        .unwrap();

    let res = f.call(Some("hello".into()), 5);
    assert_eq!(&*res, "hey!");
    let res = f.call(Some("hello".into()), 4);
    assert_eq!(&*res, "hey!");

    let res = f.call(Some("lorem ipsum dolor".into()), 5);
    assert_eq!(&*res, "x is 5");
    let res = f.call(Some("lorem ipsum dolor".into()), 4);
    assert_eq!(&*res, "You've generated lorem ipsum: lorem ipsum dolor");

    let res = f.call(Some("nothing".into()), 5);
    assert_eq!(&*res, "x is 5");
    let res = f.call(Some("nothing".into()), 4);
    assert_eq!(&*res, "Can't recognize");
}

#[test]
fn construct_option_value() {
    let s = src!(
        "
        fn sub_one(x: u32) -> u32? {
            if x == 0 {
                Option.None
            } else {
                Option.Some(x - 1)
            }
        }
        "
    );

    let mut p = compile(s);

    let f = p.get_function::<fn(u32) -> Option<u32>>("sub_one").unwrap();

    let res = f.call(0);
    assert_eq!(res, None);
    let res = f.call(2);
    assert_eq!(res, Some(1));
}

#[test]
fn construct_imported_option() {
    let s = src!(
        "
        import Option.{Some, None};

        fn sub_one(x: u32) -> u32? {
            if x == 0 {
                None
            } else {
                Some(x - 1)
            }
        }
        "
    );

    let mut p = compile(s);

    let f = p.get_function::<fn(u32) -> Option<u32>>("sub_one").unwrap();

    let res = f.call(0);
    assert_eq!(res, None);
    let res = f.call(2);
    assert_eq!(res, Some(1));
}

#[test]
fn construct_option_value_from_prelude() {
    let s = src!(
        "
        fn sub_one(x: u32) -> u32? {
            if x == 0 {
                None
            } else {
                Some(x - 1)
            }
        }
        "
    );

    let mut p = compile(s);

    let f = p.get_function::<fn(u32) -> Option<u32>>("sub_one").unwrap();

    let res = f.call(0);
    assert_eq!(res, None);
    let res = f.call(2);
    assert_eq!(res, Some(1));
}

#[test]
fn match_result_value() {
    let s = src!(
        "
        fn or_fortytwo(x: Result[u32, String]) -> u32 {
            match x {
                Ok(x) => x,
                Err(_) => 42,
            }
        }
        "
    );

    let mut p = compile(s);

    let f = p
        .get_function::<fn(Result<u32, RotoString>) -> u32>("or_fortytwo")
        .unwrap();

    let res = f.call(Ok(10));
    assert_eq!(res, 10);
    let res = f.call(Err("Not found".into()));
    assert_eq!(res, 42);
}

#[test]
fn create_result_value() {
    let s = src!(
        r#"
        fn main(x: u32) -> Result[u32, String] {
            if x == 0 {
                Err("x is not positive")
            } else {
                Ok(x)
            }
        }
        "#
    );

    let mut p = compile(s);

    let f = p
        .get_function::<fn(u32) -> Result<u32, RotoString>>("main")
        .unwrap();

    let res = f.call(10);
    assert_eq!(res, Ok(10));
    let res = f.call(0);
    assert_eq!(res, Err("x is not positive".into()));
}

#[test]
fn filter_map_with_manual_verdict() {
    let s = src!(
        "
        filtermap foo(x: i32) {
            if x < 10 {
                return Verdict.Reject(10)
            } else {
                return Verdict.Accept(x)
            }
        }
        "
    );

    let mut p = compile(s);

    let f = p
        .get_function::<fn(i32) -> Verdict<i32, i32>>("foo")
        .unwrap();

    let res = f.call(0);
    assert_eq!(res, Verdict::Reject(10));
    let res = f.call(12);
    assert_eq!(res, Verdict::Accept(12));
}

/// This tests the type checker because it needs to infer a never type for Reject
#[test]
fn unused_accept() {
    let s = src!(
        "
        fn foo() {
            Verdict.Accept(5);
        }
        "
    );

    let mut p = compile(s);

    let f = p.get_function::<fn() -> ()>("foo").unwrap();

    f.call();
}

#[test]
fn match_on_verdict() {
    let s = src!(
        "
        filtermap over_10(x: i32) {
            if x > 10 {
                accept x
            } else {
                reject x
            }
        }

        filtermap foo(x: i32) {
            match over_10(x) {
                Accept(x) => accept x + 1,
                Reject(x) => reject x,
            };
        }
        "
    );

    let mut p = compile(s);

    let f = p
        .get_function::<fn(i32) -> Verdict<i32, i32>>("foo")
        .unwrap();

    let res = f.call(5);
    assert_eq!(res, Verdict::Reject(5));
    let res = f.call(15);
    assert_eq!(res, Verdict::Accept(16));
    let res = f.call(25);
    assert_eq!(res, Verdict::Accept(26));
}

#[test]
fn non_sugar_option() {
    let s = src!(
        "
        fn foo() -> Option[u32] {
            Option.Some(2)
        }
        "
    );

    let mut p = compile(s);
    let f = p.get_function::<fn() -> Option<u32>>("foo").unwrap();

    let res = f.call();
    assert_eq!(res, Some(2));
}

#[test]
fn none_with_unknown_type() {
    let s = src!(
        "
        fn foo() {
            Option.None;
        }
        "
    );

    let mut p = compile(s);
    let f = p.get_function::<fn() -> ()>("foo").unwrap();

    // We don't care about the output
    f.call();
}

#[test]
fn question_mark() {
    let s = src!(
        "
        fn bar() -> u32? {
            Option.None
        }

        fn foo() -> u32? {
            bar()?;
            Option.Some(3)
        }
        "
    );

    let mut p = compile(s);
    let f = p.get_function::<fn() -> Option<u32>>("foo").unwrap();

    let res = f.call();
    assert_eq!(res, None);
}

#[test]
fn question_mark_in_chain() {
    let s = src!(
        "
        fn is_finite(x: f64) -> f64? {
            if x.is_finite() {
                Option.Some(x)
            } else {
                Option.None
            }
        }

        fn foo(x: f64) -> f64? {
            let y = is_finite(x)?.pow(2.0);
            Option.Some(y)
        }
        "
    );

    let mut p = compile(s);
    let f = p.get_function::<fn(f64) -> Option<f64>>("foo").unwrap();

    let res = f.call(10.0);
    assert_eq!(res, Some(100.0));
    let res = f.call(f64::NAN);
    assert_eq!(res, None);
}

#[test]
fn question_unit() {
    let s = src!(
        "
        fn maybe_a_unit(x: bool) -> ()? {
            if x {
                Some(())
            } else {
                None
            }
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(bool) -> Option<()>>("maybe_a_unit")
        .unwrap();

    let res = f.call(false);
    assert_eq!(res, None);

    let res = f.call(true);
    assert_eq!(res, Some(()));
}

#[test]
fn question_record() {
    let s = src!(
        "
        fn maybe_an_i32(x: bool) -> i32? {
            Some(maybe_a_record(x)?.a)
        }

        fn maybe_a_record(x: bool) -> { a: i32 }? {
            if x {
                Some({ a: 5 })
            } else {
                None
            }
        }
    "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(bool) -> Option<i32>>("maybe_an_i32")
        .unwrap();

    let res = f.call(false);
    assert_eq!(res, None);

    let res = f.call(true);
    assert_eq!(res, Some(5));
}

#[test]
fn add_options() {
    let s = src!(
        "
        fn small(x: i32) -> i32? {
            if x < 10 {
                Option.Some(x)
            } else {
                Option.None
            }
        }

        fn foo(x: i32, y: i32) -> i32? {
            let z = small(x)? + small(y)?;
            Option.Some(z)
        }
        "
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(i32, i32) -> Option<i32>>("foo")
        .unwrap();

    let res = f.call(2, 2);
    assert_eq!(res, Some(4));
    let res = f.call(5, 5);
    assert_eq!(res, Some(10));
    let res = f.call(15, 5);
    assert_eq!(res, None);
    let res = f.call(5, 10);
    assert_eq!(res, None);
}

#[test]
fn question_question() {
    let s = src!(
        "
        fn bar() -> u32?? {
            Option.Some(Option.None)
        }

        fn foo() -> u32? {
            bar()??;
            Option.Some(4)
        }
        "
    );

    let mut p = compile(s);
    let f = p.get_function::<fn() -> Option<u32>>("foo").unwrap();

    let res = f.call();
    assert_eq!(res, None);
}

#[test]
fn question_mark_none() {
    let s = src!(
        "
        fn foo() -> u32? {
            Option.None?;
            Option.Some(3)
        }
        "
    );

    let mut p = compile(s);
    let f = p.get_function::<fn() -> Option<u32>>("foo").unwrap();

    let res = f.call();
    assert_eq!(res, None);
}

#[test]
fn top_level_import() {
    let pkg = source_file!(
        "pkg",
        "
            import foo.bar;
            fn main(x: i32) -> i32 {
                bar(x)
            }
        "
    );
    let foo = source_file!(
        "foo",
        "
            fn bar(x: i32) -> i32 {
                2 * x
            }
        "
    );

    let tree = FileTree::file_spec(FileSpec::Directory(
        pkg,
        vec![FileSpec::File(foo)],
    ));
    let mut p = compile(tree);
    let main = p.get_function::<fn(i32) -> i32>("main").unwrap();
    let res = main.call(4);
    assert_eq!(res, 8);
}

#[test]
fn local_import() {
    let pkg = source_file!(
        "pkg",
        "
            fn main(x: i32) -> i32 {
                import foo.bar;
                bar(x)
            }
        "
    );
    let foo = source_file!(
        "foo",
        "
            fn bar(x: i32) -> i32 {
                2 * x
            }
        "
    );

    let tree = FileTree::file_spec(FileSpec::Directory(
        pkg,
        vec![FileSpec::File(foo)],
    ));
    let mut p = compile(tree);
    let main = p.get_function::<fn(i32) -> i32>("main").unwrap();
    let res = main.call(4);
    assert_eq!(res, 8);
}

#[test]
fn parent_import() {
    let pkg = source_file!(
        "pkg",
        "
            import foo.quadruple;
            fn main(x: i32) -> i32 {
                quadruple(x)
            }

            fn double(x: i32) -> i32 {
                2 * x
            }
        "
    );
    let foo = source_file!(
        "foo",
        "
            import super.double;
            fn quadruple(x: i32) -> i32 {
                double(double(x))
            }
        "
    );

    let tree = FileTree::file_spec(FileSpec::Directory(
        pkg,
        vec![FileSpec::File(foo)],
    ));
    let mut p = compile(tree);
    let main = p.get_function::<fn(i32) -> i32>("main").unwrap();
    let res = main.call(4);
    assert_eq!(res, 16);
}

#[test]
fn import_constant_from_child_module() {
    let foo = source_file!(
        "foo",
        "
            import bar.MULTIPLIER;
            fn main(x: i32) -> i32 {
                MULTIPLIER * x
            }
        "
    );
    let bar = source_file!(
        "bar",
        "
            const MULTIPLIER: i32 = 10;
        "
    );

    let tree = FileTree::file_spec(FileSpec::Directory(
        foo,
        vec![FileSpec::File(bar)],
    ));
    let mut pkg = compile(tree);
    let main = pkg.get_function::<fn(i32) -> i32>("main").unwrap();
    let res = main.call(4);
    assert_eq!(res, 40);
}

#[test]
fn import_constant_from_sibling_module() {
    let foo = source_file!(
        "foo",
        "
            import baz.BAZ;
            fn main() -> i32 {
                BAZ
            }
        "
    );
    let bar = source_file!(
        "bar",
        "
            const BAR: i32 = 10;
        "
    );
    let baz = source_file!(
        "baz",
        "
            import super.bar.BAR;
            const BAZ: i32 = 2 * BAR;
        "
    );

    let tree = FileTree::file_spec(FileSpec::Directory(
        foo,
        vec![FileSpec::File(bar), FileSpec::File(baz)],
    ));
    let mut pkg = compile(tree);
    let main = pkg.get_function::<fn() -> i32>("main").unwrap();
    let res = main.call();
    assert_eq!(res, 20);
}

#[test]
fn package_import() {
    let foo = source_file!(
        "foo",
        "
            import bar.quadruple;
            fn main(x: i32) -> i32 {
                quadruple(x)
            }

            fn double(x: i32) -> i32 {
                2 * x
            }
        "
    );
    let bar = source_file!(
        "bar",
        "
            import pkg.double;
            fn quadruple(x: i32) -> i32 {
                double(double(x))
            }
        "
    );

    let tree = FileTree::file_spec(FileSpec::Directory(
        foo,
        vec![FileSpec::File(bar)],
    ));
    let mut p = compile(tree);
    let main = p.get_function::<fn(i32) -> i32>("main").unwrap();
    let res = main.call(4);
    assert_eq!(res, 16);
}

#[test]
fn import_via_super() {
    let foo = source_file!(
        "foo",
        "
            import bar.a;
            fn main(x: i32) -> i32 {
                a(x)
            }
        "
    );
    let bar = source_file!(
        "bar",
        "
            import super.baz.b;
            fn a(x: i32) -> i32 {
                b(x)
            }
        "
    );
    let baz = source_file!(
        "baz",
        "
            fn b(x: i32) -> i32 {
                2 * x
            }
        "
    );

    let tree = FileTree::file_spec(FileSpec::Directory(
        foo,
        vec![FileSpec::File(bar), FileSpec::File(baz)],
    ));
    let mut p = compile(tree);
    let main = p.get_function::<fn(i32) -> i32>("main").unwrap();
    let res = main.call(4);
    assert_eq!(res, 8);
}

#[test]
fn import_module_first() {
    let foo = source_file!(
        "foo",
        "
            import bar.a;
            fn main(x: i32) -> i32 {
                a(x)
            }
        "
    );
    let bar = source_file!(
        "bar",
        "
            import super.baz;
            import baz.b;
            fn a(x: i32) -> i32 {
                b(x)
            }
        "
    );
    let baz = source_file!(
        "baz",
        "
            fn b(x: i32) -> i32 {
                2 * x
            }
        "
    );

    let tree = FileTree::file_spec(FileSpec::Directory(
        foo,
        vec![FileSpec::File(bar), FileSpec::File(baz)],
    ));
    let mut p = compile(tree);
    let main = p.get_function::<fn(i32) -> i32>("main").unwrap();
    let res = main.call(4);
    assert_eq!(res, 8);
}

#[test]
fn import_module_second() {
    let pkg = source_file!(
        "pkg",
        "
            import foo.a;
            fn main(x: i32) -> i32 {
                a(x)
            }
        "
    );
    let foo = source_file!(
        "foo",
        "
            import bar.b;
            import super.bar;
            fn a(x: i32) -> i32 {
                b(x)
            }
        "
    );
    let bar = source_file!(
        "bar",
        "
            fn b(x: i32) -> i32 {
                2 * x
            }
        "
    );

    let tree = FileTree::file_spec(FileSpec::Directory(
        pkg,
        vec![FileSpec::File(foo), FileSpec::File(bar)],
    ));
    let mut p = compile(tree);
    let main = p.get_function::<fn(i32) -> i32>("main").unwrap();
    let res = main.call(4);
    assert_eq!(res, 8);
}

#[test]
fn use_type_from_module() {
    let pkg = source_file!(
        "pkg",
        "
            fn main(x: i32) -> i32 {
                let foofoo = foo.Foo { bar: x };
                foofoo.bar
            }
        "
    );
    let foo = source_file!(
        "foo",
        "
            record Foo {
                bar: i32,
            }
        "
    );

    let tree = FileTree::file_spec(FileSpec::Directory(
        pkg,
        vec![FileSpec::File(foo)],
    ));
    let mut p = compile(tree);
    let main = p.get_function::<fn(i32) -> i32>("main").unwrap();
    let res = main.call(4);
    assert_eq!(res, 4);
}

#[test]
fn use_imported_type() {
    let pkg = source_file!(
        "pkg",
        "
            import foo.Foo;
            fn main(x: i32) -> i32 {
                let foofoo = Foo { bar: x };
                foofoo.bar
            }
        "
    );
    let foo = source_file!(
        "foo",
        "
            record Foo {
                bar: i32,
            }
        "
    );

    let tree = FileTree::file_spec(FileSpec::Directory(
        pkg,
        vec![FileSpec::File(foo)],
    ));
    let mut p = compile(tree);
    let main = p.get_function::<fn(i32) -> i32>("main").unwrap();
    let res = main.call(4);
    assert_eq!(res, 4);
}

#[test]
fn use_type_in_function_argument() {
    let pkg = source_file!(
        "pkg",
        "
            fn main(x: i32) -> i32 {
                get_bar(foo.Foo { bar: x })
            }

            fn get_bar(f: foo.Foo) -> i32 {
                f.bar
            }
        "
    );
    let foo = source_file!(
        "foo",
        "
            record Foo {
                bar: i32,
            }
        "
    );

    let tree = FileTree::file_spec(FileSpec::Directory(
        pkg,
        vec![FileSpec::File(foo)],
    ));
    let mut p = compile(tree);
    let main = p.get_function::<fn(i32) -> i32>("main").unwrap();
    let res = main.call(4);
    assert_eq!(res, 4);
}

#[test]
fn import_list() {
    let pkg = source_file!(
        "pkg",
        "
            import foo.{double, triple};
            fn main(x: i32) -> i32 {
                triple(double(x))
            }
        "
    );
    let foo = source_file!(
        "foo",
        "
            fn double(x: i32) -> i32 {
                2 * x
            }

            fn triple(x: i32) -> i32 {
                3 * x
            }
        "
    );

    let tree = FileTree::file_spec(FileSpec::Directory(
        pkg,
        vec![FileSpec::File(foo)],
    ));
    let mut p = compile(tree);
    let main = p.get_function::<fn(i32) -> i32>("main").unwrap();
    let res = main.call(1);
    assert_eq!(res, 6);
}

#[test]
fn use_type_in_function_return_type() {
    let pkg = source_file!(
        "pkg",
        "
            fn main(x: i32) -> i32 {
                make_foo(x).bar
            }

            fn make_foo(x: i32) -> foo.Foo {
                foo.Foo { bar: x }
            }
        "
    );
    let foo = source_file!(
        "foo",
        "
            record Foo {
                bar: i32,
            }
        "
    );

    let tree = FileTree::file_spec(FileSpec::Directory(
        pkg,
        vec![FileSpec::File(foo)],
    ));
    let mut p = compile(tree);
    let main = p.get_function::<fn(i32) -> i32>("main").unwrap();
    let res = main.call(4);
    assert_eq!(res, 4);
}

#[test]
fn use_type_from_other_module_in_type() {
    let pkg = source_file!(
        "pkg",
        "
            record Bli {
                bla: foo.Bla,
            }

            fn main(x: i32) -> i32 {
                Bli { bla: foo.Bla { blubb: x }}.bla.blubb
            }
        "
    );
    let foo = source_file!(
        "foo",
        "
            record Bla {
                blubb: i32,
            }
        "
    );

    let tree = FileTree::file_spec(FileSpec::Directory(
        pkg,
        vec![FileSpec::File(foo)],
    ));
    let mut p = compile(tree);
    let main = p.get_function::<fn(i32) -> i32>("main").unwrap();
    let res = main.call(4);
    assert_eq!(res, 4);
}

#[test]
fn mutate() {
    struct MyType {
        i: AtomicI32,
    }

    #[derive(Copy, Clone, Debug, Hash, PartialEq)]
    struct Ptr(*mut MyType);

    unsafe impl Send for Ptr {}
    unsafe impl Sync for Ptr {}

    let rt = Runtime::from_lib(library! {
        #[copy] type MyType = Val<Ptr>;

        impl Val<Ptr> {
            fn increase(self) {
                use std::sync::atomic::Ordering::Relaxed;
                eprintln!("increase, pre: {}", unsafe { (*self.0.0).i.load(Relaxed) });
                unsafe { (*self.0.0).i.fetch_add(1, Relaxed) };
                eprintln!("increase, post: {}", unsafe { (*self.0.0).i.load(Relaxed) });
            }
        }
    })
    .unwrap();

    let s = src!(
        "
        filter main(t: MyType) {
            t.increase();
            accept t;
        }
    "
    );

    let mut p = compile_with_runtime(s, rt);
    let f = p
        .get_function::<fn(Val<Ptr>) -> Verdict<Val<Ptr>, ()>>("main")
        .expect("No function found (or mismatched types)");

    let mut t = MyType {
        i: AtomicI32::new(0),
    };
    let ptr = Ptr(&raw mut t);
    let res = f.call(Val(ptr));

    use std::sync::atomic::Ordering::Relaxed;
    match res {
        Verdict::Accept(val) => {
            let val = unsafe { (*val.0.0).i.load(Relaxed) };
            assert_eq!(val, 1, "returned value should be 1")
        }
        Verdict::Reject(_) => unreachable!(),
    }

    assert_eq!(t.i.load(Relaxed), 1, "mutated value should be 1");
}

#[test]
fn return_vec() {
    #[derive(Clone, Debug, Default, Hash, PartialEq)]
    #[allow(dead_code)]
    struct MyType {
        v: Vec<u8>,
    }

    let rt = Runtime::from_lib(library! {
        #[clone] type MyType = Val<MyType>;
    })
    .unwrap();

    let s = src!(
        "
        fn main(t: MyType) -> MyType {
            t
        }
    "
    );

    let mut p = compile_with_runtime(s, rt);
    let f = p
        .get_function::<fn(Val<MyType>) -> Val<MyType>>("main")
        .expect("No function found (or mismatched types)");

    let t = MyType { v: vec![0x01] };
    let res = f.call(Val(t));
    println!("Returned with {:?}", res.0.v.as_ptr());
}

#[test]
fn name_collision() {
    #[derive(Clone, Hash, PartialEq, Debug)]
    struct A {
        _x: u32,
    }

    #[derive(Clone, Hash, PartialEq, Debug)]
    struct B {
        _x: u32,
    }

    let rt = Runtime::from_lib(library! {
        #[clone] type A = Val<A>;

        impl Val<A> {
            fn foo(self) -> bool {
                true
            }
        }

        #[clone] type B = Val<B>;

        impl Val<B> {
            fn foo(self) -> bool {
                unreachable!()
            }
        }
    })
    .unwrap();

    let s = src!(
        "
           filter foo(t: B) {
               accept t.foo()
           }

           filter main(t: A) {
               accept t.foo()
           }
       "
    );

    let mut p = compile_with_runtime(s, rt);
    let f = p
        .get_function::<fn(Val<A>) -> Verdict<bool, ()>>("main")
        .expect("No function found (or mismatched types)");

    let t = A { _x: 1 };
    let res = f.call(Val(t));
    assert_eq!(res, Verdict::Accept(true));
}

#[test]
fn refcounting_in_a_recursive_function() {
    #[derive(Debug, Clone, Hash, PartialEq)]
    struct Foo;

    let rt = Runtime::from_lib(library! {
        #[clone] type Foo = Val<Arc<Foo>>;
    })
    .unwrap();

    let s = src!(
        r##"
        fn f(foo: Foo, idx: i32) {
            if idx > 0 { f(foo, idx - 1); }
        }

        fn main(foo: Foo) -> Verdict[i32, i32] {
            f(foo, 1);
            reject 3
        }
    "##
    );

    let mut p = compile_with_runtime(s, rt);
    let f = p
        .get_function::<fn(Val<Arc<Foo>>) -> Verdict<i32, i32>>("main")
        .unwrap();

    let v = Arc::new(Foo);
    let res = f.call(Val(v.clone()));
    assert_eq!(res, Verdict::Reject(3));

    assert_eq!(Arc::strong_count(&v), 1);
}

#[test]
fn str_equals() {
    let s = src!(
        r#"
        fn is_slash(s: String) -> bool {
            s == "/"
        }
        "#
    );

    let mut compiled = compile(s);
    let func = compiled
        .get_function::<fn(RotoString) -> bool>("is_slash")
        .unwrap();

    assert!(func.call("/".into()));
    assert!(!func.call("foo".into()));
}

#[test]
fn str_not_equals() {
    let s = src!(
        r#"
        fn is_not_slash(s: String) -> bool {
            s != "/"
        }
        "#
    );

    let mut compiled = compile(s);
    let func = compiled
        .get_function::<fn(RotoString) -> bool>("is_not_slash")
        .unwrap();

    assert!(func.call("foo".into()));
    assert!(!func.call("/".into()));
}

#[test]
fn assignment() {
    let s = src!(
        "
            fn foo() -> i32 {
                let x = 4;
                x = x + 3;
                x
            }
        "
    );

    let mut compiled = compile(s);
    let func = compiled.get_function::<fn() -> i32>("foo").unwrap();

    assert_eq!(func.call(), 7);
}

#[test]
fn add_assign() {
    let s = src!(
        "
            fn foo() -> i32 {
                let x = 1;
                x += 2;
                x += 3;
                x
            }
        "
    );

    let mut compiled = compile(s);
    let func = compiled.get_function::<fn() -> i32>("foo").unwrap();

    assert_eq!(func.call(), 6);
}

#[test]
fn sub_assign() {
    let s = src!(
        "
            fn foo() -> i32 {
                let x = 6;
                x -= 2;
                x -= 3;
                x
            }
        "
    );

    let mut compiled = compile(s);
    let func = compiled.get_function::<fn() -> i32>("foo").unwrap();

    assert_eq!(func.call(), 1);
}

#[test]
fn mul_assign() {
    let s = src!(
        "
            fn foo() -> i32 {
                let x = 6;
                x *= 2;
                x *= 3;
                x
            }
        "
    );

    let mut compiled = compile(s);
    let func = compiled.get_function::<fn() -> i32>("foo").unwrap();

    assert_eq!(func.call(), 6 * 2 * 3);
}

#[test]
fn div_assign() {
    let s = src!(
        "
            fn foo() -> i32 {
                let x = 60;
                x /= 2;
                x /= 3;
                x
            }
        "
    );

    let mut compiled = compile(s);
    let func = compiled.get_function::<fn() -> i32>("foo").unwrap();

    assert_eq!(func.call(), 10);
}

#[test]
fn mod_assign() {
    let s = src!(
        "
            fn foo() -> i32 {
                let x = 65;
                x %= 10;
                x
            }
        "
    );

    let mut compiled = compile(s);
    let func = compiled.get_function::<fn() -> i32>("foo").unwrap();

    assert_eq!(func.call(), 5);
}

#[test]
fn assignment_record_field() {
    let s = src!(
        "
            fn foo() -> i32 {
                let x = { bar: 4 };
                x.bar = x.bar + 3;
                x.bar
            }
        "
    );

    let mut compiled = compile(s);
    let func = compiled.get_function::<fn() -> i32>("foo").unwrap();

    assert_eq!(func.call(), 7);
}

#[test]
fn assignment_record() {
    let s = src!(
        "
            fn foo() -> i32 {
                let x = { bar: 4 };
                x = { bar: x.bar + 3 };
                x.bar
            }
        "
    );

    let mut compiled = compile(s);
    let func = compiled.get_function::<fn() -> i32>("foo").unwrap();

    assert_eq!(func.call(), 7);
}

#[test]
fn assignment_record_is_by_value() {
    let s = src!(
        "
            fn foo() -> i32 {
                let x = { bar: 4 };
                let y = { bar: 5 };
                x = y;
                x.bar = 6;
                y.bar
            }
        "
    );

    let mut compiled = compile(s);
    let func = compiled.get_function::<fn() -> i32>("foo").unwrap();

    assert_eq!(func.call(), 5);
}

#[test]
fn assignment_nested_record_1() {
    let s = src!(
        "
            fn foo() -> i32 {
                let x = { bar: { baz: 1 } };
                x.bar.baz = 6;
                x.bar.baz
            }
        "
    );

    let mut compiled = compile(s);
    let func = compiled.get_function::<fn() -> i32>("foo").unwrap();

    assert_eq!(func.call(), 6);
}

#[test]
fn assignment_nested_record_2() {
    let s = src!(
        "
            fn foo() -> i32 {
                let x = { bar: { baz: 1 } };
                x.bar = { baz: 6 };
                x.bar.baz
            }
        "
    );

    let mut compiled = compile(s);
    let func = compiled.get_function::<fn() -> i32>("foo").unwrap();

    assert_eq!(func.call(), 6);
}

#[test]
fn assignment_string() {
    let s = src!(
        "
            fn foo() -> String {
                let x = \"foo\";
                x = x + x;
                x = x + x;
                x
            }
        "
    );

    let mut compiled = compile(s);
    let func = compiled.get_function::<fn() -> RotoString>("foo").unwrap();

    assert_eq!(func.call(), "foofoofoofoo".into());
}

#[test]
fn let_declaration_is_by_value() {
    let s = src!(
        "
            fn foo() -> i32 {
                let y = { bar: 5 };
                let x = y;
                x.bar = 6;
                y.bar
            }
        "
    );

    let mut compiled = compile(s);
    let func = compiled.get_function::<fn() -> i32>("foo").unwrap();

    assert_eq!(func.call(), 5);
}

#[test]
fn sigill() {
    #[derive(PartialEq, Hash, Debug)]
    struct Arcane(Arc<()>);

    impl Clone for Arcane {
        fn clone(&self) -> Self {
            assert!(Arc::strong_count(&self.0) > 0);
            Arcane(self.0.clone())
        }
    }

    impl Drop for Arcane {
        fn drop(&mut self) {
            assert!(Arc::strong_count(&self.0) > 0);
        }
    }

    let rt = Runtime::from_lib(library! {
        #[clone] type Arcane = Val<Arcane>;

        impl Val<Arcane> {
            fn get(self) -> u64 {
                Arc::strong_count(&self.0.0) as u64
            }
        }

        fn make_arcane() -> Val<Arcane> {
            Val(Arcane(Arc::new(())))
        }
    })
    .unwrap();

    let s = src!(
        "
        fn bar(a: Arcane) -> u64 {
            a.get()
        }


        fn foo() -> Arcane {
            let a = make_arcane();
            bar(a);
            bar(a);
            a
        }
    "
    );

    let mut compiled = compile_with_runtime(s, rt);
    let func = compiled.get_function::<fn() -> Val<Arcane>>("foo").unwrap();
    let Val(a) = func.call();
    assert_eq!(Arc::strong_count(&a.0), 1);
}

/// The normal Rust string type will fail more often than `String`
/// if we treat it wrong, so this test stress-tests Roto a bit with that
/// type.
#[test]
fn rust_string_string() {
    let rt = Runtime::from_lib(library! {
        #[clone] type RustString = Val<String>;

        impl Val<String> {
            fn new(s: RotoString) -> Val<String> {
                Val(s.as_ref().into())
            }
        }
    })
    .unwrap();

    let s = src!(
        "
            fn foo() -> RustString {
                let s = RustString.new(\"hello\");
                s = s;
                s
            }

            fn bar() -> RustString {
                let s = RustString.new(\"hello\");
                let a = { str: s };
                a.str = a.str;
                a.str
            }
        "
    );

    let mut compiled = compile_with_runtime(s, rt);
    let func = compiled.get_function::<fn() -> Val<String>>("foo").unwrap();
    assert_eq!(func.call(), Val("hello".into()));

    let func = compiled.get_function::<fn() -> Val<String>>("bar").unwrap();
    assert_eq!(func.call(), Val("hello".into()));
}

#[test]
fn return_verdict_from_runtime_function() {
    let rt = Runtime::from_lib(library! {
        fn foo() -> Verdict<(), ()> {
            Verdict::Accept(())
        }
    })
    .unwrap();

    let s = src!(
        "
        filtermap bar() {
            foo()
        }
    "
    );

    let mut compiled = compile_with_runtime(s, rt);
    let func = compiled
        .get_function::<fn() -> Verdict<(), ()>>("bar")
        .unwrap();

    assert_eq!(Verdict::Accept(()), func.call());
}

#[test]
fn string_global() {
    let s = src!(
        "fn use_foo() -> String {
            FOO
        }"
    );

    let rt = Runtime::from_lib(library! {
        const FOO: RotoString = "BAR".into();
    })
    .unwrap();

    let mut p = compile_with_runtime(s, rt);
    let f = p.get_function::<fn() -> RotoString>("use_foo").unwrap();

    assert_eq!(f.call(), "BAR".into());
}

// Originally from issue #234
#[test]
fn layered_option_matching_none() {
    let s = src!(
        "
        fn reproducer() -> String? {
          let s = match None {
            Some(v) => v,
            None => { return None; },
          };
          Some(s)
        }
        "
    );
    let mut p = compile(s);
    let f = p
        .get_function::<fn() -> Option<RotoString>>("reproducer")
        .expect("No function found (or mismatched types)");

    let res = f.call();
    assert_eq!(res, None);
}

#[test]
fn strings_from_if() {
    let s = src!(
        r#"
        fn foo(x: bool) -> String {
            if x { "true" } else { "false" }
        }
        "#
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(bool) -> RotoString>("foo")
        .expect("No function found (or mismatched types)");

    let res = f.call(false);
    assert_eq!(res, "false".into());

    let res = f.call(true);
    assert_eq!(res, "true".into());
}

#[test]
fn bool_is_true() {
    let s = src!(
        r#"
        fn foo(x: bool) -> bool {
            x == true
        }
        "#
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(bool) -> bool>("foo")
        .expect("No function found (or mismatched types)");

    let res = f.call(false);
    assert!(!res);

    let res = f.call(true);
    assert!(res);
}

#[test]
fn bool_is_not_true() {
    let s = src!(
        r#"
        fn foo(x: bool) -> bool {
            x != true
        }
        "#
    );

    let mut p = compile(s);
    let f = p
        .get_function::<fn(bool) -> bool>("foo")
        .expect("No function found (or mismatched types)");

    let res = f.call(false);
    assert!(res);

    let res = f.call(true);
    assert!(!res);
}

#[test]
fn register_on_optstr() {
    let rt = Runtime::from_lib(library! {
        #[clone] type OptStr = Val<Option<RotoString>>;

        impl Val<Option<RotoString>> {
            fn unwrap_or_empty(self) -> RotoString {
                self.0.unwrap_or_default()
            }
        }
    })
    .unwrap();

    let s = src!(
        r#"
        fn foo(x: OptStr) -> String {
            x.unwrap_or_empty()
        }
    "#
    );

    let mut p = compile_with_runtime(s, rt);
    let f = p
        .get_function::<fn(Val<Option<RotoString>>) -> RotoString>("foo")
        .expect("No function found (or mismatched types)");

    let res = f.call(Val(None));
    assert_eq!(res, "".into());

    let res = f.call(Val(Some("hello".into())));
    assert_eq!(res, "hello".into());
}

#[test]
fn register_closure() {
    let some_number = 10;

    let rt = Runtime::from_lib(library! {
        let get = move || { some_number };
    })
    .unwrap();

    let s = src!(
        r#"
        fn foo() -> i32 {
            get()
        }
        "#
    );

    let mut p = compile_with_runtime(s, rt);
    let f = p
        .get_function::<fn() -> i32>("foo")
        .expect("No function found (or mismatched types)");

    let res = f.call();
    assert_eq!(res, 10);
}

#[test]
fn increment_via_closure() {
    static COUNTER: AtomicI32 = AtomicI32::new(0);

    let runtime = Runtime::from_lib(library! {
        let inc = || {
            COUNTER.fetch_add(1, Ordering::Relaxed)
        };
    })
    .unwrap();

    let s = src!(
        r#"
        fn foo() {
            inc();
            inc();
        }
        "#
    );

    let mut p = compile_with_runtime(s, runtime);
    let f = p
        .get_function::<fn()>("foo")
        .expect("No function found (or mismatched types)");

    f.call();
    assert_eq!(COUNTER.load(Ordering::Relaxed), 2);
}

#[test]
fn call_runtime_function_in_f_string() {
    let s = src!(
        r#"
       fn foo() -> String {
           f"foo{gimme_an_asn()}bar"
       }
    "#
    );

    let rt = Runtime::from_lib(library! {
        fn gimme_an_asn() -> Asn {
            Asn::from_u32(2)
        }
    })
    .unwrap();

    let mut p = compile_with_runtime(s, rt);
    let f = p
        .get_function::<fn() -> RotoString>("foo")
        .expect("No function found (or mismatched types)");

    let res = f.call();
    assert_eq!(res, "fooAS2bar".into());
}

#[test]
fn f32_issue() {
    let s = src!(
        r#"
       fn foo() {
           let x = 5.0;
           let y: f32 = 2.0;
           let z: f32 = x * y;
       }
    "#
    );

    let rt = Runtime::from_lib(library! {
        fn rand() -> f32 {
            10.0
        }
    })
    .unwrap();

    let mut p = compile_with_runtime(s, rt);
    let f = p
        .get_function::<fn()>("foo")
        .expect("No function found (or mismatched types)");

    f.call();
}

#[test]
fn register_module() {
    let s = src!(
        r#"
       import math.{PI, sin, cos};

       fn foo() -> f32 {
           cos(PI) + sin(PI)
       }
    "#
    );

    let rt = Runtime::from_lib(library! {
        mod math {
            const PI: f32 = std::f32::consts::PI;

            /// The sine of the radian argument x.
            fn sin(x: f32) -> f32 {
                x.sin()
            }

            /// The cosine of the radian argument x.
            fn cos(x: f32) -> f32 {
                x.cos()
            }
        }
    })
    .unwrap();

    let mut p = compile_with_runtime(s, rt);
    let f = p
        .get_function::<fn() -> f32>("foo")
        .expect("No function found (or mismatched types)");

    let res = f.call();
    assert!(-1.1 < res && res < -0.9);
}

#[test]
fn register_type_in_module() {
    let s = src!(
        r#"
       fn main() -> u32 {
           foo.Foo.new().bar()
       }
    "#
    );

    #[derive(Clone, Hash, PartialEq, Debug)]
    struct Foo(u32);

    let rt = Runtime::from_lib(library! {
        mod foo {
            #[clone] type Foo = Val<Foo>;

            impl Val<Foo> {
                fn new() -> Self {
                    Val(Foo(3))
                }

                fn bar(self) -> u32 {
                    self.0.0
                }
            }
        }
    })
    .unwrap();

    let mut p = compile_with_runtime(s, rt);
    let f = p
        .get_function::<fn() -> u32>("main")
        .expect("No function found (or mismatched types)");

    let res = f.call();
    assert_eq!(res, 3);
}

#[test]
fn assignment_with_question_mark() {
    let s = src!(
        r#"
        fn foo() -> ()? {
            let x: String? = None;
            let y = "hello";
            y = x?;
            Some(())
        }
    "#
    );
    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> Option<()>>("foo").unwrap();
    f.call();
}

#[test]
fn prefix_eq() {
    let s = src!(
        r#"
        fn foo() -> bool {
            let x = 10.0.0.0 / 10;
            let y = 10.0.0.0 / 10;
            x == y
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> bool>("foo").unwrap();
    f.call();
}

#[test]
fn define_enum_type() {
    let s = src!(
        "
       enum Foo {
           Bar,
           Baz,
       }

       fn make_foo(x: bool) -> Foo {
           if x {
               Foo.Bar
           } else {
               Foo.Baz
           }
       }

       fn match_on_foo(x: bool) -> i32 {
           match make_foo(x) {
               Bar => 10,
               Baz => 20,
           }
       }
    "
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(bool) -> i32>("match_on_foo").unwrap();

    let res = f.call(true);
    assert_eq!(res, 10);

    let res = f.call(false);
    assert_eq!(res, 20);
}

#[test]
fn haskeller_wants_to_feel_at_home() {
    let s = src!(
        "
       enum Maybe {
           Just(i32),
           Nothing,
       }

       import Maybe.{Just, Nothing};

       fn from_option(x: i32?) -> Maybe {
           match x {
               None => Nothing,
               Some(x) => Just(x)
           }
       }

       fn to_option(x: Maybe) -> i32? {
           match x {
               Nothing => None,
               Just(x) => Some(x),
           }
       }

       fn useless(x: i32?) -> i32? {
           to_option(from_option(x))
       }
    "
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn(Option<i32>) -> Option<i32>>("useless")
        .unwrap();

    let res = f.call(Some(5));
    assert_eq!(res, Some(5));

    let res = f.call(None);
    assert_eq!(res, None);
}

#[test]
fn generic_haskeller_wants_to_feel_at_home() {
    let s = src!(
        "
       enum Maybe[T] {
           Just(T),
           Nothing,
       }

       import Maybe.{Just, Nothing};

       fn from_option(x: i32?) -> Maybe[i32] {
           match x {
               None => Nothing,
               Some(x) => Just(x)
           }
       }

       fn to_option(x: Maybe[i32]) -> i32? {
           match x {
               Nothing => None,
               Just(x) => Some(x),
           }
       }

       fn useless(x: i32?) -> i32? {
           to_option(from_option(x))
       }
    "
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn(Option<i32>) -> Option<i32>>("useless")
        .unwrap();

    let res = f.call(Some(5));
    assert_eq!(res, Some(5));

    let res = f.call(None);
    assert_eq!(res, None);
}

#[test]
fn match_on_empty_enum() {
    let s = src!(
        "
        enum Foo {}

        fn foo(x: Foo) {
            match x {}
        }
    "
    );

    let _pkg = compile(s);
}

#[test]
fn match_on_empty_enum_2() {
    let s = src!(
        "
        enum Foo {}

        fn foo() {
            let x: Foo = return;
            match x {}
        }
    "
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> ()>("foo").unwrap();
    f.call()
}

#[test]
fn match_on_uninhabited_variant() {
    let s = src!(
        "
        enum Foo { Baz(!) }

        fn foo(x: Foo) {
            match x {
                Baz(x) => {}
            }
        }
    "
    );

    let _pkg = compile(s);
}

#[test]
fn lets_make_a_result() {
    let s = src!(
        "
        enum Result[T, E] {
            Ok(T),
            Err(E),
        }

        import Result.{Ok, Err};

        fn from(x: Verdict[i32, u32]) -> Result[i32, u32] {
           match x {
               Reject(x) => Err(x),
               Accept(x) => Ok(x)
           }
        }

        fn to(x: Result[i32, u32]) -> Verdict[i32, u32] {
           match x {
               Ok(x) => Verdict.Accept(x),
               Err(x) => Verdict.Reject(x),
           }
        }

        fn useless(x: Verdict[i32, u32]) -> Verdict[i32, u32] {
           to(from(x))
        }
    "
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn(Verdict<i32, u32>) -> Verdict<i32, u32>>("useless")
        .unwrap();
    assert_eq!(f.call(Verdict::Accept(2)), Verdict::Accept(2));
    assert_eq!(f.call(Verdict::Reject(4)), Verdict::Reject(4));
}

#[test]
fn enum_with_unused_type_param() {
    let s = src!(
        r#"
          enum Foo[T] { Bar }

          fn foo() {
              let x = Foo.Bar;
          }
        "#
    );
    let mut pkg = compile(s);
    let f = pkg.get_function::<fn()>("foo").unwrap();
    f.call();
}

#[test]
fn enum_with_never_type_param() {
    let s = src!(
        r#"
          enum Foo[T] { Bar }

          fn foo() {
              let x: Foo[!] = Foo.Bar;
          }
        "#
    );
    let mut pkg = compile(s);
    let f = pkg.get_function::<fn()>("foo").unwrap();
    f.call();
}

#[test]
fn generic_record() {
    let s = src!(
        "
        record Foo[T] {
            x: T,
        }

        fn wrap(x: i32) -> Foo[i32] {
            Foo { x: x }
        }

        fn unwrap(x: Foo[i32]) -> i32 {
            x.x
        }

        fn bar(x: i32) -> i32 {
            let y = wrap(x);
            unwrap(y)
        }
    "
    );
    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(i32) -> i32>("bar").unwrap();
    let res = f.call(23);
    assert_eq!(res, 23);
}

#[test]
fn generic_record_contains_option() {
    let s = src!(
        "
        record Foo[T] {
            x: T?,
        }

        fn wrap(x: i32?) -> Foo[i32] {
            Foo { x: x }
        }

        fn unwrap(x: Foo[i32]) -> i32? {
            x.x
        }

        fn bar(x: i32?) -> i32? {
            let y = wrap(x);
            unwrap(y)
        }
    "
    );
    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn(Option<i32>) -> Option<i32>>("bar")
        .unwrap();
    let res = f.call(None);
    assert_eq!(res, None);
    let res = f.call(Some(20));
    assert_eq!(res, Some(20));
}

#[test]
fn generic_record_inferred() {
    let s = src!(
        "
        record Foo[T] {
            x: T,
        }

        fn wrap(x: i32) -> Foo[i32] {
            { x: x } // this is now inferred to be Foo[i32]
        }

        fn unwrap(x: Foo[i32]) -> i32 {
            x.x
        }

        fn bar(x: i32) -> i32 {
            let y = wrap(x);
            unwrap(y)
        }
    "
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(i32) -> i32>("bar").unwrap();
    let res = f.call(23);
    assert_eq!(res, 23);
}

#[test]
fn generics_all_the_way_down() {
    let s = src!(
        "
        record Foo[T] {
            bar: Bar[T]?
        }

        record Bar[T] {
            inner: T
        }

        fn main(x: i32) -> i32 {
            let foo = Foo {
                bar: Some(Bar {
                    inner: x
                }),
            };
            match foo.bar {
                Some(bar) => bar.inner,
                None => 0,
            }
        }
    "
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(i32) -> i32>("main").unwrap();
    let res = f.call(23);
    assert_eq!(res, 23);
}

#[test]
fn char_literal() {
    let s = src!(
        r#"
        fn main() -> char {
            'a'
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> char>("main").unwrap();
    let res = f.call();
    assert_eq!(res, 'a');
}

#[test]
fn stringbuf() {
    let s = src!(
        r#"
        fn quote(s: String) -> String {
            let buf = StringBuf.new();
            buf.push_char('"');
            buf.push_string(s);
            buf.push_char('"');
            buf.as_string()
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn(RotoString) -> RotoString>("quote")
        .unwrap();
    let res = f.call("hello".into());
    assert_eq!(res, "\"hello\"".into());
}

#[test]
fn list_empty() {
    let s = src!(
        r#"
        fn main() {
            let list: List[i32] = List.new();
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> ()>("main").unwrap();
    f.call();
}

#[test]
fn list_basic() {
    let s = src!(
        r#"
        fn main() -> i32? {
            let list = List.new();
            list.push(5);
            list.get(0)
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> Option<i32>>("main").unwrap();
    let res = f.call();
    assert_eq!(res, Some(5));
}

#[test]
fn list_push_twice() {
    let s = src!(
        r#"
        fn main() -> i32? {
            let list = List.new();
            list.push(5);
            list.push(10);
            list.push(15);

            list.get(0)
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> Option<i32>>("main").unwrap();
    let res = f.call();
    assert_eq!(res, Some(5));
}

#[test]
fn list_get_many() {
    let s = src!(
        r#"
        fn main() -> i32? {
            let list = List.new();
            list.push(5);
            list.push(10);
            list.push(15);
            list.push(20);

            let a = list.get(0)?
                + list.get(1)?
                + list.get(2)?
                + list.get(3)?;

            Some(a)
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> Option<i32>>("main").unwrap();
    let res = f.call();
    assert_eq!(res, Some(50));
}

#[test]
fn list_len() {
    let s = src!(
        r#"
        fn main() -> u64 {
            let list = List.new();
            list.push(1);
            list.push(2);
            list.push(3);
            list.len()
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> u64>("main").unwrap();
    let res = f.call();
    assert_eq!(res, 3);
}

#[test]
fn list_is_empty_1() {
    let s = src!(
        r#"
        fn main() -> bool {
            let list = List.new();
            list.is_empty()
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> bool>("main").unwrap();
    let res = f.call();
    assert!(res);
}

#[test]
fn list_is_empty_2() {
    let s = src!(
        r#"
        fn main() -> bool {
            let list = List.new();
            list.push(5);
            list.is_empty()
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> bool>("main").unwrap();
    let res = f.call();
    assert!(!res);
}

#[test]
fn list_of_strings_1() {
    let s = src!(
        r#"
        fn main() -> String? {
            let list = List.new();
            list.push("hello");

            list.get(0)
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> Option<RotoString>>("main")
        .unwrap();
    let res = f.call();
    assert_eq!(res, Some("hello".into()));
}

#[test]
fn list_of_strings_2() {
    let s = src!(
        r#"
        fn main() -> String? {
            let list = List.new();
            list.push("hello");
            list.push("world");

            Some(f"{list.get(0)?} {list.get(1)?}")
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> Option<RotoString>>("main")
        .unwrap();
    let res = f.call();
    assert_eq!(res, Some("hello world".into()));
}

#[test]
fn list_through_script() {
    let s = src!(
        r#"
        fn main(x: List[u64]) -> List[u64] {
            x.push(3);
            x.push(4);
            x
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn(List<u64>) -> List<u64>>("main")
        .unwrap();

    let x = List::new();
    x.push(1);
    x.push(2);
    let res = f.call(x);
    assert_eq!(res.to_vec(), vec![1, 2, 3, 4]);
}

#[test]
fn list_of_lists() {
    let s = src!(
        r#"
        fn main() -> List[List[u64]] {
            let x = List.new();

            let a = List.new();
            a.push(1);
            a.push(2);

            let b = List.new();
            b.push(3);
            b.push(4);

            x.push(a);
            x.push(b);

            x
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> List<List<u64>>>("main").unwrap();

    let res = f.call();
    assert_eq!(
        res.to_vec().iter().map(|l| l.to_vec()).collect::<Vec<_>>(),
        vec![vec![1, 2], vec![3, 4]]
    );
}

#[test]
fn list_literal() {
    let s = src!(
        r#"
        fn main() -> List[u64] {
            [1, 2, 3, 4]
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> List<u64>>("main").unwrap();

    let res = f.call();
    assert_eq!(res.to_vec(), vec![1, 2, 3, 4]);
}

#[test]
fn list_concat() {
    let s = src!(
        r#"
        fn main() -> List[u64] {
            [1, 2, 3, 4].concat([5, 6, 7, 8])
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> List<u64>>("main").unwrap();

    let res = f.call();
    assert_eq!(res.to_vec(), vec![1, 2, 3, 4, 5, 6, 7, 8]);
}

#[test]
fn list_concat_strings() {
    let s = src!(
        r#"
        fn main() -> List[String] {
            ["a", "b"].concat(["c", "d"])
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> List<RotoString>>("main")
        .unwrap();

    let res = f.call();

    let expected: Vec<RotoString> =
        ["a", "b", "c", "d"].into_iter().map(Into::into).collect();
    assert_eq!(res.to_vec(), expected);
}

#[test]
fn list_swap() {
    let s = src!(
        r#"
        fn main() -> List[i32] {
            let x = [1, 2, 3, 4];
            x.swap(1, 2);
            x.swap(0, 3);
            x
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> List<i32>>("main").unwrap();

    let res = f.call();

    let expected: Vec<i32> = vec![4, 3, 2, 1];
    assert_eq!(res.to_vec(), expected);
}

#[test]
fn list_set() {
    let s = src!(
        r#"
        fn main() -> List[String] {
            let x = ["a", "b", "c"];
            if !x.set(1, "d") {
                return [];
            }
            if x.set(3, "e") {
                return [];
            }
            x
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> List<RotoString>>("main")
        .unwrap();

    let res = f.call();

    let expected: Vec<RotoString> =
        ["a", "d", "c"].into_iter().map(Into::into).collect();
    assert_eq!(res.to_vec(), expected);
}

#[test]
fn list_clear() {
    let s = src!(
        r#"
        fn main(list: List[String]) {
            list.clear();
            list.push("foo");
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(List<RotoString>)>("main").unwrap();

    let list = List::from(["one".into(), "two".into(), "three".into()]);
    f.call(list.clone());

    assert_eq!(list.to_vec(), vec!["foo".into()]);
}

#[test]
fn list_remove() {
    let s = src!(
        r#"
        fn main() -> List[String] {
            let x = ["zero", "one", "two"];
            x.remove(0);
            x.remove(1);
            x
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> List<RotoString>>("main")
        .unwrap();

    let res = f.call();

    assert_eq!(res.to_vec(), vec!["one".into()]);
}

#[test]
fn list_plus_strings() {
    let s = src!(
        r#"
        fn main() -> List[String] {
            ["a", "b"] + ["c", "d"]
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> List<RotoString>>("main")
        .unwrap();

    let res = f.call();

    let expected: Vec<RotoString> =
        ["a", "b", "c", "d"].into_iter().map(Into::into).collect();
    assert_eq!(res.to_vec(), expected);
}

#[test]
fn list_of_options() {
    let s = src!(
        r#"
        fn main() -> List[i32?] {
            [Some(1), None, Some(2), None]
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> List<Option<i32>>>("main")
        .unwrap();

    let res = f.call();

    let expected = vec![Some(1), None, Some(2), None];
    assert_eq!(res.to_vec(), expected);
}

#[test]
fn list_of_option_of_strings() {
    let s = src!(
        r#"
        fn main() -> List[String?] {
            [Some("hello"), None, Some("bonjour"), None]
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> List<Option<RotoString>>>("main")
        .unwrap();

    let res = f.call();

    let expected: Vec<Option<RotoString>> =
        vec![Some("hello".into()), None, Some("bonjour".into()), None];
    assert_eq!(res.to_vec(), expected);
}

#[test]
fn for_loop() {
    let s = src!(
        r#"
        fn main() -> u64 {
            let total = 0;
            for x in [1, 2, 3, 4] {
                total = total + x;
            }
            total
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> u64>("main").unwrap();

    let res = f.call();

    assert_eq!(res, 10);
}

#[test]
fn for_loop_strings() {
    let s = src!(
        r#"
        fn main() -> String {
            let total = "";
            for x in ["a", "b", "c", "d"] {
                total = total + x;
            }
            total
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    let res = f.call();

    assert_eq!(res, "abcd".into());
}

#[test]
fn empty_for_loop() {
    let s = src!(
        r#"
        fn main() -> u64 {
            let total = 0;
            for x in [] {
                total = total + x;
            }
            total
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> u64>("main").unwrap();

    let res = f.call();

    assert_eq!(res, 0);
}

#[test]
fn continue_while_loop() {
    let s = src!(
        r#"
        fn main() -> u64 {
            let tot = 0;
            let x = 0;
            while x < 10 {
                if x % 2 == 0 {
                    x += 1;
                    continue;
                }
                tot += x;
                x += 1;
            }
            tot
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> u64>("main").unwrap();

    let res = f.call();

    assert_eq!(res, 1 + 3 + 5 + 7 + 9);
}

#[test]
fn continue_for_loop() {
    let s = src!(
        r#"
        fn main() -> u64 {
            let tot = 0;
            for x in [1, 2, 3, 4, 5, 6, 7, 8, 9] {
                if x % 2 == 0 {
                    continue;
                }
                tot += x;
            }
            tot
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> u64>("main").unwrap();

    let res = f.call();

    assert_eq!(res, 1 + 3 + 5 + 7 + 9);
}

#[test]
fn break_while_loop() {
    let s = src!(
        r#"
        fn main() -> u64 {
            let tot = 0;
            let x = 0;
            while true {
                if x > 7 {
                    break;
                }
                tot += x;
                x += 1;
            }
            tot
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> u64>("main").unwrap();

    let res = f.call();

    assert_eq!(res, 1 + 2 + 3 + 4 + 5 + 6 + 7);
}

#[test]
fn break_for_loop() {
    let s = src!(
        r#"
        fn main() -> u64 {
            let tot = 0;
            for x in [1, 2, 3, 4, 5, 6, 7, 8, 9] {
                if x > 7 {
                    break;
                }
                tot += x;
            }
            tot
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> u64>("main").unwrap();

    let res = f.call();

    assert_eq!(res, 1 + 2 + 3 + 4 + 5 + 6 + 7);
}

#[test]
fn continue_for_loop_string() {
    let s = src!(
        r#"
        fn main() -> String {
            let tot = "";
            for x in ["foo", "bar", "fool", "bool", "foot"] {
                if !x.starts_with("foo") {
                    continue;
                }
                tot += x;
            }
            tot
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    let res = f.call();

    assert_eq!(res, "foofoolfoot".into());
}

#[test]
fn break_for_loop_string() {
    let s = src!(
        r#"
        fn main() -> String {
            let tot = "";
            for x in ["foo", "bar", "fool", "bool", "foot"] {
                if x == "bool" {
                    break;
                }
                tot += x;
            }
            tot
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    let res = f.call();

    assert_eq!(res, "foobarfool".into());
}

#[test]
fn cartesian_for_loop() {
    let s = src!(
        r#"
        fn main() -> u64 {
            let total = 0;
            for x in [1, 2, 3, 4] {
                for y in [1, 2, 3, 4] {
                    total = total + x * y;
                }
            }
            total
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> u64>("main").unwrap();

    let res = f.call();

    assert_eq!(res, 100);
}

#[test]
fn cloning_a_record_with_a_copy_field() {
    let s = src!(
        r#"
        record Foo {
            a: i64,
            b: String,
        }

        fn main() -> i64 {
            let x = Foo {
                a: 5,
                b: "hi",
            };
            let y = x;
            y.a
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> i64>("main").unwrap();

    let res = f.call();
    assert_eq!(res, 5);
}

#[test]
fn string_get() {
    let s = src!(
        r#"
        fn main(i: u64) -> char? {
            "hello".chars().get(i)
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(u64) -> Option<char>>("main").unwrap();

    let res = f.call(2);
    assert_eq!(res, Some('l'));

    let res = f.call(0);
    assert_eq!(res, Some('h'));

    let res = f.call(10);
    assert_eq!(res, None);

    let res = f.call(5);
    assert_eq!(res, None);
}

#[test]
fn string_get_non_ascii() {
    let s = src!(
        r#"
        fn main(i: u64) -> char? {
            "Löwe 老虎 Léopard".chars().get(i)
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(u64) -> Option<char>>("main").unwrap();

    let res = f.call(1);
    assert_eq!(res, Some('ö'));

    let res = f.call(5);
    assert_eq!(res, Some('老'));

    let res = f.call(8);
    assert_eq!(res, Some('L'));

    let res = f.call(16);
    assert_eq!(res, None);
}

#[test]
fn string_slice() {
    let s = src!(
        r#"
        fn main(i: u64, j: u64) -> String? {
            "hello".chars().slice(i, j)
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn(u64, u64) -> Option<RotoString>>("main")
        .unwrap();

    let res = f.call(0, 2);
    assert_eq!(res, Some("he".into()));

    let res = f.call(0, 1);
    assert_eq!(res, Some("h".into()));

    let res = f.call(0, 5);
    assert_eq!(res, Some("hello".into()));

    let res = f.call(1, 3);
    assert_eq!(res, Some("el".into()));

    let res = f.call(0, 0);
    assert_eq!(res, Some("".into()));

    let res = f.call(1, 0);
    assert_eq!(res, None);

    let res = f.call(0, 8);
    assert_eq!(res, None);
}

#[test]
fn string_slice_non_ascii() {
    let s = src!(
        r#"
        fn main(i: u64, j: u64) -> String? {
            "Löwe 老虎 Léopard".chars().slice(i, j)
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn(u64, u64) -> Option<RotoString>>("main")
        .unwrap();

    let res = f.call(0, 4);
    assert_eq!(res, Some("Löwe".into()));

    let res = f.call(5, 7);
    assert_eq!(res, Some("老虎".into()));
    let res = f.call(8, 15);
    assert_eq!(res, Some("Léopard".into()));
}

#[test]
fn string_join() {
    let s = src!(
        r#"
        fn main(sep: String) -> String {
            ["h", "e", "l", "l", "o"].join(sep)
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn(RotoString) -> RotoString>("main")
        .unwrap();

    let res = f.call("".into());
    assert_eq!(res, "hello".into());

    let res = f.call(" ".into());
    assert_eq!(res, "h e l l o".into());
}

#[test]
fn string_split() {
    let s = src!(
        r#"
        fn main() -> List[String] {
            "one, two, three".split(", ")
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> List<RotoString>>("main")
        .unwrap();

    let res = f.call();
    assert_eq!(
        res.to_vec(),
        vec!["one".into(), "two".into(), "three".into()]
    );
}

#[test]
fn string_join_chars() {
    let s = src!(
        r#"
        fn main() -> String {
            String.from_chars(['h', 'e', 'l', 'l', 'o'])
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    let res = f.call();
    assert_eq!(res, "hello".into());
}

#[test]
fn string_replace() {
    let s = src!(
        r#"
        fn main() -> String {
            // Note: there are better ways to write this in Roto!
            "Hello $NAME".replace("$NAME", "John")
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    let res = f.call();
    assert_eq!(res, "Hello John".into());
}

#[test]
fn string_len() {
    let s = src!(
        r#"
        fn main(s: String) -> u64 {
            s.chars().len()
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(RotoString) -> u64>("main").unwrap();

    let res = f.call("hello".into());
    assert_eq!(res, 5);

    let res = f.call("老虎".into());
    assert_eq!(res, 2);
}

#[test]
fn string_chars() {
    let s = src!(
        r#"
        fn main() -> List[char] {
            "Rust!".chars().list()
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> List<char>>("main").unwrap();

    let res = f.call();
    assert_eq!(res.to_vec(), vec!['R', 'u', 's', 't', '!']);
}

#[test]
fn string_lines() {
    let s = src!(
        r#"
        fn main() -> List[String] {
            "One line\nAnd another".lines().list()
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> List<RotoString>>("main")
        .unwrap();

    let res = f.call();
    assert_eq!(res.to_vec(), vec!["One line".into(), "And another".into()]);
}

#[test]
fn string_trim() {
    let s = src!(
        r#"
        fn main() -> String {
            "  Rust!  ".trim()
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    let res = f.call();
    assert_eq!(res, "Rust!".into());
}

#[test]
fn string_trim_start() {
    let s = src!(
        r#"
        fn main() -> String {
            "  Rust!  ".trim_start()
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    let res = f.call();
    assert_eq!(res, "Rust!  ".into());
}

#[test]
fn string_trim_end() {
    let s = src!(
        r#"
        fn main() -> String {
            "  Rust!  ".trim_end()
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    let res = f.call();
    assert_eq!(res, "  Rust!".into());
}

#[test]
fn string_strip_prefix_found() {
    let s = src!(
        r#"
        fn main() -> String? {
            "RotoRust!".strip_prefix("Roto")
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> Option<RotoString>>("main")
        .unwrap();

    let res = f.call();
    assert_eq!(res, Some("Rust!".into()));
}

#[test]
fn string_strip_prefix_not_found() {
    let s = src!(
        r#"
        fn main() -> String? {
            "Rust!".strip_prefix("Roto")
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> Option<RotoString>>("main")
        .unwrap();

    let res = f.call();
    assert_eq!(res, None);
}

#[test]
fn string_strip_suffix_found() {
    let s = src!(
        r#"
        fn main() -> String? {
            "Rust!Roto".strip_suffix("Roto")
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> Option<RotoString>>("main")
        .unwrap();

    let res = f.call();
    assert_eq!(res, Some("Rust!".into()));
}

#[test]
fn string_strip_suffix_not_found() {
    let s = src!(
        r#"
        fn main() -> String? {
            "Rust!".strip_suffix("Roto")
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> Option<RotoString>>("main")
        .unwrap();

    let res = f.call();
    assert_eq!(res, None);
}

#[test]
fn string_splitn_exact() {
    let s = src!(
        r#"
        fn main() -> List[String] {
            "Rust!Roto!String".splitn(3, "!")
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> List<RotoString>>("main")
        .unwrap();

    let res = f.call();
    assert_eq!(res.to_vec(), ["Rust", "Roto", "String"].map(Into::into));
}

#[test]
fn string_splitn_less() {
    let s = src!(
        r#"
        fn main() -> List[String] {
            "Rust!Roto!String".splitn(2, "!")
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> List<RotoString>>("main")
        .unwrap();

    let res = f.call();
    assert_eq!(res.to_vec(), ["Rust", "Roto!String"].map(Into::into));
}

#[test]
fn string_rsplitn() {
    let s = src!(
        r#"
        fn main() -> List[String] {
            "Rust!Roto!String".rsplitn(2, "!")
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> List<RotoString>>("main")
        .unwrap();

    let res = f.call();
    assert_eq!(res.to_vec(), ["String", "Rust!Roto"].map(Into::into));
}

#[test]
fn string_line_slice() {
    let s = src!(
        r#"
        fn main(i: u64, j: u64) -> String? {
            "1\n2\n3\n4\n".lines().slice(i, j)
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn(u64, u64) -> Option<RotoString>>("main")
        .unwrap();

    let res = f.call(0, 2);
    assert_eq!(res, Some("1\n2\n".into()));
}

#[test]
fn record_equality() {
    let s = src!(
        r#"
        record Foo {
            a: i64,
            b: String,
        }

        fn main(check_eq: bool) -> bool {
            let x = Foo {
                a: 5,
                b: "hi",
            };

            let y = Foo {
                a: 5,
                b: "hi",
            };

            if check_eq {
                x == y
            } else {
                x != y
            }
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(bool) -> bool>("main").unwrap();

    assert!(f.call(true));
    assert!(!f.call(false));
}

#[test]
fn record_inequality() {
    let s = src!(
        r#"
        record Foo {
            a: i64,
            b: String,
        }

        fn main(check_eq: bool) -> bool {
            let x = Foo {
                a: 5,
                b: "hi",
            };

            let y = Foo {
                a: 5,
                b: "bye",
            };

            if check_eq {
                x == y
            } else {
                x != y
            }
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(bool) -> bool>("main").unwrap();

    assert!(!f.call(true));
    assert!(f.call(false));
}

#[test]
fn option_equality() {
    let s = src!(
        r#"
        fn main(a: u64?, b: u64?) -> bool {
            a == b
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn(Option<u64>, Option<u64>) -> bool>("main")
        .unwrap();

    assert!(f.call(None, None));
    assert!(f.call(Some(10), Some(10)));
    assert!(f.call(Some(20), Some(20)));
    assert!(!f.call(Some(10), None));
    assert!(!f.call(None, Some(10)));
    assert!(!f.call(Some(20), Some(10)));
}

#[test]
fn option_inequality() {
    let s = src!(
        r#"
        fn main(a: u64?, b: u64?) -> bool {
            a != b
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn(Option<u64>, Option<u64>) -> bool>("main")
        .unwrap();

    assert!(!f.call(None, None));
    assert!(!f.call(Some(10), Some(10)));
    assert!(!f.call(Some(20), Some(20)));
    assert!(f.call(Some(10), None));
    assert!(f.call(None, Some(10)));
    assert!(f.call(Some(20), Some(10)));
}

#[test]
fn list_equality() {
    let s = src!(
        r#"
        fn main(choice: bool) -> bool {
            let x = if choice {
                [1, 2, 3]
            } else {
                [1, 2, 4]
            };
            [1, 2, 3] == x
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(bool) -> bool>("main").unwrap();

    assert!(f.call(true));
    assert!(!f.call(false));
}

#[test]
fn list_inequality() {
    let s = src!(
        r#"
        fn main(choice: bool) -> bool {
            let x = if choice {
                [1, 2, 3]
            } else {
                [1, 2, 4]
            };
            [1, 2, 3] != x
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(bool) -> bool>("main").unwrap();

    assert!(!f.call(true));
    assert!(f.call(false));
}

#[test]
fn unit_field_equality() {
    let s = src!(
        r#"
        record Foo {
            x: i32,
            u: (),
        }

        fn main(x: i32) -> bool {
            Foo { x: 1, u: () } == Foo { x: x, u: () }
        }
        "#
    );

    let mut p = compile(s);
    let f = p.get_function::<fn(i32) -> bool>("main").unwrap();

    assert!(f.call(1));
    assert!(!f.call(2));
}

#[test]
fn unit_variant_field_equality() {
    let s = src!(
        r#"
        enum Foo {
            A((), i32),
            B,
        }

        fn main(x: i32) -> bool {
            Foo.A((), 1) == Foo.A((), x)
        }
        "#
    );

    let mut p = compile(s);
    let f = p.get_function::<fn(i32) -> bool>("main").unwrap();

    assert!(f.call(1));
    assert!(!f.call(2));
}

#[test]
fn anonymous_record_equality() {
    let s = src!(
        r#"
        fn main(choice: bool) -> bool {
            let x = if choice {
                { a: false, b: "hi" }
            } else {
                { a: false, b: "bye" }
            };

            { a: false, b: "hi" } == x
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(bool) -> bool>("main").unwrap();

    assert!(f.call(true));
    assert!(!f.call(false));
}

#[test]
fn anonymous_record_inequality() {
    let s = src!(
        r#"
        fn main(choice: bool) -> bool {
            let x = if choice {
                { a: false, b: "hi" }
            } else {
                { a: false, b: "bye" }
            };

            { a: false, b: "hi" } != x
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(bool) -> bool>("main").unwrap();

    assert!(!f.call(true));
    assert!(f.call(false));
}

#[test]
fn list_contains_int() {
    let s = src!(
        r#"
        fn main(x: i32) -> bool {
            [1, 2, 3].contains(x)
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(i32) -> bool>("main").unwrap();

    assert!(!f.call(0));
    assert!(f.call(1));
    assert!(f.call(2));
    assert!(f.call(3));
    assert!(!f.call(4));
}

#[test]
fn list_contains_string() {
    let s = src!(
        r#"
        fn main(x: String) -> bool {
            ["Terts", "Jasper", "Luuk"].contains(x)
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(RotoString) -> bool>("main").unwrap();

    assert!(!f.call("Alex".into()));
    assert!(f.call("Terts".into()));
    assert!(f.call("Jasper".into()));
    assert!(f.call("Luuk".into()));
    assert!(!f.call("Martin".into()));
}

#[test]
fn list_index_int() {
    let s = src!(
        r#"
        fn main(x: i32) -> u64? {
            [10, 20, 30].index(x)
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(i32) -> Option<u64>>("main").unwrap();

    assert_eq!(f.call(0), None);
    assert_eq!(f.call(10), Some(0));
    assert_eq!(f.call(20), Some(1));
    assert_eq!(f.call(30), Some(2));
    assert_eq!(f.call(40), None);
}

#[test]
fn list_index_string() {
    let s = src!(
        r#"
        fn main(x: String) -> u64? {
            ["Terts", "Jasper", "Luuk"].index(x)
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn(RotoString) -> Option<u64>>("main")
        .unwrap();

    assert_eq!(f.call("Alex".into()), None);
    assert_eq!(f.call("Terts".into()), Some(0));
    assert_eq!(f.call("Jasper".into()), Some(1));
    assert_eq!(f.call("Luuk".into()), Some(2));
    assert_eq!(f.call("Martin".into()), None);
}

#[test]
fn block_expression() {
    let s = src!(
        r#"
        fn main(x: u64) -> u64 {
            let y = {
                let a = 2 * x;
                2 * a
            };
            y
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(u64) -> u64>("main").unwrap();

    assert_eq!(f.call(10), 40);
}

#[test]
fn simple_roto_constant() {
    let s = src!(
        r#"
        const FOO: u8 = 8;

        fn main() -> u8 {
            FOO
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> u8>("main").unwrap();

    let res = f.call();
    assert_eq!(res, 8);
}

#[test]
fn simple_roto_constant_string() {
    let s = src!(
        r#"
        const FOO: String = "foo";

        fn main() -> String {
            FOO
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    let res = f.call();
    assert_eq!(res, "foo".into());
}

#[test]
fn roto_constant_record_field() {
    let s = src!(
        r#"
        record Foo { x: u32, y: u32 }

        const FOO: Foo = Foo {
            x: 33,
            y: 42,
        };

        fn main() -> u32 {
            FOO.y
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> u32>("main").unwrap();

    assert_eq!(f.call(), 42);
}

#[test]
fn roto_constant_record_nested_string_field() {
    let s = src!(
        r#"
        record Bar { n: u32, s: String }
        record Foo { x: u32, inner: Bar }

        const FOO: Foo = Foo {
            x: 33,
            inner: Bar {
                n: 123,
                s: "Inner"
            }
        };

        fn main() -> String {
            FOO.inner.s
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    // Run twice to ensure that reading a field leaves constant intact
    assert_eq!(f.call(), "Inner".into());
    assert_eq!(f.call(), "Inner".into());
}

#[test]
fn simple_roto_constant_string_2() {
    let s = src!(
        r#"
        const BAR: String = "bar";
        const FOO: String = "foo" + BAR;

        fn main() -> String {
            FOO
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    let res = f.call();
    assert_eq!(res, "foobar".into());
}

#[test]
fn roto_constants_through_functions() {
    let s = src!(
        r#"
        const BAR: String = foofoo() + foofoo();
        const FOO: String = "foo";

        fn foofoo() -> String {
            FOO + FOO
        }

        fn main() -> String {
            BAR
        }
    "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    let res = f.call();
    assert_eq!(res, "foofoofoofoo".into());
}

#[test]
fn registered_constant_in_roto_constant() {
    let s = src!(
        r#"
         const FOO: u32 = BAR + 1;

         fn main() -> u32 {
             FOO
         }
       "#
    );

    let lib = library! {
        const BAR: u32 = 4;
    };

    let rt = Runtime::from_lib(lib).unwrap();

    let mut pkg = compile_with_runtime(s, rt);
    let f = pkg.get_function::<fn() -> u32>("main").unwrap();

    let res = f.call();
    assert_eq!(res, 5);
}

#[test]
fn runtime_type_constant() {
    let s = src!(
        r#"
         const FOO: Foo = Foo.new(4);

         fn main() -> Foo {
             FOO
         }
       "#
    );

    #[derive(Clone, Hash, PartialEq, Debug)]
    struct Foo {
        x: i32,
    }

    let lib = library! {
        #[clone] type Foo = Val<Foo>;

        impl Val<Foo> {
            fn new(x: i32) -> Self {
                Val(Foo { x })
            }
        }
    };

    let rt = Runtime::from_lib(lib).unwrap();

    let mut pkg = compile_with_runtime(s, rt);
    let f = pkg.get_function::<fn() -> Val<Foo>>("main").unwrap();

    let res = f.call();
    assert_eq!(res.0.x, 4);
}

#[test]
fn zero_sized_registered_type() {
    let s = src!(
        r#"
         fn main() -> Foo {
             let x = Foo.new();
             x.do_something();
             x
         }
       "#
    );

    #[derive(Clone, Hash, PartialEq, Debug)]
    struct Foo {}

    let lib = library! {
        #[clone] type Foo = Val<Foo>;

        impl Val<Foo> {
            fn new() -> Self {
                Val(Foo { })
            }

            fn do_something(self) {
                println!("did something");
            }
        }
    };

    let rt = Runtime::from_lib(lib).unwrap();

    let mut pkg = compile_with_runtime(s, rt);
    let f = pkg.get_function::<fn() -> Val<Foo>>("main").unwrap();

    let _res = f.call();
}

#[test]
fn zero_sized_type_as_argument() {
    let s = src!(
        r#"
        fn helper(x: ()) -> () {
            ()
        }

        fn main(x: ()) -> () {
            helper(x)
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(()) -> ()>("main").unwrap();

    f.call(());
}

#[test]
fn zero_sized_registered_type_as_argument() {
    let s = src!(
        r#"
        fn helper(app: Application) -> bool {
            true
        }

        fn main(app: Application) -> bool {
            helper(app)
        }
        "#
    );

    #[derive(Clone, Debug, Hash, PartialEq)]
    struct Application;

    let lib = library! {
         #[clone] type Application = Val<Application>;
    };

    let rt = Runtime::from_lib(lib).unwrap();

    let mut pkg = compile_with_runtime(s, rt);
    let f = pkg
        .get_function::<fn(Val<Application>) -> bool>("main")
        .unwrap();

    assert!(f.call(Val(Application)));
}

#[test]
fn string_eq_shortcircuit_or() {
    let s = src!(
        r#"
        fn main(s: String) -> bool {
            s == "a" || s == "b"
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(RotoString) -> bool>("main").unwrap();

    assert!(f.call("a".into()));
    assert!(f.call("b".into()));
    assert!(!f.call("c".into()));
}

#[test]
fn string_eq_shortcircuit_and() {
    let s = src!(
        r#"
        fn main(s: String) -> bool {
            s != "a" && s != "b"
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(RotoString) -> bool>("main").unwrap();

    assert!(!f.call("a".into()));
    assert!(!f.call("b".into()));
    assert!(f.call("c".into()));
}

#[test]
fn return_in_one_branch_of_if() {
    let s = src!(
        r#"
        fn or_executes(s: String) -> bool {
            if s == "a" {
                return true
            } else {
                false
            }
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn(RotoString) -> bool>("or_executes")
        .unwrap();

    assert!(f.call("a".into()));
    assert!(!f.call("c".into()));
}

#[test]
fn return_in_or_expression() {
    let s = src!(
        r#"
        fn or_executes(s: String) -> bool {
            { if s == "a" { return true } else { s == "b" } }
            || { if s == "c" { return true } else { s == "d" } }
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn(RotoString) -> bool>("or_executes")
        .unwrap();

    assert!(f.call("a".into()));
    assert!(f.call("b".into()));
    assert!(f.call("c".into()));
    assert!(f.call("d".into()));
    assert!(!f.call("e".into()));
}

#[test]
fn list_get_from_local() {
    let s = src!(
        r#"
        fn main() -> i32? {
            let foo = [42];
            foo.get(0)
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> Option<i32>>("main").unwrap();

    assert_eq!(f.call(), Some(42));
}

#[test]
fn list_get_from_const() {
    let s = src!(
        r#"
        const FOO: List[i32] = [42];
        fn main() -> i32? {
            FOO.get(0)
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> Option<i32>>("main").unwrap();

    assert_eq!(f.call(), Some(42));
}

#[test]
fn list_get_from_const_with_std() {
    let s = src!(
        r#"
        const FOO: std.List[std.i32] = [42];
        fn main() -> i32? {
            FOO.get(0)
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> Option<i32>>("main").unwrap();

    assert_eq!(f.call(), Some(42));
}

#[test]
fn get_functions_by_signature() {
    let s = src!(
        r#"
        fn return_42() -> i32 {
            42
        }
        fn return_67() -> i32 {
            67
        }
        fn greet() -> String {
            "Hello world!"
        }
        "#
    );

    let mut pkg = compile(s);

    let i32_funcs = pkg
        .get_functions_by_signature::<fn() -> i32>()
        .collect::<Vec<_>>();
    assert!(i32_funcs[0].0.starts_with("pkg.return_"));
    let i32_res = i32_funcs[0].1.call();
    assert!(i32_res == 42 || i32_res == 67);

    let mut verdict_funcs =
        pkg.get_functions_by_signature::<fn() -> Verdict<(), ()>>();
    assert!(verdict_funcs.next().is_none());
}

#[test]
fn module_type_in_args() {
    let s = src!("fn module_type_in_arg(request: dummy.Dummy) {}");

    #[derive(Clone, Hash, PartialEq, Debug)]
    struct Dummy;

    let dummy_lib = library! {
        #[clone] type Dummy = Val<Dummy>;

        impl Val<Dummy> {
            fn new() -> Self {
                Val(Dummy)
            }
        }
    };
    let rt = Runtime::from_lib(library! {
        mod dummy {
            include!(dummy_lib);
        }
    })
    .unwrap();

    let mut p = compile_with_runtime(s, rt);

    let f = p
        .get_function::<fn(Val<Dummy>)>("module_type_in_arg")
        .unwrap();

    f.call(Val(Dummy));
}

#[test]
fn hash_tests() {
    fn hash<T: std::hash::Hash>(x: T) -> u64 {
        use std::hash::Hasher;
        let mut h = std::hash::DefaultHasher::new();
        x.hash(&mut h);
        h.finish()
    }

    #[derive(Hash)]
    struct Foo {
        x: i32,
        y: i32,
    }

    let s = src!("fn main() -> u64 { std.hash(0i32) }");
    let f = compile(s).get_function::<fn() -> u64>("main").unwrap();
    assert_eq!(f.call(), hash(0i32));

    let s = src!("fn main() -> u64 { std.hash(5i32) }");
    let f = compile(s).get_function::<fn() -> u64>("main").unwrap();
    assert_eq!(f.call(), hash(5i32));

    // This one is not the same as Rust and that's fine.
    let s = src!("fn main() -> u64 { std.hash(Some(5)) }");
    let f = compile(s).get_function::<fn() -> u64>("main").unwrap();
    f.call();

    let s = src!(
        "
        record Foo { x: i32, y: i32 }
        fn main() -> u64 { std.hash(Foo { x: 10, y: 20 }) }"
    );
    let f = compile(s).get_function::<fn() -> u64>("main").unwrap();
    assert_eq!(f.call(), hash(Foo { x: 10, y: 20 }));

    let s = src!("fn main() -> u64 { std.hash({ x: 10, y: 20 }) }");
    let f = compile(s).get_function::<fn() -> u64>("main").unwrap();
    assert_eq!(f.call(), hash(Foo { x: 10, y: 20 }));

    // This one is not the same as Rust and that's fine.
    let s = src!("fn main() -> u64 { std.hash([1, 2, 3, 4, 5]) }");
    let f = compile(s).get_function::<fn() -> u64>("main").unwrap();
    f.call();

    let s = src!("fn main() -> u64 { std.hash(()) }");
    let f = compile(s).get_function::<fn() -> u64>("main").unwrap();
    assert_eq!(f.call(), hash(()));
}

#[test]
fn debug_primitives() {
    let s = src!(
        r#"
        fn main() -> String {
            std.debug({
                int: -5,
                float: 1.0,
                bool: true,
                char: '\n',
                string: "a\"b",
                asn: AS65000,
                ip: 192.0.2.1,
                prefix: 192.0.2.0/24,
                unit: (),
            })
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    assert_eq!(
        f.call(),
        r#"{ int: -5, float: 1.0, bool: true, char: '\n', string: "a\"b", asn: AS65000, ip: 192.0.2.1, prefix: 192.0.2.0/24, unit: () }"#.into()
    );
}

#[test]
fn debug_record() {
    let s = src!(
        "
        record Empty {}
        record Foo { y: i32, x: Empty }

        fn main() -> String {
            std.debug(Foo { x: Empty {}, y: 1 })
        }
        "
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    assert_eq!(f.call(), "{ y: 1, x: {} }".into());
}

#[test]
fn debug_enum() {
    let s = src!(
        r#"
        enum Foo { A, B(u8, String) }

        fn main(choice: bool) -> String {
            std.debug(if choice { Foo.A } else { Foo.B(1, "b") })
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn(bool) -> RotoString>("main").unwrap();

    assert_eq!(f.call(true), "A".into());
    assert_eq!(f.call(false), r#"B(1, "b")"#.into());
}

#[test]
fn debug_list() {
    let s = src!("fn main() -> String { std.debug([[1, 2], []]) }");

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    assert_eq!(f.call(), "[[1, 2], []]".into());
}

#[test]
fn debug_map() {
    let s = src!(
        r#"
        fn main() -> String {
            let map = Map.new();
            map.insert("A", 1);
            map.insert("B", 2);
            map.insert("C", 3);
            map.remove("A");
            std.debug(map)
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    assert_eq!(f.call(), r#"{"B": 2, "C": 3}"#.into());
}

#[test]
fn debug_empty_map() {
    let s = src!(
        "
        fn main() -> String {
            let map: Map[String, i32] = Map.new();
            std.debug(map)
        }
        "
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    assert_eq!(f.call(), "{}".into());
}

#[test]
fn debug_tuple() {
    let s = src!(
        r#"
        fn main() -> String {
            let x = (10, "hello");
            std.debug(x)
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    assert_eq!(f.call(), r#"(10, "hello")"#.into());
}

#[test]
fn debug_single_element_tuple() {
    let s = src!(
        r#"
        fn main() -> String {
            let x = (10,);
            std.debug(x)
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> RotoString>("main").unwrap();

    assert_eq!(f.call(), "(10,)".into());
}

#[test]
fn map_insert() {
    let s = src!(
        r#"
        fn main() -> Map[u32, u32] {
            let map = Map.new();
            map.insert(1, 10);
            map.insert(2, 20);
            map.insert(3, 30);
            map.insert(2, 200);
            map
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> Map<u32, u32>>("main").unwrap();

    let map = f.call();
    assert_eq!(map.get(1), Some(10));
    assert_eq!(map.get(2), Some(200));
    assert_eq!(map.get(3), Some(30));
    assert_eq!(map.get(4), None);
}

#[test]
fn map_insert_str() {
    let s = src!(
        r#"
        fn main() -> Map[String, String] {
            let map = Map.new();
            map.insert("A", "a");
            map.insert("B", "b");
            map.insert("C", "c");
            map.insert("B", "bbb");
            map
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> Map<RotoString, RotoString>>("main")
        .unwrap();

    let map = f.call();
    assert_eq!(map.get("A".into()), Some("a".into()));
    assert_eq!(map.get("B".into()), Some("bbb".into()));
    assert_eq!(map.get("C".into()), Some("c".into()));
    assert_eq!(map.get("Z".into()), None);
}

#[test]
fn map_insert_custom() {
    let s = src!(
        r#"
        fn main(x: String) -> i32? {
            let map = Map.new();
            map.insert("A", { x: 1, y: 2 });
            map.insert("B", { x: 3, y: 4 });
            map.insert("C", { x: 5, y: 6 });
            let rec = map.get(x)?;
            Some(rec.x + rec.y)
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn(RotoString) -> Option<i32>>("main")
        .unwrap();

    assert_eq!(f.call("A".into()), Some(3));
    eprintln!();
    assert_eq!(f.call("B".into()), Some(7));
    eprintln!();
    assert_eq!(f.call("C".into()), Some(11));
    eprintln!();
    assert_eq!(f.call("Z".into()), None);
}

#[test]
fn map_with_map_key() {
    let s = src!(
        r#"
        fn main() -> i32? {
            let map1 = Map.new();
            map1.insert("A", 1);
            map1.insert("B", 2);

            let map2 = Map.new();
            map2.insert("B", 2);
            map2.insert("A", 1);

            let map_map = Map.new();
            map_map.insert(map1, 3);

            map_map.get(map2)
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> Option<i32>>("main").unwrap();

    assert_eq!(f.call(), Some(3));
}

#[test]
fn map_clear_str() {
    let s = src!(
        r#"
        fn main() -> Map[String, i32] {
            let map = Map.new();
            for x in [1,2,3,4] {
                map.clear();
                map.insert("A", x);
                if x < 4 {
                    map.insert("B", x);
                }
            }
            map
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg
        .get_function::<fn() -> Map<RotoString, i32>>("main")
        .unwrap();

    let map = f.call();
    assert_eq!(map.get("A".into()), Some(4));
    assert_eq!(map.get("B".into()), None);
}

#[test]
fn map_remove_str() {
    let s = src!(
        r#"
        fn main() -> i32? {
            let map = Map.new();
            map.insert("A", 20);
            map.insert("B", 30);
            Some(map.remove("A")? + map.remove("B")?)
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> Option<i32>>("main").unwrap();

    assert_eq!(f.call(), Some(50));
}

#[test]
fn map_compaction() {
    let s = src!(
        r#"
        fn main() -> bool {
            let map = Map.new();

            // Add 20 elements
            let x = 0i32;
            while x < 20 {
                map.insert(x.to_string(), x.to_string());
                x += 1;
            }

            let capacity1 = map.capacity();

            // Remove 10 elements
            let y = 0i32;
            while y < 20 {
                map.remove(y.to_string());
                y += 2;
            }

            // Add 10 new elements
            let z = 20i32;
            while z < 30 {
                map.insert(z.to_string(), z.to_string());
                z += 1;
            }

            let capacity2 = map.capacity();

            capacity1 == capacity2
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> bool>("main").unwrap();

    assert!(f.call());
}

#[test]
fn pipe1() {
    let s = src!(
        r#"
        fn half(x: i32) -> i32? {
            if x % 2 == 0 { Some(x / 2) } else { None }
        }

        fn sub(x: i32, y: i32) -> i32 { x - y }

        fn double(x: i32) -> i32 { 2 * x }

        fn main(x: i32) -> i32? {
            let y = x + 1 |> half()? |> sub(10);
            y |> double |> Some
        }
    "#
    );

    let mut p = compile(s);

    let main = p.get_function::<fn(i32) -> Option<i32>>("main").unwrap();
    assert_eq!(main.call(3), Some(-16));
    assert_eq!(main.call(4), None);
}

#[test]
fn pipe2() {
    let s = src!(
        r#"
        fn greet(name: String) -> String {
            "Hello, " |> String.append(name) |> String.append("!")
        }
    "#
    );

    let mut p = compile(s);

    let greet = p
        .get_function::<fn(RotoString) -> RotoString>("greet")
        .unwrap();
    assert_eq!(greet.call("Roto".into()), "Hello, Roto!".into());
}

#[test]
fn tuple() {
    let s = src!(
        r#"
        fn main() -> i32 {
            let x = (10, 20);
            x.0 + x.1
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> i32>("main").unwrap();

    assert_eq!(f.call(), 30);
}

#[test]
fn tuple_explicit_type() {
    let s = src!(
        r#"
        fn main() -> i32 {
            let x: (i32, i32) = (10, 20);
            x.0 + x.1
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> i32>("main").unwrap();

    assert_eq!(f.call(), 30);
}

#[test]
fn tuple_with_trailing_comma() {
    let s = src!(
        r#"
        fn main() -> i32 {
            let x = (10, 20,);
            x.0 + x.1
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> i32>("main").unwrap();

    assert_eq!(f.call(), 30);
}

#[test]
fn not_a_tuple() {
    let s = src!(
        r#"
        fn main() -> i32 {
            let x = (10);
            x + 20
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> i32>("main").unwrap();

    assert_eq!(f.call(), 30);
}

#[test]
fn single_element_tuple() {
    let s = src!(
        r#"
        fn main() -> i32 {
            let x = (10,);
            x.0 + 20
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> i32>("main").unwrap();

    assert_eq!(f.call(), 30);
}

#[test]
fn nested_tuple() {
    let s = src!(
        r#"
        fn main() -> i32 {
            let x = ((10, 20), (30, 40));
            x.0.0 + x.0.1 + x.1.0 + x.1.1
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> i32>("main").unwrap();

    assert_eq!(f.call(), 100);
}

#[test]
fn float_like_tuple_index() {
    let s = src!(
        r#"
        fn main() -> i32 {
            let x = ({e10: 10},);
            x.
            0.e10
        }
        "#
    );

    let mut pkg = compile(s);
    let f = pkg.get_function::<fn() -> i32>("main").unwrap();

    assert_eq!(f.call(), 10);
}

#[test]
fn chain_assignment() {
    let s = src!(
        r#"
        fn main() -> i32 {
            let x = ();
            let y = 20;
            x = (y += 20);
            y
        }
    "#
    );

    let mut p = compile(s);

    let f = p.get_function::<fn() -> i32>("main").unwrap();
    assert_eq!(f.call(), 40);
}
