use crate::{
    Context, Runtime, library,
    load::{FileSpec, FileTree, Load},
    pipeline::RotoReport,
    runtime::context::OptCtx,
    source_file, src,
    value::Val,
};

#[track_caller]
fn typecheck(loaded: FileTree) -> Result<(), RotoReport> {
    typecheck_with_runtime(loaded, Runtime::new())
}

#[track_caller]
fn typecheck_with_runtime(
    loaded: FileTree,
    rt: Runtime<impl OptCtx>,
) -> Result<(), RotoReport> {
    let res = loaded.load().unwrap().resolve(&rt).unwrap().parse();

    let res = match res {
        Ok(res) => res,
        Err(err) => {
            println!("{err}");
            panic!("Parse Error");
        }
    };

    // Unwrap on parse because a parse error in this file is never correct.
    // We only want to test for type errors.
    if let Err(e) = res.typecheck(&rt) {
        println!("{e}");
        Err(e)
    } else {
        Ok(())
    }
}

#[test]
fn empty() {
    let s = src!("");
    assert!(typecheck(s).is_ok());
}

#[test]
fn one_record() {
    let s = src!("record Foo { a: u32 }");
    assert!(typecheck(s).is_ok());
}

#[test]
fn declared_multiple_times() {
    let s = src!(
        "
        record Foo { a: u32 }
        record Foo { a: u32 }
    "
    );
    assert!(typecheck(s).is_err());
}

#[test]
fn double_field() {
    let s = src!(
        "
        record Foo { a: u32, a: u8 }
    "
    );
    assert!(typecheck(s).is_err());
}

#[test]
fn undeclared_type_in_record() {
    let s = src!("record Bar { f: Foo }");
    assert!(typecheck(s).is_err());
}

#[test]
fn nested_record() {
    let s = src!(
        "
        record Foo { a: { b: u32, c: u32 } }
    "
    );
    assert!(typecheck(s).is_ok());
}

#[test]
fn two_records() {
    let s = src!(
        "
        record Foo { a: u32 }
        record Bar { f: Foo }
    "
    );
    assert!(typecheck(s).is_ok());

    let s = src!(
        "
        record Bar { f: Foo }
        record Foo { a: u32 }
    "
    );
    assert!(typecheck(s).is_ok());
}

#[test]
fn record_cycle() {
    let s = src!(
        "
        record Foo { f: Foo }
    "
    );
    assert!(typecheck(s).is_err());

    let s = src!(
        "
        record Bar { f: Foo }
        record Foo { b: Bar }
    "
    );
    assert!(typecheck(s).is_err());

    let s = src!(
        "
        record A { x: B }
        record B { x: C }
        record C { x: D }
        record D { x: A }
    "
    );
    assert!(typecheck(s).is_err());

    let s = src!(
        "
        record A { x: B }
        record B { x: C }
        record C { x: { y: D } }
        record D { x: B }
    "
    );
    assert!(typecheck(s).is_err());
}

#[test]
fn record_containing_enum() {
    let s = src!(
        "
        enum Foo { Bar, Baz }
        record Quux { f: Foo }
    "
    );
    assert!(typecheck(s).is_ok());
}

#[test]
fn enum_cycle() {
    let s = src!(
        "
        enum Foo { Bar(Bar) }
        enum Bar { Foo(Foo) }
    "
    );
    assert!(typecheck(s).is_err());

    let s = src!(
        "
        enum One { Two(Two) }
        enum Two { Three(Three) }
        enum Three { Four(Four) }
        enum Four { One(One) }
    "
    );
    assert!(typecheck(s).is_err());
}

#[test]
fn record_and_enum_cycle() {
    let s = src!(
        "
        enum One { Two(Two) }
        record Two { three: Three }
        enum Three { Four(Four) }
        record Four { one: One }
    "
    );
    assert!(typecheck(s).is_err());
}

#[test]
fn record_diamond() {
    let s = src!(
        "
        record A { x: B, y: C }
        record B { x: D }
        record C { x: D }
        record D { }
    "
    );
    assert!(typecheck(s).is_ok());
}

#[test]
fn negation_on_unsigned_int_literal() {
    let s = src!(
        "
        fn negate() -> u32 {
            -5
        }
        "
    );

    assert!(typecheck(s).is_err());
}

#[test]
fn negation_unify_with_unsigned() {
    let s = src!(
        "
        fn negate(x: u32) -> u32 {
            let y = -5;
            x + y
        }
        "
    );

    assert!(typecheck(s).is_err());
}

#[test]
fn negation_on_unsigned_int() {
    let s = src!(
        "
        fn negate(x: u32) -> u32 {
            -x
        }
        "
    );

    assert!(typecheck(s).is_err());
}

#[test]
fn negation_on_string() {
    let s = src!(
        "
        fn negate(x: String) -> String {
            -x
        }
        "
    );

    assert!(typecheck(s).is_err());
}

#[test]
fn filter_map() {
    let s = src!(
        r#"
        filtermap blabla(foo: u32) {
            let a = "hello";
            let b = 0.0.0.0/10;
            let c = 192.168.0.0;

            accept
        }
    "#
    );
    assert!(typecheck(s).is_ok());
}

#[test]
fn filter_map_double_definition() {
    let s = src!(
        r#"
        filtermap blabla(foo: u32) {
            let a = "hello";
            let a = 0.0.0.0/10;

            accept
        }
    "#
    );
    assert!(typecheck(s).is_err());
}

#[test]
fn using_records() {
    let s = src!(
        r#"
        record Foo { a: String }

        filtermap bar(r: u32) {
            let a = Foo { a: "hello" };
            accept
        }
    "#
    );
    typecheck(s).unwrap();

    let s = src!(
        r#"
        record Foo { a: String }

        filtermap bar(r: u32) {
            let a = Foo { a: 0.0.0.0 };
            accept
        }
    "#
    );
    assert!(typecheck(s).is_err());

    let s = src!(
        r#"
        record Foo { a: string }

        filtermap bar(r: u32) {
            let a = Foo { };
            accept
        }
    "#
    );
    assert!(typecheck(s).is_err());
}

#[test]
fn let_type_annotation() {
    let s = src!(
        "
        fn foo() {
            let foo: u32 = 5;
        }
    "
    );
    typecheck(s).unwrap();

    let s = src!(
        "
        fn foo() {
            let foo: u32 = true;
        }
    "
    );
    typecheck(s).unwrap_err();

    let s = src!(
        "
        fn foo() {
            let foo: String = \"abc\";
        }
    "
    );
    typecheck(s).unwrap();

    let s = src!(
        "
        fn foo() {
            let foo: String = 5;
        }
    "
    );
    typecheck(s).unwrap_err();
}

#[test]
fn integer_inference() {
    let s = src!(
        "
        record Foo { x: u8 }

        filtermap my_map(r: u32) {
            let foo = Foo { x: 5 };
            accept
        }
    "
    );
    typecheck(s).unwrap();

    let s = src!(
        "
        record Foo { x: u8 }
        record Bar { x: u8 }

        filtermap my_map(r: u32) {
            let a = 5;
            let foo = Foo { x: a };
            accept
        }
    "
    );
    assert!(typecheck(s).is_ok());

    let s = src!(
        "
        record Foo { x: u8 }
        record Bar { x: u8 }

        filtermap my_map(r: u32) {
            let a = 5;
            let foo = Foo { x: a };
            let bar = Bar { x: a };
            accept
        }
    "
    );
    assert!(typecheck(s).is_ok());

    let s = src!(
        "
        record Foo { x: u8 }
        record Bar { x: u32 }

        filtermap my_map(r: u32) {
            let a = 5;
            let foo = Foo { x: a };
            let bar = Bar { x: a };
            accept
        }
    "
    );
    assert!(typecheck(s).is_err());

    let s = src!(
        "
        record Foo { x: u8 }
        record Bar { x: u32 }

        filtermap my_map(r: u32) {
            let foo = Foo { x: 5 };
            let bar = Bar { x: 5 };
            accept
        }
    "
    );
    assert!(typecheck(s).is_ok());
}

#[test]
fn assign_field_to_other_record() {
    let s = src!(
        "
        record Foo { x: u8 }
        record Bar { x: u8 }

        filtermap my_map(r: u32) {
            let foo = Foo { x: 5 };
            let bar = Bar { x: foo.x };
            accept
        }
    "
    );
    typecheck(s).unwrap();

    let s = src!(
        "
        record Foo { x: u8 }
        record Bar { x: u8 }

        filtermap my_map(r: u32) {
            let foo = Foo { x: 5 };
            let bar = Bar { x: foo.y };
            accept
        }
    "
    );
    assert!(typecheck(s).is_err());

    let s = src!(
        "
        record Foo { x: u8 }
        record Bar { x: u32 }

        filtermap my_map(r: u32) {
            let foo = Foo { x: 5 };
            let bar = Bar { x: foo.x };
            accept
        }
    "
    );
    assert!(typecheck(s).is_err());
}

#[test]
fn if_without_body() {
    let s = src!(
        "
           fn foo() {
               if true {}
           }
        "
    );

    assert!(typecheck(s).is_ok());
}

#[test]
fn ip_addr_method() {
    let s = src!(
        "
        filtermap my_map(r: u32) {
            let p = 10.10.10.10;
            let is_four = 1 + p.is_ipv4();
            accept
        }
    "
    );
    assert!(typecheck(s).is_err());

    let s = src!(
        "
        filtermap my_map(r: u32) {
            let p = 10.10.10.10;
            let is_four = true && p.is_ipv4();
            accept
        }
    "
    );
    assert!(typecheck(s).is_ok());
}

#[test]
fn ip_addr_method_of_method_return_type() {
    let s = src!(
        "
        filtermap my_map(r: u32) {
            let p = 10.10.10.10;
            let x = p.to_canonical().is_ipv4();
            accept
        }
    "
    );
    assert!(typecheck(s).is_ok());

    let s = src!(
        "
        filtermap my_map(r: u32) {
            let p = 10.10.10.10;
            let x = p.is_ipv4().to_canonical();
            accept
        }
    "
    );
    assert!(typecheck(s).is_err());
}

#[test]
fn prefix_method() {
    let s = src!(
        "
        filtermap my_map(r: u32) {
            let p = 10.10.10.10/20;
            let add = p.addr();
            accept
        }
    "
    );
    assert!(typecheck(s).is_ok());
}

#[test]
fn logical_expr() {
    let s = src!(
        "
        fn foo() -> bool {
            (10 == 10) || (10 == 11)
        }

        filtermap my_map(r: u32) {
            let p = 10.10.10.10/10;
            accept
        }
    "
    );
    typecheck(s).unwrap();

    let s = src!(
        r#"
        fn foo() -> Bool {
            (10 == 10) || ("hello" == 11)
        }

        filtermap my_map(r: u32) {
            let p = 10.10.10.10/10;
            accept
        }
    "#
    );
    typecheck(s).unwrap_err();
}

#[test]
#[ignore = "sending messages not supported yet"]
fn send_output_stream() {
    let s = src!(
        r#"
        output-stream stream contains Msg {
            foo: String
        }

        fn hello() {
            stream.send(Msg {
                foo: "hello",
            });
        }
        
        filtermap my_map(r: u32) {
            accept
        }
    "#
    );
    typecheck(s).unwrap();

    let s = src!(
        r#"
        output-stream stream contains Foo {
            foo: String
        }

        record Bar { bar: String }

        fn hello() {
            stream.send(Bar {
                bar: "hello",
            });
        }

        filtermap my_map(r: u32) {
            accept
        }
    "#
    );
    assert!(typecheck(s).is_err());

    let s = src!(
        r#"
        output-stream foos contains Foo {
            foo: String
        }

        output-stream bars contains Bar {
            bar: String
        }
        
        fn hello() {
            foos.send(Foo {
                foo: "hello",
            });
            bars.send(Bar {
                bar: "world",
            });
        }

        filtermap my_map(r: u32) {
            accept
        }
    "#
    );
    typecheck(s).unwrap();

    let s = src!(
        r#"
        output-stream foos contains Foo {
            foo: String
        }

        output-stream bars contains Bar {
            bar: String
        }

        fn hello() {
            foos.send(Foo {
                foo: "hello",
            });
            bars.send(Foo {
                foo: "world",
            });
        }
        
        filtermap my_map(r: u32) {
            accept
        }
    "#
    );
    assert!(typecheck(s).is_err());
}

#[test]
#[ignore = "sending messages is not supported yet"]
fn record_inference() {
    let s = src!(
        "
        output-stream s contains Msg { a: u32 }
        
        fn bar(a: Msg) {
            s.send(a);
        }
        
        filtermap foo(r: u32) { 
            let a = { a: 8 };
            bar(a);
            accept
        }
    "
    );
    typecheck(s).unwrap();

    let s = src!(
        "
        output-stream s contains Msg { a: u32 }
        
        fn bar(a: Msg) {
            s.send(a);
        }

        filtermap foo(r: u32) { 
            let a = { b: 8 };
            bar(a);
            accept
        }
    "
    );
    assert!(typecheck(s).is_err());

    let s = src!(
        "
        record A { a: u32 }

        fn bla(a: A, b: A) -> Bool {
            a == b
        }
        
        filtermap foo(r: u32) { 
            let a = { a: 8 };
            let b = A { a: 8 };
            if bla(a, b) {
                accept
            }
            reject
        }
    "
    );
    typecheck(s).unwrap();

    let s = src!(
        "
        record A { a: u32 }
        record B { a: u32 }

        fn bla() -> Bool {
            a == b && a == c
        }

        filtermap foo(r: u32) { 
            let a = { a: 8 };
            let b = A { a: 8 };
            let c = B { a: 8 };
            accept
        }
    "
    );
    assert!(typecheck(s).is_err());
}

#[test]
fn return_keyword() {
    let s = src!(
        "
        fn bar() -> bool {
            return true
        }
        
        filtermap foo(r: u32) { 
            accept
        }
    "
    );
    typecheck(s).unwrap();

    let s = src!(
        "
        fn bar() -> bool {
            return 2
        }
        
        filtermap foo(r: u32) { 
            accept
        }
    "
    );
    typecheck(s).unwrap_err();
}

#[test]
fn unit_block() {
    let s = src!(
        "
        // workaround for not having a ()
        fn unit() {}

        fn bar() -> Bool {
            unit();
        }

        filtermap foo(r: u32) { 
            accept
        }
    "
    );
    typecheck(s).unwrap_err();
}

#[test]
fn unreachable_expression() {
    let s = src!(
        "
        fn bar() -> Bool {
            return true;
            return false;
        }

        filtermap foo(r: u32) { 
            accept
        }
    "
    );
    typecheck(s).unwrap_err();
}

#[test]
fn while_body_return_does_not_make_loop_diverge() {
    let s = src!(
        "
        fn f(c: bool) -> i32 {
            while c {
                return 1
            };
        }
    "
    );
    typecheck(s).unwrap_err();
}

#[test]
fn for_body_return_does_not_make_loop_diverge() {
    let s = src!(
        "
        fn f(xs: List[i32]) -> i32 {
            for x in xs {
                return x
            };
        }
    "
    );
    typecheck(s).unwrap_err();
}

#[test]
fn while_body_diverging_if_else_does_not_make_loop_diverge() {
    let s = src!(
        "
        fn f(c: bool, d: bool) -> i32 {
            while c {
                if d { return 1 } else { return 2 }
            };
        }
    "
    );
    typecheck(s).unwrap_err();
}

#[test]
fn value_after_loop_with_returning_body() {
    let s = src!(
        "
        fn f(c: bool) -> i32 {
            while c {
                return 1
            }
            2
        }

        fn g(xs: List[i32]) -> i32 {
            for x in xs {
                return x
            }
            2
        }
    "
    );
    typecheck(s).unwrap();
}

#[test]
fn while_condition_return_makes_loop_diverge() {
    let s = src!(
        "
        fn f() -> i32 {
            while (return 1) {};
        }
    "
    );
    typecheck(s).unwrap();
}

#[test]
fn for_list_return_makes_loop_diverge() {
    let s = src!(
        "
        fn f() -> i32 {
            for x in (return 1) {};
        }
    "
    );
    typecheck(s).unwrap();
}

#[test]
fn runtime_function() {
    let rt = Runtime::from_lib(library! {
        fn pow(x: u32, y: u32) -> u32 {
            x.pow(y)
        }
    })
    .unwrap();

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
    typecheck_with_runtime(s, rt.clone()).unwrap();

    let s = src!(
        "
        filtermap main(x: u32) {
            let pow = 3;
            if pow(x, 2) > 100 {
                accept
            } else {
                reject
            }
        }
    "
    );
    typecheck_with_runtime(s, rt).unwrap_err();
}

#[test]
fn exp_negative_exponent_rejected() {
    let s = src!(
        "
        fn main() -> i32 {
            5 ** -1
        }
    "
    );
    assert!(typecheck(s).is_err());
}

#[test]
fn exp_negative_exponent_rejected2() {
    let s = src!(
        "
        fn main(x: i32, y: i32) -> i32 {
            x ** -y
        }
    "
    );
    assert!(typecheck(s).is_err());
}

#[test]
fn issue_51() {
    let s = src!(
        "
        filtermap main() {
            if true {
                foo;
            }
            accept
        }
    "
    );

    typecheck(s).unwrap_err();
}

#[test]
fn self_referential_variable() {
    let s = src!(
        "
        filtermap main() {
            let a = a;
            accept
        }
    "
    );

    typecheck(s).unwrap_err();
}

#[test]
fn reference_variable_later_declared() {
    let s = src!(
        "
        filtermap main() {
            let a = b;
            let b = 12;
            accept
        }
    "
    );

    typecheck(s).unwrap_err();
}

#[test]
fn reference_variable_from_parent_scope() {
    let s = src!(
        "
        filtermap main() {
            let a = 10;
            if true {
                accept a
            }
            let b = 20;
            accept b
        }
    "
    );

    typecheck(s).unwrap();
}

#[test]
fn reference_variable_from_child_scope() {
    let s = src!(
        "
        filtermap main() {
            if true {
                let a = 10;
            }
            let b = a;
            accept
        }
    "
    );

    typecheck(s).unwrap_err();
}

#[test]
fn shadow_variable() {
    let s = src!(
        "
        filtermap main() {
            let a = 10;
            let a = a + 1;
            accept
        }
    "
    );

    typecheck(s).unwrap_err();
}

#[test]
fn use_globals() {
    use routecore::bgp::communities::{Community, Wellknown};

    let s = src!(
        "
        filtermap main() {
            accept BLACKHOLE
        }
        "
    );

    let rt = Runtime::from_lib(library! {
        #[clone] type Community = Val<Community>;

        /// The well-known BLACKHOLE community
        const BLACKHOLE: Val<Community> = Val(Community::from(Wellknown::Blackhole));
    }).unwrap();

    typecheck_with_runtime(s, rt).unwrap();
}

#[test]
fn use_context() {
    #[derive(Clone, Context)]
    struct Ctx {
        /// boop
        pub foo: u8,
    }

    let rt = Runtime::new().with_context_type::<Ctx>().unwrap();

    let s = src!(
        "
        filtermap main() {
            accept foo;
        }
        "
    );

    typecheck_with_runtime(s, rt).unwrap();
}

#[test]
fn too_many_leading_super() {
    let s = src!(
        "
        import super.super;
        "
    );

    typecheck(s).unwrap_err();
}

#[test]
fn expected_module() {
    let pkg = source_file!(
        "pkg",
        "
            import foo.bar.baz;
        "
    );
    let foo = source_file!(
        "foo",
        "
            fn bar() {}
        "
    );

    let tree = FileTree::file_spec(FileSpec::Directory(
        pkg,
        vec![FileSpec::File(foo)],
    ));
    typecheck(tree).unwrap_err();
}

#[test]
fn silly_import_loop() {
    let pkg = source_file!(
        "pkg",
        "
            fn main(x: i32) -> i32 {
                foo.super.bar(x)    
            }

            fn bar(x: i32) -> i32 {
                2 * x
            }
        "
    );
    let foo = source_file!(
        "foo",
        "
        "
    );

    let tree = FileTree::file_spec(FileSpec::Directory(
        pkg,
        vec![FileSpec::File(foo)],
    ));
    typecheck(tree).unwrap_err();
}

#[test]
fn filtermap_calling_filtermap() {
    let s = src!(
        "
            filtermap foo() {
                accept 5
            }

            filtermap bar() {
                foo()
            }
        "
    );

    typecheck(s).unwrap();

    let s = src!(
        "
            filtermap bar() {
                foo()
            }

            filtermap foo() {
                accept 5
            }
        "
    );

    typecheck(s).unwrap();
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

    typecheck(s).unwrap();

    let s = src!(
        "
            fn foo() -> i32 {
                let x = false;
                x = x + 3;
                x
            }
        "
    );

    typecheck(s).unwrap_err();
}

#[test]
fn assignment_to_record() {
    let s = src!(
        "
            fn foo() -> i32 {
                let x = { bar: 4 };
                x.bar = x.bar + 3;
                x.bar
            }
        "
    );

    typecheck(s).unwrap();
}

#[test]
fn assignment_to_constant() {
    let s = src!(
        "
            const A: i32 = 0;

            fn foo() {
                A = 1;
            }
        "
    );

    typecheck(s).unwrap_err();

    let s = src!(
        "
            const A: i32 = 0;

            fn foo() {
                A += 1;
            }
        "
    );

    typecheck(s).unwrap_err();

    let s = src!(
        "
            const S: String = \"abc\";

            fn foo() {
                S = \"xyz\";
            }
        "
    );

    typecheck(s).unwrap_err();

    // A local variable that shadows a constant can still be assigned to
    let s = src!(
        "
            const A: i32 = 0;

            fn foo() -> i32 {
                let A = 5;
                A = 6;
                A
            }
        "
    );
    typecheck(s).unwrap();
}

#[test]
fn invalid_type_in_f_string() {
    let s = src!(
        r#"
            record Foo {
                x: i32,
            }

            fn foo() -> String {
                let y = Foo { x: 10 };
                f"Value is {y}"
            }
        "#
    );

    typecheck(s).unwrap_err();
}

#[test]
fn two_enums() {
    let s = src!(
        r#"
          enum Foo { Bar }
          enum Foo { Baz }  
        "#
    );
    typecheck(s).unwrap_err();
}

#[test]
fn assign_to_enum_with_different_type_param() {
    let s = src!(
        r#"
          enum Foo[T] { Bar(T) }

          fn foo() {
              let x: Foo[i32] = Foo.Bar(10);
              let y: Foo[f32] = x; // should error!
          }
        "#
    );
    typecheck(s).unwrap_err();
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
    typecheck(s).unwrap();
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
    typecheck(s).unwrap();
}

#[test]
fn generic_record_contains_itself_but_not_quite() {
    let s = src!(
        "
        record Foo[T] {
            x: Foo[i32],
        }
    "
    );

    typecheck(s).expect_err("type cycle!");
}

#[test]
fn assign_generic_to_another() {
    let s = src!(
        "
        record Foo[T] {
            x: T,
        }

        fn main() {
            let x = Foo { x: 10 };
            let y: Foo[u64] = Foo { x: 20 };
            y = x;
        }
    "
    );

    typecheck(s).unwrap();
}

#[test]
fn assign_generic_to_another_type() {
    let s = src!(
        "
        record Foo[T] {
            x: T,
        }

        fn main() {
            let x: Foo[i32] = Foo { x: 10 };
            let y: Foo[u64] = Foo { x: 20 };
            y = x;
        }
    "
    );

    typecheck(s).unwrap_err();
}

#[test]
fn simple_constant() {
    let s = src!(
        "
        const A: u32 = 4;

        fn foo() {
            let x: u32 = A;
        }       
     "
    );

    typecheck(s).unwrap();
}

#[test]
fn simple_constant_mismatch() {
    let s = src!(
        "
        const A: u32 = false;
     "
    );

    typecheck(s).unwrap_err();
}

#[test]
fn constant_self_reference() {
    let s = src!(
        "
        const A: u32 = A;
     "
    );

    typecheck(s).unwrap_err();
}

#[test]
fn constant_cycle() {
    let s = src!(
        "
        const A: u32 = B;
        const B: u32 = C;
        const C: u32 = D;
        const D: u32 = A;
     "
    );

    typecheck(s).unwrap_err();
}

#[test]
fn constant_cycle_through_function() {
    let s = src!(
        "
        const A: u32 = B;
        const B: u32 = foo();
        const C: u32 = D;
        const D: u32 = bar();

        fn foo() {
            C
        }

        fn bar() {
            A
        }
     "
    );

    typecheck(s).unwrap_err();
}

#[test]
fn complex_constant_dependencies() {
    let s = src!(
        "
        const A: u32 = foo(C);
        const B: u32 = 5;
        const C: u32 = 10;

        fn foo(n: u32) -> u32 {
            if n > 0 {
                B + bar(n-1)
            } else {
                0
            }
        }

        fn bar(n: u32) -> u32 {
            foo(n)
        }
     "
    );

    typecheck(s).unwrap();
}

#[test]
fn constant_using_constant() {
    let s = src!(
        "
        const A: u32 = 4;
        const B: u32 = A;
     "
    );

    typecheck(s).unwrap();
}

#[test]
fn stress_test_reference_analysis() {
    let s = src!(
        "
        const A: u32 = foo();
        const B: u32 = 10;

        fn foo() -> u32 {
            bar() + baz()
        }

        fn bar() -> u32 {
            B
        }

        fn baz() -> u32 {
            B
        }
     "
    );

    typecheck(s).unwrap();
}

#[test]
fn constant_uses_context() {
    #[derive(Clone, Context)]
    struct Ctx {
        pub foo: u8,
    }

    let rt = Runtime::new().with_context_type::<Ctx>().unwrap();

    let s = src!(
        "
        const FOO: u8 = foo;
        "
    );

    typecheck_with_runtime(s, rt).unwrap_err();
}

#[test]
fn constant_uses_context_indirectly() {
    #[derive(Clone, Context)]
    struct Ctx {
        pub foo: u8,
    }

    let rt = Runtime::new().with_context_type::<Ctx>().unwrap();

    let s = src!(
        "
        const FOO: u8 = my_func();

        fn my_func() -> u8 {
            foo
        }
        "
    );

    typecheck_with_runtime(s, rt).unwrap_err();
}

#[test]
fn constant_uses_context_very_indirectly() {
    #[derive(Clone, Context)]
    struct Ctx {
        pub foo: u8,
    }

    let rt = Runtime::new().with_context_type::<Ctx>().unwrap();

    let s = src!(
        "
        const FOO: u8 = my_func_1();

        fn my_func_1() -> u8 {
            my_func_2()
        }

        fn my_func_2() -> u8 {
            foo
        }
        "
    );

    typecheck_with_runtime(s, rt).unwrap_err();
}

#[test]
fn pipe_errors() {
    let s = src!(
        "
        fn double(x: i32) -> i32 { 2 * x }
        fn main() -> i32 { true |> double }
        "
    );
    assert!(typecheck(s).is_err());

    let s = src!(
        "
        fn main() -> i32 {
            let y = 1;
            3 |> y
        }
        "
    );
    assert!(typecheck(s).is_err());
}
