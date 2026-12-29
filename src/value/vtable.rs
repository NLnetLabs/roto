use std::hash::DefaultHasher;

use crate::{
    runtime::{
        extern_clone, extern_debug, extern_drop, extern_eq, extern_hash,
    },
    value::Value,
};

/// A placeholder type alias representing the type parameter of the extern "C" functions
type T = ();

/// A Roto clone function
pub type CloneFn = unsafe extern "C" fn(*mut T, *const T);

/// A Roto drop function
pub type DropFn = unsafe extern "C" fn(*mut T);

/// A Roto eq function
pub type EqFn = unsafe extern "C" fn(*const T, *const T) -> bool;

/// A Roto hash function
pub type HashFn = unsafe extern "C" fn(*mut DefaultHasher, *const T);

/// A Roto debug function
pub type DebugFn = unsafe extern "C" fn(*mut String, *const T);

/// Vtable of Roto values
///
/// This struct can be generated for every Roto value and contains the functions that
/// are available for all types. This type can be used to work with values of unknown
/// types.
///
/// If a registered function asks for this value, the compiler will ensure that the vtable
/// of the correct type is generated on demand. This should generally not be constructed
/// or modified.
#[derive(Clone, Hash, Debug)]
#[repr(C)]
pub struct VTable {
    size: usize,
    align: usize,

    /// Copies the value behind its second argument to the first
    ///
    /// It should only be `None` for `Copy` types.
    pub clone_fn: Option<CloneFn>,

    /// Drops the value behind its argument in place
    ///
    /// It should only be `None` for types that can be trivially dropped.
    pub drop_fn: Option<DropFn>,

    /// Determines whether two values of this type are equal
    pub eq_fn: EqFn,

    /// Compute the hash of this value.
    pub hash_fn: HashFn,

    /// Appends the debug representation to the buffer.
    pub debug_fn: DebugFn,
}

impl VTable {
    pub fn of<T: Value>() -> Self
    where
        T::Transformed: PartialEq,
    {
        let drop_fn: Option<DropFn> =
            std::mem::needs_drop::<T::Transformed>()
                .then_some(extern_drop::<T::Transformed> as DropFn);

        let clone_fn: Option<CloneFn> = Some(extern_clone::<T::Transformed>);

        let eq_fn: EqFn = extern_eq::<T::Transformed>;

        let hash_fn: HashFn = extern_hash::<T>;

        let debug_fn: DebugFn = extern_debug::<T>;

        VTable {
            size: std::mem::size_of::<T>(),
            align: std::mem::align_of::<T>(),
            clone_fn,
            drop_fn,
            eq_fn,
            hash_fn,
            debug_fn,
        }
    }

    pub fn new(
        size: usize,
        align: usize,
        clone_fn: Option<CloneFn>,
        drop_fn: Option<DropFn>,
        eq_fn: EqFn,
        hash_fn: HashFn,
        debug_fn: DebugFn,
    ) -> Self {
        Self {
            size,
            align,
            clone_fn,
            drop_fn,
            eq_fn,
            hash_fn,
            debug_fn,
        }
    }

    pub fn layout(&self) -> std::alloc::Layout {
        std::alloc::Layout::from_size_align(self.size, self.align).unwrap()
    }

    pub fn size(&self) -> usize {
        self.size
    }

    pub fn align(&self) -> usize {
        self.align
    }
}
