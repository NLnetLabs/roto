//! Implementation of Roto's maps
//!
//! Maps are complicated in Roto because they are generic. That means that the Rust code that implements
//! needs to operate on any element type.
//!
//! We have the following goals with this implementation:
//!
//!  - The map data structure should primarily be implemented in Rust instead of having special codegen for it,
//!    to make it easier to review and audit.
//!  - The map should be as simple as possible to pass from and to Rust.
//!  - We attempt to mirror the implementation of Rust's `HashMap`, but for now we use a simpler implementation
//!    that doesn't do any hashing.
//!  - Like any Roto type, it should be cheap to clone.
//!
//! We achieve this by implementing it as a type-erased map in Rust. For safety on the Rust side, we provide a
//! wrapper type that contains the type-erased map along with a proper type parameters. The map is also wrapped
//! in a `Arc<Mutex<_>>`
#![deny(clippy::missing_safety_doc)]
#![deny(clippy::undocumented_unsafe_blocks)]

use std::{
    alloc::{Layout, handle_alloc_error},
    hash::{BuildHasher, DefaultHasher, Hash, Hasher, RandomState},
    ptr::NonNull,
    sync::{Arc, Mutex},
};

use crate::{runtime::layout::LayoutBuilder, value::VTable};

/// The functions for list operations that we call from Roto
pub mod ffi {
    use std::ptr::NonNull;

    use crate::value::RotoOption;

    use super::ErasedMap;

    // We use `*mut ()` and `NonNull<()>` to represent `*mut T` and
    // `NonNull<T>`. To make that clear, we alias `()` here so we can use `T`
    // as a fake type parameter.
    type K = ();
    type V = ();

    ///
    ///
    /// # Safety
    ///
    ///  - `key_ptr` must be a valid reference to a value of `K`.
    pub unsafe fn map_get(
        out: *mut RotoOption<V>,
        this: ErasedMap,
        key_ptr: NonNull<K>,
    ) {
        let raw = this.0.lock().unwrap();

        // SAFETY: 1 is the discriminant of `None`. We asserted that
        // `out` must be a valid RotoOption<T>.
        unsafe { out.cast::<u8>().write(1) };

        // SAFETY: We require that `key_ptr` is a valid reference to a value
        // of `K`.
        let value_ptr = unsafe { raw.get(key_ptr) };
        match value_ptr {
            None => {
                // Nothing to do
            }
            Some(value_ptr) => {
                let size = raw.value_vtable.size();
                let alignment = raw.value_vtable.align();
                let offset = 1usize.next_multiple_of(alignment);

                // SAFETY: `out` is an uninitialized properly aligned value of
                // RotoOption<T> so we can write the V at the right alignment
                // by writing it to the next multiple of the alignment. The offset
                // is therefore the correct byte offset.
                let dst = unsafe { out.byte_add(offset) };

                // If there is no clone function, we can optimize this by doing a memcpy.
                match raw.value_vtable.clone_fn {
                    Some(clone_fn) => {
                        // SAFETY: dst is correct per the explanation above. src
                        // is correct because we got it from RawMap::get.
                        unsafe {
                            (clone_fn)(dst.cast::<()>(), value_ptr.as_ptr())
                        }
                    }
                    None => {
                        // SAFETY: dst is correct per the explanation above.
                        // value_ptr is correct because we got it from
                        // RawMap::get. The size we have is in bytes, hence
                        // we have to cast the pointers to u8 for the correct
                        // size.
                        unsafe {
                            std::ptr::copy_nonoverlapping(
                                value_ptr.cast::<u8>().as_ptr(),
                                dst.cast::<u8>(),
                                size,
                            )
                        };
                    }
                }

                // SAFETY: 0 is the discriminant of `Some`. We asserted that
                // `out` must be a valid RotoOption<T>.
                unsafe { out.cast::<u8>().write(0) };
            }
        }

        if let Some(drop_fn) = raw.key_vtable.drop_fn {
            // SAFETY: We are responsible for dropping the key_ptr.
            unsafe { (drop_fn)(key_ptr.as_ptr()) };
        }
    }
}

pub mod boundary {
    use std::{
        hash::DefaultHasher, marker::PhantomData, mem::ManuallyDrop,
        ptr::NonNull,
    };

    use crate::{value::VTable, value::Value};

    use super::ErasedMap;

    /// A Roto map
    ///
    /// This is conceptually similar to a `Arc<Mutex<HashMap<K, V>>>`, that is, a shared
    /// growable map. Note that, in contrast with `HashMap`, this type can be modified
    /// with only a shared immutable reference, locking access to the list at each
    /// operation.
    ///
    /// This type is covariant over the type parameters `K` and `V`.
    #[repr(transparent)]
    pub struct Map<K: Value, V: Value> {
        inner: ErasedMap,

        // This field enforces covariance over the type parameters `K` and `V`, since
        // `PhantomData<(K, V)>` is covariant over `K` and `V`.
        _phantom: PhantomData<(K::Transformed, V::Transformed)>,
    }

    impl<K: Value, V: Value> Map<K, V> {
        pub(crate) fn hash_impl(&self, h: &mut DefaultHasher) {
            self.inner.hash_impl(h);
        }
    }

    impl<K: Value, V: Value> Clone for Map<K, V> {
        fn clone(&self) -> Self {
            Self {
                inner: self.inner.clone(),
                _phantom: self._phantom,
            }
        }
    }

    impl<K: Value, V: Value> PartialEq for Map<K, V>
    where
        K::Transformed: PartialEq,
        V::Transformed: PartialEq,
    {
        fn eq(&self, other: &Self) -> bool {
            self.inner.eq(&other.inner)
        }
    }

    impl<K: Value, V: Value> Map<K, V>
    where
        K::Transformed: PartialEq,
        V::Transformed: PartialEq,
    {
        /// Create a new empty [`Map`]
        pub fn new() -> Self {
            let key_vtable = VTable::of::<K>();
            let value_vtable = VTable::of::<V>();

            Self {
                inner: ErasedMap::new(key_vtable, value_vtable),
                _phantom: PhantomData,
            }
        }

        /// Insert a new value into the map.
        ///
        /// If the key is already present in the map, its value is overwritten.
        pub fn insert(&mut self, key: K, value: V) {
            let key = K::transform(key);
            let value = V::transform(value);

            let mut key = ManuallyDrop::new(key);
            let mut value = ManuallyDrop::new(value);

            let key_ptr = NonNull::from_mut(&mut key).cast::<()>();
            let value_ptr = NonNull::from_mut(&mut value).cast::<()>();

            // SAFETY: `key_ptr` and `value_ptr` are valid pointers to K and V
            // respectively. We give ownership over the values because they are
            // wrapped in `ManuallyDrop`.
            unsafe { self.inner.insert(key_ptr, value_ptr) }
        }

        /// Get the value associated with a key.
        pub fn get(&self, key: K) -> Option<V> {
            let mut key = K::transform(key);

            let key_ptr = NonNull::from_mut(&mut key).cast::<()>();

            let value_ptr = self.inner.get(key_ptr)?;

            // SAFETY: The list has values of T::Transformed, which means that
            // this cast is valid.
            let value_transformed =
                unsafe { value_ptr.cast::<V::Transformed>().as_ref() };

            Some(V::untransform(value_transformed.clone()))
        }

        /// Returns whether a key is present in the map.
        pub fn contains(&self, key: K) -> bool {
            let mut key = K::transform(key);

            let key_ptr = NonNull::from_mut(&mut key).cast::<()>();

            // SAFETY: `key_ptr` points to a valid K and we are dropping that
            // value.
            unsafe { self.inner.contains(key_ptr) }
        }

        /// Return the number of elements in this `Map`
        pub fn len(&self) -> usize {
            self.inner.len()
        }

        /// Return the capacity of this `Map`
        pub fn capacity(&self) -> usize {
            self.inner.capacity()
        }

        /// Return `true` if this `Map` has a length of `0` and `false` otherwise
        pub fn is_empty(&self) -> bool {
            self.inner.is_empty()
        }
    }

    impl<K: Value, V: Value> Default for Map<K, V>
    where
        K::Transformed: PartialEq,
        V::Transformed: PartialEq,
    {
        fn default() -> Self {
            Self::new()
        }
    }
}

// We use `*mut ()` and `NonNull<()>` to represent `*mut T` and
// `NonNull<T>`. To make that clear, we alias `u8` here so we can use `T`
// as a fake type parameter.
type T = ();
type K = ();
type V = ();

#[derive(Clone)]
pub(crate) struct ErasedMap(Arc<Mutex<RawMap>>);

impl ErasedMap {
    pub fn hash_impl(&self, h: &mut DefaultHasher) {
        // We need to hash stably without any order of the keys.
        // So the general idea is this:
        //
        //  - Create a new hasher `DefaultHasher::new()`.
        //  - Use that hasher to hash the key-value pairs.
        //  - Store those in a `Vec`
        //  - Sort that `Vec`.
        //  - Write all those hashes into `h`.
        //
        // This is cursed and slow, but the best we can do.

        let this = self.0.lock().unwrap();

        let mut hashes = Vec::new();
        for i in 0..this.len() {
            let item_ptr =
                unsafe { this.items.byte_add(i * this.item_layout.size()) };

            let mut hasher = DefaultHasher::new();
            let key_ptr = unsafe { item_ptr.byte_add(this.key_offset) };
            unsafe {
                (this.key_vtable.hash_fn)(&raw mut hasher, key_ptr.as_ptr())
            };

            let value_ptr = unsafe { item_ptr.byte_add(this.value_offset) };
            unsafe {
                (this.value_vtable.hash_fn)(
                    &raw mut hasher,
                    value_ptr.as_ptr(),
                )
            };

            hashes.push(hasher.finish());
        }

        hashes.sort();

        for hash in hashes {
            hash.hash(h);
        }
    }
}

impl PartialEq for ErasedMap {
    fn eq(&self, other: &Self) -> bool {
        // This is both an optimization and necessary because we cannot lock
        // the same mutex twice.
        if Arc::ptr_eq(&self.0, &other.0) {
            return true;
        }

        let this = self.0.lock().unwrap();
        let other = other.0.lock().unwrap();

        if this.len != other.len {
            return false;
        }

        for i in 0..this.len() {
            let item_ptr =
                unsafe { this.items.byte_add(i * this.item_layout.size()) };

            let key_ptr = unsafe { item_ptr.byte_add(this.key_offset) };

            // SAFETY: `i` is less than `this.len`
            let Some(other_value) = (unsafe { other.get(key_ptr) }) else {
                return false;
            };

            let value_ptr = unsafe { item_ptr.byte_add(this.value_offset) };

            // SAFETY: These values are valid because they are within the length of
            // the list. Note that this is of course not really safe, because the
            // types need to be the same, but we can't enforce that here.
            let is_eq = unsafe {
                (this.value_vtable.eq_fn)(
                    value_ptr.as_ptr(),
                    other_value.as_ptr(),
                )
            };

            if !is_eq {
                return false;
            }
        }

        true
    }
}

impl ErasedMap {
    pub fn new(key_vtable: VTable, value_vtable: VTable) -> Self {
        Self(Arc::new(Mutex::new(RawMap::new(key_vtable, value_vtable))))
    }

    /// Insert a value into the map
    ///
    /// # Safety
    ///
    ///  - `key_ptr` must be a pointer to the key type `K` that the list
    ///    contains. This function takes ownership of this value.
    ///  - `value_ptr` must be a pointer to the value type `V` that the list
    ///    contains. This function takes ownership of this value.
    ///
    pub unsafe fn insert(&self, key_ptr: NonNull<K>, value_ptr: NonNull<V>) {
        // SAFETY: We require that `elem_ptr` must be a pointer to the element
        // type `T` that the list contains.
        unsafe { self.0.lock().unwrap().insert(key_ptr, value_ptr) };
    }

    /// Get a value from the map based on a key.
    ///
    /// # Safety
    ///
    ///  - `key_ptr` must be a valid pointer to `K`.
    ///  - This function does not take ownership of the value under `key_ptr`.
    pub fn get(&self, key_ptr: NonNull<K>) -> Option<NonNull<V>> {
        // SAFETY: We forward the requirements to the caller.
        unsafe { self.0.lock().unwrap().get(key_ptr) }
    }

    /// Check whether a map contains a key.
    ///
    /// # Safety
    ///
    ///  - The `key_ptr` must point to a value of the key type of the map.
    ///  - There must be no mutables references to that value.
    ///  - This function takes ownership of the value under `key_ptr`.
    pub unsafe fn contains(&self, key_ptr: NonNull<T>) -> bool {
        // SAFETY: We require that the item_ptr points to the same type as in
        // the list.
        unsafe { self.0.lock().unwrap().contains(key_ptr) }
    }

    pub fn len(&self) -> usize {
        self.0.lock().unwrap().len()
    }

    pub fn capacity(&self) -> usize {
        self.0.lock().unwrap().capacity()
    }

    pub fn is_empty(&self) -> bool {
        self.0.lock().unwrap().is_empty()
    }
}

struct RawMap {
    /// Sparse map of indices into the dense map.
    ///
    /// This is effecively a `Vec<Slot>` where:
    /// ```ignore
    /// enum Slot {
    ///     Empty,
    ///     Tombstone,
    ///     Index(usize),
    /// }
    /// ```
    ///
    /// But instead of an `enum`, we just use a `usize` and use `usize::MAX` as
    /// empty and `usize::MAX - 1` as tombstone.
    ///
    /// The length of this `Vec` is the `capacity` of the map.
    indices: Vec<Slot>,

    /// The items in the map.
    ///
    /// This is effectively `Vec<Option<(u64, K, V)>>`, but we encode it more
    /// efficiently because we set the hash to `u64::MAX` to indicate a
    /// tombstone.
    ///
    /// The capacity of this array is the same as the length of `indices` and
    /// all values after `cursor` should be considered uninitialized.
    items: NonNull<()>,

    /// Cursor into the dense map; i.e. where we should write the next value.
    cursor: usize,

    /// Length of the map; i.e. the number of elements in it.
    len: usize,

    item_layout: roto::value::Layout,
    key_offset: usize,
    value_offset: usize,

    /// V-Table of the key type
    key_vtable: VTable,

    /// V-Table of the value type
    value_vtable: VTable,

    state: RandomState,
}

// SAFETY: The RawList is only not Send because of the pointer, but that simply
// represents a box and is safe to Send.
unsafe impl Send for RawMap {}

// SAFETY: RawList does not have interior mutability
unsafe impl Sync for RawMap {}

impl Drop for RawMap {
    fn drop(&mut self) {
        unsafe { self.dealloc() };
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
struct Slot(usize);

impl Slot {
    const EMPTY: Self = Self(usize::MAX);
    const TOMBSTONE: Self = Self(usize::MAX - 1);
}

impl RawMap {
    fn new(key_vtable: VTable, value_vtable: VTable) -> Self {
        Self::with_capacity(0, key_vtable, value_vtable)
    }

    fn with_capacity(
        capacity: usize,
        key_vtable: VTable,
        value_vtable: VTable,
    ) -> Self {
        let mut item_layout = LayoutBuilder::new();

        let _hash_offset = item_layout.add(&roto::value::Layout::of::<u64>());

        let key_offset = {
            let size = key_vtable.size();
            let align = key_vtable.align();
            item_layout.add(&roto::value::Layout::new(size, align))
        };

        let value_offset = {
            let size = value_vtable.size();
            let align = value_vtable.align();
            item_layout.add(&roto::value::Layout::new(size, align))
        };

        let item_layout = item_layout.finish();

        let indices = Vec::new();

        // Create a dangling non-null pointer with the right alignment
        // SAFETY: Align cannot be zero, so a pointer constructed with it won't be null.
        let items = unsafe {
            NonNull::new_unchecked(std::ptr::without_provenance_mut(
                item_layout.align(),
            ))
        };

        let mut this = Self {
            len: 0,
            cursor: 0,
            key_vtable,
            value_vtable,
            indices,
            items,
            item_layout,
            key_offset,
            value_offset,
            state: RandomState::new(),
        };

        this.reserve(capacity);

        this
    }

    fn reserve(&mut self, added: usize) {
        let new_required = self.cursor.checked_add(added).unwrap();
        let new_capacity = compute_capacity(new_required);
        if new_capacity > self.capacity() {
            self.rebuild(new_capacity);
        }
    }

    fn rebuild(&mut self, capacity: usize) {
        assert!(capacity >= self.len());

        let mut indices = Vec::new();
        indices.resize(capacity, Slot::EMPTY);

        let items = unsafe {
            alloc_array(
                Layout::from_size_align(
                    self.item_layout.size(),
                    self.item_layout.align(),
                )
                .unwrap(),
                capacity,
            )
        };

        let mut new_map = Self {
            indices,
            items,
            cursor: 0,
            len: 0,
            item_layout: self.item_layout.clone(),
            key_offset: self.key_offset,
            value_offset: self.value_offset,
            key_vtable: self.key_vtable.clone(),
            value_vtable: self.value_vtable.clone(),
            state: self.state.clone(),
        };

        let item_size = self.item_layout.size();
        for idx in 0..self.cursor {
            // TODO: if tombstone, ignore.

            let item_ptr =
                unsafe { self.items.byte_offset((idx * item_size) as isize) };

            let hash = unsafe { item_ptr.cast::<u64>().read() };

            let cursor = new_map.cursor;

            new_map.write_to_empty_slot(hash, cursor);

            let dst = unsafe {
                new_map.items.byte_offset((cursor * item_size) as isize)
            };

            unsafe {
                std::ptr::copy_nonoverlapping(
                    item_ptr.as_ptr().cast::<u8>(),
                    dst.as_ptr().cast::<u8>(),
                    item_size,
                )
            };

            new_map.cursor += 1;
            new_map.len += 1;
        }

        let old = std::mem::replace(self, new_map);
        std::mem::forget(old);
    }

    fn write_to_empty_slot(&mut self, hash: u64, idx: usize) {
        for candidate in Self::probe(hash, self.indices.len()) {
            let slot = self.indices.get_mut(candidate).unwrap();
            if *slot == Slot::EMPTY {
                *slot = Slot(idx);
                return;
            }
        }
    }

    /// # Safety
    ///
    ///  - `key_ptr` must be a valid pointer to `K`.
    ///  - This function takes ownership of `key_ptr` and `value_ptr`.
    unsafe fn insert(&mut self, key_ptr: NonNull<K>, value_ptr: NonNull<V>) {
        self.reserve(1);

        let hash = self.compute_hash(key_ptr);
        let slot_idx = self.find_slot(hash, key_ptr);
        let slot = self.indices.get_mut(slot_idx).unwrap();

        if *slot == Slot::EMPTY {
            *slot = Slot(self.cursor);
            let idx = self.cursor;
            self.cursor += 1;
            let dst_ptr =
                unsafe { self.items.byte_add(idx * self.item_layout.size()) };

            unsafe { dst_ptr.cast::<u64>().write(hash) };

            let dst_key_ptr = unsafe { dst_ptr.byte_add(self.key_offset) };
            unsafe {
                std::ptr::copy_nonoverlapping(
                    key_ptr.cast::<u8>().as_ptr(),
                    dst_key_ptr.cast::<u8>().as_ptr(),
                    self.key_vtable.size(),
                )
            };

            let dst_value_ptr =
                unsafe { dst_ptr.byte_add(self.value_offset) };
            unsafe {
                std::ptr::copy_nonoverlapping(
                    value_ptr.cast::<u8>().as_ptr(),
                    dst_value_ptr.cast::<u8>().as_ptr(),
                    self.value_vtable.size(),
                )
            };
            self.len += 1;
        } else {
            let other_ptr = unsafe {
                self.items.byte_add(slot.0 * self.item_layout.size())
            };
            let other_value =
                unsafe { other_ptr.byte_add(self.value_offset) };
            if let Some(drop_fn) = self.value_vtable.drop_fn {
                unsafe { (drop_fn)(other_value.as_ptr()) }
            }
            unsafe {
                std::ptr::copy_nonoverlapping(
                    value_ptr.cast::<u8>().as_ptr(),
                    other_value.cast::<u8>().as_ptr(),
                    self.value_vtable.size(),
                )
            };
            if let Some(drop_fn) = self.key_vtable.drop_fn {
                unsafe { (drop_fn)(key_ptr.as_ptr()) }
            }
        }
    }

    fn compute_hash(&self, key_ptr: NonNull<K>) -> u64 {
        let mut hasher = self.state.build_hasher();
        unsafe {
            (self.key_vtable.hash_fn)(&raw mut hasher, key_ptr.as_ptr())
        };
        hasher.finish()
    }

    fn find_slot(&self, hash: u64, key_ptr: NonNull<K>) -> usize {
        let len = self.indices.len();

        for candidate in Self::probe(hash, len) {
            let slot = self.indices.get(candidate).unwrap();
            if *slot == Slot::EMPTY {
                return candidate;
            }

            if *slot == Slot::TOMBSTONE {
                continue;
            }

            let idx = slot.0;
            let other_ptr =
                unsafe { self.items.byte_add(idx * self.item_layout.size()) };
            let other_hash = unsafe { other_ptr.cast::<u64>().read() };

            if hash != other_hash {
                continue;
            }

            let other_key = unsafe { other_ptr.byte_add(self.key_offset) };
            let are_equal = unsafe {
                (self.key_vtable.eq_fn)(key_ptr.as_ptr(), other_key.as_ptr())
            };

            if are_equal {
                return candidate;
            }
        }

        unreachable!()
    }

    fn probe(hash: u64, modulo: usize) -> impl Iterator<Item = usize> {
        const PERTURB_SHIFT: usize = 5;

        let mut perturb = hash as usize;
        let mut candidate = hash as usize % modulo;
        std::iter::once(candidate).chain(std::iter::from_fn(move || {
            perturb >>= PERTURB_SHIFT;
            candidate = ((candidate * 5) + perturb + 1) % modulo;
            Some(candidate)
        }))
    }

    /// Get a value from the map based on a key.
    ///
    /// # Safety
    ///
    ///  - `key_ptr` must be a valid pointer to `K`.
    ///  - This function does not take ownership of the value under `key_ptr`.
    unsafe fn get(&self, key_ptr: NonNull<K>) -> Option<NonNull<V>> {
        let hash = self.compute_hash(key_ptr);
        let slot_idx = self.find_slot(hash, key_ptr);
        let slot = self.indices.get(slot_idx).unwrap();
        if *slot == Slot::EMPTY {
            None
        } else {
            let item_ptr = unsafe {
                self.items.byte_add(slot.0 * self.item_layout.size())
            };
            let value_ptr = unsafe { item_ptr.byte_add(self.value_offset) };
            Some(value_ptr)
        }
    }

    /// Check whether the map contains a certain key.
    ///
    /// # Safety
    ///
    ///  - `item` must be valid pointer to `K`.
    ///  - The caller is responsible for dropping this value.
    unsafe fn contains(&self, key_ptr: NonNull<K>) -> bool {
        let hash = self.compute_hash(key_ptr);
        let slot_idx = self.find_slot(hash, key_ptr);
        let slot = self.indices.get(slot_idx).unwrap();
        *slot != Slot::EMPTY
    }

    /// Deallocate the dense map
    ///
    /// # Safety
    ///
    /// This should only be called once.
    unsafe fn dealloc(&mut self) {
        if let Some(ptr) = self.current_memory() {
            // SAFETY: We allocated the ptr with alloc_array or realloc_array.
            unsafe {
                dealloc_array(ptr, self.key_vtable.layout(), self.capacity())
            };
        }
    }

    fn current_memory(&self) -> Option<NonNull<T>> {
        if self.capacity() == 0 {
            None
        } else {
            Some(self.items)
        }
    }

    fn is_empty(&self) -> bool {
        self.len == 0
    }

    fn len(&self) -> usize {
        self.len
    }

    fn capacity(&self) -> usize {
        self.indices.len()
    }
}

fn compute_capacity(required: usize) -> usize {
    if required == 0 {
        return 0;
    }

    // We allocate more space than required
    let required = required + required / 3;

    // The unwrap is intentional here. There's not much we can do except
    // panic when this overflows.
    let next_power_of_two = required.checked_next_power_of_two().unwrap();
    Ord::max(next_power_of_two, required)
}

/// # Safety
///
/// See [`GlobalAllocator::Alloc`]
///
/// - `elem_layout` must have a non-zero size.
/// - `n` must be greater than zero.
unsafe fn alloc_array(elem_layout: Layout, n: usize) -> NonNull<T> {
    debug_assert!(elem_layout.size() > 0);
    debug_assert!(n > 0);

    let layout = array_layout(elem_layout, n);

    // SAFETY: We ensure that the layout has a non-zero size.
    let ptr = unsafe { std::alloc::alloc(layout) };
    let ptr = ptr.cast::<T>();

    let Some(ptr) = NonNull::new(ptr) else {
        handle_alloc_error(layout);
    };

    ptr
}

/// # Safety
///
/// See [`GlobalAllocator::alloc`]
///
/// - `ptr` must have been allocated by `alloc_array` with the same arguments.
unsafe fn dealloc_array(ptr: NonNull<T>, elem_layout: Layout, n: usize) {
    debug_assert!(elem_layout.size() > 0);
    debug_assert!(n > 0);

    let layout = array_layout(elem_layout, n);

    // SAFETY: We require that `ptr` has been allocated by `alloc_array` with
    // the same arguments.
    unsafe { std::alloc::dealloc(ptr.cast::<u8>().as_ptr(), layout) };
}

/// Compute the array layout for given element layout and array length
fn array_layout(elem_layout: Layout, n: usize) -> Layout {
    debug_assert!(elem_layout.size() > 0);
    debug_assert!(n > 0);

    let element_size = elem_layout.size();
    let align = elem_layout.align();

    let array_size = element_size * n;

    Layout::from_size_align(array_size, align).unwrap()
}

#[cfg(test)]
mod tests {
    use super::boundary::Map;

    #[test]
    fn empty_list() {
        let m = Map::<u64, u64>::new();
        assert_eq!(m.len(), 0);
    }

    #[test]
    fn insert_some_stuff() {
        let mut m = Map::<u64, u64>::new();
        m.insert(10, 20);
        m.insert(11, 21);
        m.insert(12, 22);

        assert_eq!(m.get(10), Some(20));
        assert_eq!(m.get(11), Some(21));
        assert_eq!(m.get(12), Some(22));
        assert!(m.contains(10));
        assert!(m.contains(11));
        assert!(m.contains(12));
        assert!(!m.contains(13));
    }
}
