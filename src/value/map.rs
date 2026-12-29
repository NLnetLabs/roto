//! Implementation of Roto's `Map` type.
//!
//! Maps are complicated in Roto because they are generic. That means that the Rust code that implements
//! needs to operate on any element type.
//!
//! We have the following goals with this implementation:
//!
//! - The map data structure should primarily be implemented in Rust instead of
//!   having special codegen for it, to make it easier to review and audit.
//! - The map should be as simple as possible to pass from and to Rust.
//! - We attempt to mirror the implementation of Python's dictionary.
//! - Like any Roto type, it should be cheap to clone.
//!
//! This map has the following properties:
//!
//!  - It does not allocate when the capacity is 0.
//!  - It preserves insertion order, while still being a hashmap.
//!  - However, equality does not consider order.
//!  - Any `Value` can be used as a key.
//!  - This map itself can be hashed, though not particularly efficiently.
//!
//! We take a lot of inspiration from [Python's dictionary implementation][py],
//! which also preserves insertion order. We also use their probing procedure.
//!
//! The basis for this implementation is that we use two maps: a map of indices
//! and a map of items. The first just stores indices into the second map. The
//! second is a sequential list of the triples `(Hash, K, V)`. If we never
//! reorder the item map, we preserve insertion order.
//!
//! ## Terminology
//!
//! We use the following terminology throughout this module:
//!
//!  - **Key**: The value used to index into the map.
//!  - **Value**: The value stored in the map.
//!  - **Item**: A key-value pair stored in the map.
//!  - **Array**: The map consists of 2 arrays, one of indices and one of items.
//!  - **Compaction**: Removing holes in the array of items.
//!
//! ## Remaining tasks
//!
//! There are a couple of things here that remain to be done:
//!
//!  - We should implement iteration over items.
//!  - Insertion now always reserves space, even when the new item might overwrite an
//!    existing item.
//!  - Implement a set on top of this map implementation or possibly specialized, but
//!    reusing parts of this.
//!
//! [py]: https://github.com/python/cpython/blob/main/Objects/dictobject.c
#![warn(clippy::missing_safety_doc)]
#![warn(clippy::undocumented_unsafe_blocks)]

use std::{
    alloc::{Layout, handle_alloc_error},
    hash::{BuildHasher, DefaultHasher, Hash, Hasher, RandomState},
    ops::BitXor,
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

    /// Remove an element from the map.
    ///
    /// # Safety
    ///
    ///  - `out` must be valid for writes of `RotoOption<V>`
    ///  - `key_ptr` must be a valid key.
    ///  - This function takes ownership of `key_ptr`.
    ///
    pub unsafe fn map_remove(
        out: *mut RotoOption<V>,
        this: ErasedMap,
        key_ptr: NonNull<K>,
    ) {
        let mut raw = this.0.lock().unwrap();

        // SAFETY: 1 is the discriminant of `None`. We asserted that
        // `out` must be a valid RotoOption<T>.
        unsafe { out.cast::<u8>().write(1) };

        let alignment = raw.value_vtable.align();
        let offset = 1usize.next_multiple_of(alignment);

        // SAFETY: The value comes after the discriminant, aligned to its
        // alignment.
        let value_ptr =
            unsafe { NonNull::new_unchecked(out).byte_add(offset).cast() };

        // SAFETY: key_ptr is valid and we don't give ownership. value_ptr is
        // valid for writes of the value type. We only read it if `remove`
        // returns true.
        let removed = unsafe { raw.remove(value_ptr, key_ptr) };

        if removed {
            // SAFETY: 0 is the discriminant of `Some`. We asserted that
            // `out` must be a valid RotoOption<T>.
            unsafe { out.cast::<u8>().write(0) };
        } else {
            // nothing to do!
        }

        if let Some(drop_fn) = raw.key_vtable.drop_fn {
            // SAFETY: We are responsible for dropping the key_ptr.
            unsafe { (drop_fn)(key_ptr.as_ptr()) };
        }
    }
}

pub mod boundary {
    use std::{
        hash::DefaultHasher,
        marker::PhantomData,
        mem::{ManuallyDrop, MaybeUninit},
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

    impl<K: Value, V: Value> Map<K, V> {
        pub(crate) fn debug_impl(&self, b: &mut String) {
            self.inner.debug_impl(b);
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

        /// Remove an items from the map.
        pub fn remove(&mut self, key: K) -> Option<V> {
            let key_ptr = NonNull::from_ref(&key);
            let mut value = MaybeUninit::<V>::uninit();
            let value_ptr = NonNull::from_mut(&mut value);

            // SAFETY: key_ptr is valid and we don't give ownership. value_ptr
            // is valid for writes of `V`.
            let removed = unsafe {
                self.inner
                    .remove(value_ptr.cast::<()>(), key_ptr.cast::<()>())
            };
            if removed {
                // SAFETY: If `remove` returns true then value_ptr is initialized.
                let value = unsafe { value.assume_init() };
                Some(value)
            } else {
                None
            }
        }

        /// Remove all items from the map.
        pub fn clear(&mut self) {
            self.inner.clear();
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
        //  - XOR all those hashes together
        //  - And then write that hash into `h`.

        let this = self.0.lock().unwrap();

        let mut combined_hash: u64 = 0;
        for i in 0..this.cursor {
            // SAFETY: This item is within the items array because the index
            // is lower than the cursor.
            let item_ptr = unsafe { this.get_item(i) };

            // SAFETY: The hash pointer is valid by construction.
            let hash = unsafe { item_ptr.hash.read() };

            if hash == u64::MAX {
                continue;
            }

            let mut hasher = DefaultHasher::new();

            // SAFETY: We've got a valid pointer to the key, so we can hash
            // it with the hash value of the key. The hash function does
            // not take ownership of the value.
            unsafe {
                (this.key_vtable.hash_fn)(
                    &raw mut hasher,
                    item_ptr.key.as_ptr(),
                )
            };

            // SAFETY: We've got a valid pointer to the value, so we can hash it
            // with the hash value of the value. The hash function does not take
            // ownership of the value.
            unsafe {
                (this.value_vtable.hash_fn)(
                    &raw mut hasher,
                    item_ptr.value.as_ptr(),
                )
            };

            combined_hash = combined_hash.bitxor(hasher.finish());
        }

        combined_hash.hash(h);
    }

    pub fn debug_impl(&self, b: &mut String) {
        let this = self.0.lock().unwrap();

        b.push('{');
        let mut first = true;
        for i in 0..this.cursor {
            // SAFETY: This item is within the items array because the index
            // is lower than the cursor.
            let item_ptr = unsafe { this.get_item(i) };

            // SAFETY: The hash pointer is valid by construction.
            let hash = unsafe { item_ptr.hash.read() };
            if hash == u64::MAX {
                continue;
            }

            if !first {
                b.push_str(", ");
            }
            first = false;

            // SAFETY: The item is below the cursor and is not a tombstone, so the
            // key is initialized. The debug function only reads the key through the
            // pointer and does not take ownership of it.
            unsafe {
                (this.key_vtable.debug_fn)(
                    b as *mut String,
                    item_ptr.key.as_ptr(),
                )
            };
            b.push_str(": ");
            // SAFETY: The value is initialized for the same reason as the key. The
            // debug function only reads the value and does not take ownership of it.
            unsafe {
                (this.value_vtable.debug_fn)(
                    b as *mut String,
                    item_ptr.value.as_ptr(),
                )
            };
        }
        b.push('}');
    }
}

impl PartialEq for ErasedMap {
    fn eq(&self, other: &Self) -> bool {
        // This is both an optimization and necessary because we cannot lock
        // the same mutex twice.
        //
        // Note that this does mean that if a type `T` is not equal to itself,
        // then `Map[T, V]` can be equal to itself, but that seems acceptable.
        if Arc::ptr_eq(&self.0, &other.0) {
            return true;
        }

        let this = self.0.lock().unwrap();
        let other = other.0.lock().unwrap();

        // If the maps have different lengths, then they are definitely
        // different.
        if this.len != other.len {
            return false;
        }

        // If the lengths are equal, then we need to iterate over one of the
        // maps and compare the values with values in the other map.
        for i in 0..this.cursor {
            // SAFETY: This item is within the items array because the index
            // is lower than the cursor.
            let item_ptr = unsafe { this.get_item(i) };

            // SAFETY: The hash pointer is valid by construction.
            let hash = unsafe { item_ptr.hash.read() };

            if hash == u64::MAX {
                continue;
            }

            // SAFETY: The `key_ptr` is valid and we don't give ownership.
            let Some(other_value) = (unsafe { other.get(item_ptr.key) })
            else {
                return false;
            };

            // SAFETY: These values are valid. Note that this is of course not
            // really safe, because the types need to be the same, but we can't
            // enforce that here.
            let is_eq = unsafe {
                (this.value_vtable.eq_fn)(
                    item_ptr.value.as_ptr(),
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

    /// Remove an item from the map.
    ///
    /// # Safety
    ///
    ///  - `key_ptr` must be a valid pointer to a key.
    ///  - This function does not take ownership of `key_ptr`.
    ///  - `ret` must be valid for writes of the value type.
    ///  - If this function returns true then `ret` contains a valid value of
    ///    the value type.
    ///  - Otherwise, it is uninitialized.
    ///
    pub unsafe fn remove(
        &self,
        ret: NonNull<V>,
        key_ptr: NonNull<K>,
    ) -> bool {
        // SAFETY: We pass on the requirements of this function.
        unsafe { self.0.lock().unwrap().remove(ret, key_ptr) }
    }

    /// Remove all elements from the map.
    pub fn clear(&self) {
        self.0.lock().unwrap().clear()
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
    /// This is effectively a `Vec<Slot>` where:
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

    /// The array items in the map.
    ///
    /// This is effectively `Vec<Option<(u64, K, V)>>`, but we encode it more
    /// efficiently because we set the hash to `u64::MAX` to indicate a
    /// tombstone.
    ///
    /// The capacity of this array is the same as the length of `indices` and
    /// all values after `cursor` should be considered uninitialized.
    ///
    /// If you want to iterate over all values you should iterate up to
    /// `cursor`, not `len`, because this array might contain holes of removed
    /// values.
    items: NonNull<()>,

    /// Cursor into the dense map; i.e. where we should write the next value.
    ///
    /// The cursor is always greater than or equal to `len`.
    cursor: usize,

    /// Length of the map; i.e. the number of elements in it.
    len: usize,

    /// Layout of an item
    ///
    /// This is the layout consisting of:
    ///
    ///  - a u64 hash,
    ///  - a key, and
    ///  - a value.
    ///
    /// Where each is properly aligned.
    ///
    /// Even if the key and value type are zero-sized, the item layout will
    /// still have a non-zero size because of the hash. So we do not have to
    /// check whether it is zero-sized anywhere.
    ///
    /// If the hash is `u64::MAX`, then this is a tombstone. All hashes
    /// therefore have the most significant bit set to 0.
    item_layout: roto::value::Layout,

    /// Offset of a key within an item.
    key_offset: usize,

    /// Offset of a value within an item.
    value_offset: usize,

    /// V-Table of the key type
    key_vtable: VTable,

    /// V-Table of the value type
    value_vtable: VTable,

    /// The internal random state of this map.
    ///
    /// This state ensures that each hashmap generates different hashes, which
    /// is important to make them less predictable.
    state: RandomState,
}

// SAFETY: The RawList is only not Send because of the pointer, but that simply
// represents a box and is safe to Send.
unsafe impl Send for RawMap {}

// SAFETY: RawList does not have interior mutability
unsafe impl Sync for RawMap {}

impl Drop for RawMap {
    fn drop(&mut self) {
        let capacity = self.capacity();

        self.drop_items();

        // SAFETY: We're in drop so this is only called once and the capacity is correct.
        unsafe { self.dealloc_item_array(self.items, capacity) };
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
struct Slot(usize);

impl Slot {
    const EMPTY: Self = Self(usize::MAX);
    const TOMBSTONE: Self = Self(usize::MAX - 1);
}

struct Item {
    hash: NonNull<u64>,
    key: NonNull<K>,
    value: NonNull<V>,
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

    /// Rebuild the hashmap with arrays of a given capacity.
    ///
    /// The given capacity should be greater than or equal to the number of
    /// items in the map.
    ///
    /// This function has two effects:
    ///  - Every item will be moved to a new allocation.
    ///  - The item array will be contiguous after this operation.
    ///
    /// Therefore, it is both a "compaction" and a "grow" operation,
    /// depending on the given capacity.
    ///
    /// We could make a separate compactin routine that doesn't reallocate
    /// anything later. Just moving the values to remove the gaps and then
    /// fixing up the values in the index array. That might be slightly faster
    /// but this is fine for now.
    fn rebuild(&mut self, capacity: usize) {
        assert!(capacity >= self.len());

        let mut indices = Vec::new();
        indices.resize(capacity, Slot::EMPTY);

        let items = if capacity > 0 {
            // SAFETY: The item_layout is always non-zero sized and we checked
            // that the capacity is greater than 0.
            unsafe {
                alloc_array(
                    Layout::from_size_align(
                        self.item_layout.size(),
                        self.item_layout.align(),
                    )
                    .unwrap(),
                    capacity,
                )
            }
        } else {
            // SAFETY: The alignment of item_layout is at least 8 bytes because
            // of the hash so this pointer is not null.
            unsafe {
                std::ptr::NonNull::new_unchecked(
                    std::ptr::without_provenance_mut(
                        self.item_layout.align(),
                    ),
                )
            }
        };

        let old_cursor = self.cursor;
        let old_indices = std::mem::replace(&mut self.indices, indices);
        let old_capacity = old_indices.len();
        let old_items = std::mem::replace(&mut self.items, items);
        self.cursor = 0;
        self.len = 0;

        let item_size = self.item_layout.size();

        for idx in 0..old_cursor {
            // SAFETY: This item is within the items array because the index
            // is lower than the old cursor.
            let item_ptr = unsafe { old_items.byte_add(idx * item_size) };

            // SAFETY: We have a valid item and the hash is always at offset 0
            // in the item.
            let hash = unsafe { item_ptr.cast::<u64>().read() };

            if hash == u64::MAX {
                continue;
            }

            let cursor = self.cursor;

            self.write_to_empty_slot(hash, cursor);

            // SAFETY: We have written fewer than old_len items, which is
            // guaranteed to be less than or equal to the new capacity, so we
            // can safely write this value into this location of the array.
            let dst = unsafe { self.items.byte_add(cursor * item_size) };

            // SAFETY: See also the previous safety comment. We are copying into
            // a new allocation so we know that it is non-overlapping. Item size
            // is the correct size for an item if we are copying `u8`s.
            unsafe {
                std::ptr::copy_nonoverlapping(
                    item_ptr.as_ptr().cast::<u8>(),
                    dst.as_ptr().cast::<u8>(),
                    item_size,
                )
            };

            self.cursor += 1;
            self.len += 1;
        }

        // SAFETY: old_capacity is the correct capacity for old_items and we won't access
        // old_items later.
        unsafe { self.dealloc_item_array(old_items, old_capacity) };
    }

    fn compact(&mut self) {
        if self.capacity() == 0 {
            return;
        }

        if !self.should_compact() {
            return;
        }

        self.indices.fill(Slot::EMPTY);

        let cursor = self.cursor;
        self.cursor = 0;

        let item_size = self.item_layout.size();
        for read_cursor in 0..cursor {
            // SAFETY: read_cursor is less than cursor and therefore within the
            // capacity.
            let item = unsafe { self.get_item(read_cursor) };

            // SAFETY: We have a valid hash to read at read_cursor.
            let hash = unsafe { item.hash.read() };

            // Skip tombstones!
            if hash == u64::MAX {
                continue;
            }

            // Write the slot into the index map. We can use this function because
            // we know that all values in the map are unique.
            self.write_to_empty_slot(hash, self.cursor);

            if self.cursor != read_cursor {
                // SAFETY: self.cursor must be less than read_cursor so therefore
                // within the allocation.
                let dst = unsafe { self.get_item(self.cursor) };

                // SAFETY: The pointers are correct by construction and
                // nonoverlapping because we checked for that.
                unsafe {
                    std::ptr::copy_nonoverlapping(
                        item.hash.as_ptr().cast::<u8>(),
                        dst.hash.as_ptr().cast::<u8>(),
                        item_size,
                    )
                };
            }

            self.cursor += 1;
        }
    }

    /// Heuristic for when the map should be compacted.
    ///
    /// This is checked on insertion.
    ///
    /// This heuristic has not been benchmarked thoroughly on real world data
    /// yet and should be tweaked at some point.
    fn should_compact(&self) -> bool {
        self.cursor >= 16 && self.cursor > 3 * self.len / 2
    }

    /// Write an index to an empty slot based on the hash.
    ///
    /// This doesn't do any equality checks and only probes until it finds
    /// something that's empty, so you should only use this when you know that
    /// the new value is unique.
    fn write_to_empty_slot(&mut self, hash: u64, idx: usize) {
        let mut probe_seq = self.probe(hash);
        loop {
            let candidate = probe_seq.next_candidate();
            let slot = self.indices.get_mut(candidate).unwrap();
            if *slot == Slot::EMPTY {
                *slot = Slot(idx);
                return;
            }
        }
    }

    /// Insert a new value into this map.
    ///
    /// Overwrites the value (but not the key) if the key is already present (up
    /// to having the same hash and comparing equal). Otherwise, it adds it to
    /// the map.
    ///
    /// If the value is overwritten, it is not moved to the end of the map, but
    /// keeps the same location.
    ///
    /// # Safety
    ///
    ///  - `key_ptr` must be a valid pointer to `K`.
    ///  - This function takes ownership of `key_ptr` and `value_ptr`.
    unsafe fn insert(&mut self, key_ptr: NonNull<K>, value_ptr: NonNull<V>) {
        self.compact();
        self.reserve(1);

        // SAFETY: key_ptr is a valid pointer to K and we do not give ownership.
        let hash = unsafe { self.compute_hash(key_ptr) };

        // SAFETY: key_ptr is a valid pointer to K and we do not give ownership.
        let slot_idx = unsafe { self.find_slot(hash, key_ptr) };
        let slot = self.indices.get_mut(slot_idx).unwrap();

        if *slot == Slot::EMPTY {
            *slot = Slot(self.cursor);
            let idx = self.cursor;
            self.cursor += 1;

            // SAFETY: idx is less than cursor so we're within range because we
            // have reserved space for this item. Therefore, this is a valid
            // pointer to write to.
            let dst_ptr = unsafe { self.get_item(idx) };

            // SAFETY: The hash is a u64 at offset 0.
            unsafe { dst_ptr.hash.write(hash) };

            // SAFETY: dst_ptr.key is aligned for the key and valid for writes.
            // key_ptr is a valid pointer to a key that we have ownership over.
            unsafe {
                std::ptr::copy_nonoverlapping(
                    key_ptr.cast::<u8>().as_ptr(),
                    dst_ptr.key.cast::<u8>().as_ptr(),
                    self.key_vtable.size(),
                )
            };

            // SAFETY: dst_ptr.value is aligned for the value and valid for
            // writes. value_ptr is a valid pointer to a valuet hat we have
            // ownership over.
            unsafe {
                std::ptr::copy_nonoverlapping(
                    value_ptr.cast::<u8>().as_ptr(),
                    dst_ptr.value.cast::<u8>().as_ptr(),
                    self.value_vtable.size(),
                )
            };
            self.len += 1;
        } else {
            // SAFETY: The item was returned by find_slot, which returns
            // an empty or valid slot and we checked that it's not empty,
            // so it must be valid for reads and writes.
            let other_ptr = unsafe {
                self.items.byte_add(slot.0 * self.item_layout.size())
            };

            // SAFETY: The value is at value_offset.
            let other_value =
                unsafe { other_ptr.byte_add(self.value_offset) };

            if let Some(drop_fn) = self.value_vtable.drop_fn {
                // SAFETY: The value has a valid drop function. We will
                // overwrite this value so we won't use it anymore.
                unsafe { (drop_fn)(other_value.as_ptr()) }
            }

            // SAFETY: value_ptr is valid for reads and other_value is
            // valid for writes. The size of the value is correct if
            // we copy bytes.
            unsafe {
                std::ptr::copy_nonoverlapping(
                    value_ptr.cast::<u8>().as_ptr(),
                    other_value.cast::<u8>().as_ptr(),
                    self.value_vtable.size(),
                )
            };
            if let Some(drop_fn) = self.key_vtable.drop_fn {
                // SAFETY: We didn't move the key, so we have to drop it,
                // because we did take ownership.
                unsafe { (drop_fn)(key_ptr.as_ptr()) }
            }
        }
    }

    /// Remove an item from the map.
    ///
    /// # Safety
    ///
    ///  - `key_ptr` must be a valid pointer to a key.
    ///  - This function does not take ownership of `key_ptr`.
    ///  - `ret` must be valid for writes of the value type.
    ///  - If this function returns true then `ret` contains a valid value of
    ///    the value type.
    ///  - Otherwise, it is uninitialized.
    ///
    unsafe fn remove(
        &mut self,
        ret: NonNull<V>,
        key_ptr: NonNull<K>,
    ) -> bool {
        // SAFETY: key_ptr is a valid pointer to K and we do not give ownership.
        let hash = unsafe { self.compute_hash(key_ptr) };

        // SAFETY: key_ptr is a valid pointer to K and we do not give ownership.
        let slot_idx = unsafe { self.find_slot(hash, key_ptr) };
        let slot = *self.indices.get_mut(slot_idx).unwrap();

        if slot == Slot::EMPTY {
            return false;
        }

        self.len -= 1;

        // SAFETY: slot is guaranteed to be smaller than the capacity.
        let item = unsafe { self.get_item(slot.0) };

        // Write a tombstone hash value.
        // SAFETY: We're writing to a valid hash.
        unsafe { item.hash.write(u64::MAX) };

        // SAFETY: item.value is valid by construction and we require that ret
        // is valid too. We move the value out and don't drop it.
        unsafe {
            std::ptr::copy_nonoverlapping(
                item.value.cast::<u8>().as_ptr(),
                ret.cast::<u8>().as_ptr(),
                self.value_vtable.size(),
            )
        };

        if let Some(drop_fn) = self.key_vtable.drop_fn {
            // SAFETY: We didn't move the key, so we have to drop it,
            // because we did take ownership.
            unsafe { (drop_fn)(item.key.as_ptr()) }
        }

        true
    }

    fn clear(&mut self) {
        // drop_items clears the indices vec, but we can cheaply resize it back
        // to the same length afterwards because `Vec::clear` doesn't affect the
        // capacity of the `Vec`.
        let capacity = self.capacity();
        self.drop_items();
        self.indices.resize(capacity, Slot::EMPTY);
    }

    /// Get an item from the item array.
    ///
    /// # Safety
    ///
    ///  - `idx` must be smaller than the capacity.
    unsafe fn get_item(&self, idx: usize) -> Item {
        // SAFETY: We require that `idx` is smaller than the capacity so this
        // access will be within the allocation.
        let item_ptr =
            unsafe { self.items.byte_add(idx * self.item_layout.size()) };

        // The hash is a u64 at offset 0.
        let hash = item_ptr.cast::<u64>();

        // SAFETY: The key is at key_offset.
        let key = unsafe { item_ptr.byte_add(self.key_offset) };

        // SAFETY: The value is at value_offset.
        let value = unsafe { item_ptr.byte_add(self.value_offset) };

        Item { hash, key, value }
    }

    /// Compute the hash for a key.
    ///
    /// # Safety
    ///
    ///  - `key_ptr` must be valid pointer to a key that we do not take ownership of.
    unsafe fn compute_hash(&self, key_ptr: NonNull<K>) -> u64 {
        let mut hasher = self.state.build_hasher();

        // SAFETY: key_ptr is valid for hashing per the safety documentation.
        unsafe {
            (self.key_vtable.hash_fn)(&raw mut hasher, key_ptr.as_ptr())
        };

        let hash = hasher.finish();

        // Clear the most significant bit, so that we can use u64::MAX as tombstone.
        hash & (u64::MAX >> 1)
    }

    /// Find a suitable slot in the indices map to write the has of a key.
    ///
    /// # Safety
    ///
    ///  - `key_ptr` must be a valid pointer to `K`.
    ///  - We do not take ownership of key_ptr.
    unsafe fn find_slot(&self, hash: u64, key_ptr: NonNull<K>) -> usize {
        let mut probe_seq = self.probe(hash);
        loop {
            let candidate = probe_seq.next_candidate();
            let slot = self.indices.get(candidate).unwrap();
            if *slot == Slot::EMPTY {
                return candidate;
            }

            if *slot == Slot::TOMBSTONE {
                continue;
            }

            let idx = slot.0;

            // SAFETY: The idx is below cursor and not a tombstone and therefore
            // wvalid to read.
            let other_ptr = unsafe { self.get_item(idx) };

            // SAFETY: The hash is located at offset 0 of the item.
            let other_hash = unsafe { other_ptr.hash.read() };

            if hash != other_hash {
                continue;
            }
            // SAFETY: key_ptr is valid per the safety documentation and other_key
            // is valid because we got it from a valid item.
            let are_equal = unsafe {
                (self.key_vtable.eq_fn)(
                    key_ptr.as_ptr(),
                    other_ptr.key.as_ptr(),
                )
            };

            if are_equal {
                return candidate;
            }
        }
    }

    fn probe(&self, hash: u64) -> ProbeSequence {
        ProbeSequence::new(hash, self.indices.len())
    }

    /// Get a value from the map based on a key.
    ///
    /// # Safety
    ///
    ///  - `key_ptr` must be a valid pointer to `K`.
    ///  - This function does not take ownership of the value under `key_ptr`.
    ///  - This function does not give ownership of the returned value.
    unsafe fn get(&self, key_ptr: NonNull<K>) -> Option<NonNull<V>> {
        // SAFETY: key_ptr is a valid pointer to K and we do not give ownership.
        let hash = unsafe { self.compute_hash(key_ptr) };

        // SAFETY: key_ptr is a valid pointer to K and we do not give ownership.
        let slot_idx = unsafe { self.find_slot(hash, key_ptr) };
        let slot = self.indices.get(slot_idx).unwrap();
        if *slot == Slot::EMPTY {
            None
        } else {
            // SAFETY: The slot is valid for reads because it is guaranteed not
            // to be empty or a tombstone.
            let item_ptr = unsafe {
                self.items.byte_add(slot.0 * self.item_layout.size())
            };

            // SAFETY: We have a valid item and therefore a valid value.
            let value_ptr = unsafe { item_ptr.byte_add(self.value_offset) };
            Some(value_ptr)
        }
    }

    /// Check whether the map contains a certain key.
    ///
    /// # Safety
    ///
    ///  - `key_ptr` must be valid pointer to `K`.
    ///  - The caller is responsible for dropping this value.
    unsafe fn contains(&self, key_ptr: NonNull<K>) -> bool {
        // SAFETY: key_ptr is a valid pointer to K and we do not give ownership.
        let hash = unsafe { self.compute_hash(key_ptr) };

        // SAFETY: key_ptr is a valid pointer to K and we do not give ownership.
        let slot_idx = unsafe { self.find_slot(hash, key_ptr) };
        let slot = self.indices.get(slot_idx).unwrap();
        *slot != Slot::EMPTY
    }

    fn drop_items(&mut self) {
        let cursor = self.cursor;

        // Reset everything so that this map is still valid if any of the drop
        // implementations panic. This will still leak memory but is safe.
        self.cursor = 0;
        self.len = 0;
        self.indices.clear();

        // Drop the items in reverse order, which is roughly expected, though
        // it shouldn't really matter here.
        for idx in (0..cursor).rev() {
            // SAFETY: idx < cursor by construction.
            let item = unsafe { self.get_item(idx) };

            // SAFETY: The pointer is valid for reading by construction.
            let hash = unsafe { item.hash.read() };

            if hash == u64::MAX {
                continue;
            }

            if let Some(drop_fn) = self.key_vtable.drop_fn {
                // SAFETY: key_ptr is a valid pointer to a key that hasn't been
                // dropped yet. We won't use this key again.
                unsafe { (drop_fn)(item.key.as_ptr()) };
            }

            if let Some(drop_fn) = self.value_vtable.drop_fn {
                // SAFETY: value_ptr is a valid pointer to a value that hasn't been
                // dropped yet. We won't use this value again.
                unsafe { (drop_fn)(item.value.as_ptr()) };
            }
        }
    }

    /// Deallocate the items array.
    ///
    /// # Safety
    ///
    ///  - The capacity given here must match the capacity with which the items array
    ///    was allocated.
    ///  - This should only be called once.
    unsafe fn dealloc_item_array(
        &mut self,
        ptr: NonNull<()>,
        capacity: usize,
    ) {
        if capacity > 0 {
            // SAFETY: We allocated the ptr with alloc_array or realloc_array.
            unsafe {
                dealloc_array(
                    ptr,
                    Layout::from_size_align(
                        self.item_layout.size(),
                        self.item_layout.align(),
                    )
                    .unwrap(),
                    capacity,
                )
            };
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

struct ProbeSequence {
    perturb: usize,
    candidate: usize,
    modulo: usize,
    first: bool,
}

impl ProbeSequence {
    const PERTURB_SHIFT: usize = 5;

    fn new(hash: u64, modulo: usize) -> Self {
        let perturb = hash as usize;
        let candidate = hash as usize % modulo;
        Self {
            perturb,
            candidate,
            modulo,
            first: true,
        }
    }

    fn next_candidate(&mut self) -> usize {
        if self.first {
            self.first = false;
            return self.candidate;
        }
        self.perturb >>= Self::PERTURB_SHIFT;
        self.candidate =
            ((self.candidate * 5) + self.perturb + 1) % self.modulo;
        self.candidate
    }
}

fn compute_capacity(required: usize) -> usize {
    // For 0, we don't need an allocation.
    if required == 0 {
        return 0;
    }

    // For probing to halt, there need to be empty slots, so
    // under 4 and under 8 items should have at least 1 empty
    // slot.
    if required < 4 {
        return 4;
    }

    if required < 8 {
        return 8;
    }

    // We allocate more space than required by a small margin.
    // This ratio is adapted from hashbrown.
    let required = required.checked_mul(8).unwrap() / 7;

    required.next_power_of_two()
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
    use crate::value::RotoString;

    use super::boundary::Map;

    #[test]
    fn empty_map() {
        let m = Map::<u64, u64>::new();
        assert_eq!(m.len(), 0);
    }

    #[test]
    fn get_one() {
        let mut m = Map::<u64, u64>::new();
        m.insert(10, 20);
        assert_eq!(m.get(10), Some(20));
        assert_eq!(m.get(11), None);
    }

    #[test]
    fn insert_and_remove() {
        let mut m = Map::<u64, u64>::new();
        m.insert(10, 20);
        assert_eq!(m.get(10), Some(20));
        assert_eq!(m.remove(10), Some(20));
        assert_eq!(m.remove(10), None);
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

    #[test]
    fn insert_many() {
        let mut m = Map::<u64, u64>::new();
        for x in 0..10_000 {
            m.insert(x, x * 2);
        }

        assert_eq!(m.get(9009), Some(9009 * 2));
    }

    #[test]
    fn insert_strings() {
        let mut m = Map::<RotoString, RotoString>::new();
        m.insert("A".into(), "D".into());
        m.insert("B".into(), "E".into());
        m.insert("C".into(), "F".into());

        assert_eq!(m.get("A".into()), Some("D".into()));
        assert_eq!(m.get("B".into()), Some("E".into()));
        assert_eq!(m.get("C".into()), Some("F".into()));
        assert!(m.contains("A".into()));
        assert!(m.contains("B".into()));
        assert!(m.contains("C".into()));
        assert!(!m.contains("D".into()));
    }

    #[test]
    fn insert_strings_and_clear() {
        let mut m = Map::<RotoString, RotoString>::new();
        for i in 0..10 {
            m.clear();
            m.insert("A".into(), "D".into());
            m.insert("B".into(), "E".into());
            m.insert("C".into(), "F".into());
            if i < 9 {
                m.insert("D".into(), "G".into());
            }
        }
        assert!(m.contains("A".into()));
        assert!(m.contains("B".into()));
        assert!(m.contains("C".into()));
        assert!(!m.contains("D".into()));
    }
}
