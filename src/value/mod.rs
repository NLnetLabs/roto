//! Types that can be passed to Roto.
//!
//! Any type that can be passed to Roto must implement the [`Value`] trait.
//! This trait is implemented by the built-in types ([`bool`], [`u8`], etc.),
//! [`RotoString`], [`Option`], [`Result`], [`Verdict`] and [`List`].
//!
//! Additionally, any custom registered type can be wrapped in [`Val`] to be
//! passed to a Roto script.

use std::{
    any::{TypeId, type_name},
    collections::HashMap,
    fmt::{Debug, Display, Write},
    hash::{DefaultHasher, Hash, Hasher},
    net::IpAddr,
    sync::{LazyLock, Mutex},
};

use inetnum::{addr::Prefix, asn::Asn};
use sealed::sealed;

use crate::{runtime::layout::Layout, value::map::ErasedMap};

#[cfg(test)]
use crate::lir::{IrValue, Memory};

pub(crate) use dyn_val::DynVal;
pub(crate) use list::ErasedList;
pub use list::boundary::List;
pub use map::boundary::Map;
pub(crate) use option::RotoOption;
pub(crate) use result::RotoResult;
pub use string::RotoString;
pub(crate) use string::{StringBytes, StringChars, StringLines};
pub(crate) use string_buf::StringBuf;
pub use val::Val;
pub use verdict::Verdict;
pub(crate) use vtable::{CloneFn, DebugFn, DropFn, EqFn, HashFn, VTable};

mod dyn_val;
pub(crate) mod list;
pub(crate) mod map;
mod option;
mod result;
mod string;
mod string_buf;
mod val;
mod verdict;
mod vtable;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum TypeDescription {
    /// Some type that we don't know how to decompose
    Leaf,

    /// `Option<T>`
    Option(TypeId),

    /// `Result<T, E>`
    Result(TypeId, TypeId),

    /// `Verdict<A, R>`
    Verdict(TypeId, TypeId),

    /// `List<T>`
    List(TypeId),

    /// `Map<K, V>`
    Map(TypeId, TypeId),

    /// `Val<T>`
    Val(TypeId),
}

#[derive(Clone)]
pub(crate) struct Ty {
    /// The name of the type in Rust, mostly for diagnostic purposes
    pub rust_name: &'static str,

    /// The memory alignment of the type in bytes
    pub layout: Layout,

    /// The [`TypeId`] corresponding to this type
    pub type_id: TypeId,

    /// Description of the structure of the type
    pub description: TypeDescription,
}

impl Ty {
    fn new<T: 'static>(description: TypeDescription) -> Self {
        Self {
            rust_name: type_name::<T>(),
            layout: Layout::of::<T>(),
            type_id: TypeId::of::<T>(),
            description,
        }
    }
}

static GLOBAL_TYPE_REGISTRY: LazyLock<Mutex<TypeRegistry>> =
    LazyLock::new(|| Mutex::new(TypeRegistry::default()));

/// A map from [`TypeId`] to a [`Ty`], which is a description of the type
#[derive(Clone, Default)]
pub(crate) struct TypeRegistry {
    map: HashMap<TypeId, &'static Ty>,
}

impl TypeRegistry {
    pub fn store<T: 'static>(description: TypeDescription) -> Ty {
        let ty = Ty::new::<T>(description);
        GLOBAL_TYPE_REGISTRY
            .lock()
            .unwrap()
            .map
            .entry(ty.type_id)
            .or_insert_with(|| {
                // Leaking is fine because we only store each type once in the
                // global TypeRegistry.
                Box::leak(Box::new(ty))
            })
            .clone()
    }

    pub fn get(id: TypeId) -> Option<&'static Ty> {
        let registry = GLOBAL_TYPE_REGISTRY.lock().unwrap();
        registry.map.get(&id).map(|v| &**v)
    }

    /// Register a type implementing [`Value`]
    pub fn resolve<T: Value>() -> Ty {
        T::resolve()
    }
}

/// A type that can be passed to Roto.
///
/// This trait is _sealed_, meaning that it cannot be implemented by downstream
/// crates, instead these types can be wrapped in [`Val`].
///
/// The [`Value::Transformed`] type represents the type that this type will be
/// converted into before being passed to Roto. For example, `Option` will be
/// converted into a type with the same variants, but a fixed layout.
///
/// The [`Value::AsParam`] then specifies how this value is passed to a Roto
/// function. Most primitives are simply passed by value, but many other types
/// are passed by `*mut Value::Transformed`.
#[diagnostic::on_unimplemented(
    note = "`Value` is implemented for Roto's built-in types and `Val<T>`.",
    note = "You cannot implement `Value` for your own types but you can wrap them in `Val<T>`."
)]
#[sealed(pub(crate))]
pub trait Value: Sized + 'static {
    /// Intermediate type that can be used to convert a type to a Roto type
    type Transformed: Clone + Send + Sync;

    /// The type that this type should be converted into when passed to Roto
    #[allow(private_bounds)]
    type AsParam: Param<Self::Transformed>;

    /// Transform this value into a value that Roto understands
    fn transform(self) -> Self::Transformed;

    /// Transform this a Roto value back into this type
    fn untransform(transformed: Self::Transformed) -> Self;

    /// Turn the transformed value into a proper Roto function parameter.
    fn as_param(transformed: &mut Self::Transformed) -> Self::AsParam {
        Self::AsParam::as_param(transformed)
    }

    /// Turn a Roto function parameter into a transformed value.
    fn to_value(param: Self::AsParam) -> Self::Transformed {
        Self::AsParam::to_value(param)
    }

    /// Attempt to convert an IR value into `Self`
    #[cfg(test)]
    #[allow(private_interfaces)]
    fn from_ir_value(
        mem: &mut Memory,
        value: IrValue,
    ) -> Result<Self::AsParam, IrValueDoesNotMatchType> {
        Self::AsParam::from_ir_value(mem, value)
    }

    /// Put information about this type into the global type registry
    ///
    /// The information is also returned for direct use.
    #[allow(private_interfaces)]
    fn resolve() -> Ty;

    /// Return the name of this type.
    fn name() -> &'static str {
        std::any::type_name::<Self>()
    }

    /// Hash this value
    fn hash(this: &Self::Transformed, hasher: &mut DefaultHasher);

    /// Append debug representation of the this value to the string buffer
    fn debug(this: &Self::Transformed, buf: &mut String);
}

#[cfg(test)]
pub(crate) struct IrValueDoesNotMatchType;

pub(crate) trait Param<T>: Sized {
    fn as_param(value: &mut T) -> Self;

    fn to_value(self) -> T;

    #[cfg(test)]
    fn from_ir_value(
        mem: &mut Memory,
        value: IrValue,
    ) -> Result<Self, IrValueDoesNotMatchType>;
}

impl<T> Param<T> for *mut T {
    fn as_param(transformed: &mut T) -> Self {
        transformed as *mut T
    }

    fn to_value(self) -> T {
        unsafe { std::ptr::read(self) }
    }

    #[cfg(test)]
    fn from_ir_value(
        mem: &mut Memory,
        value: IrValue,
    ) -> Result<Self, IrValueDoesNotMatchType> {
        let IrValue::Pointer(p) = value else {
            return Err(IrValueDoesNotMatchType);
        };
        Ok(mem.read_slice(p, std::mem::size_of::<T>()).as_ptr() as *mut T)
    }
}

#[sealed]
impl<A: Value, R: Value> Value for Verdict<A, R>
where
    A::Transformed: Clone,
    R::Transformed: Clone,
{
    type Transformed = Verdict<A::Transformed, R::Transformed>;
    type AsParam = *mut Self::Transformed;

    fn transform(self) -> Self::Transformed {
        match self {
            Self::Accept(a) => Verdict::Accept(a.transform()),
            Self::Reject(r) => Verdict::Reject(r.transform()),
        }
    }

    fn untransform(transformed: Self::Transformed) -> Self {
        match transformed {
            Verdict::Accept(a) => Self::Accept(A::untransform(a)),
            Verdict::Reject(r) => Self::Reject(R::untransform(r)),
        }
    }

    #[allow(private_interfaces)]
    fn resolve() -> Ty {
        let t = A::resolve().type_id;
        let e = R::resolve().type_id;

        let desc = TypeDescription::Verdict(t, e);
        TypeRegistry::store::<Self>(desc)
    }

    fn hash(this: &Self::Transformed, h: &mut DefaultHasher) {
        match this {
            Verdict::Accept(x) => {
                Hash::hash(&1u8, h);
                A::hash(x, h);
            }
            Verdict::Reject(x) => {
                Hash::hash(&0u8, h);
                R::hash(x, h);
            }
        }
    }

    fn debug(this: &Self::Transformed, buf: &mut String) {
        match this {
            Verdict::Accept(x) => {
                buf.push_str("Accept(");
                A::debug(x, buf);
                buf.push(')');
            }
            Verdict::Reject(x) => {
                buf.push_str("Reject(");
                R::debug(x, buf);
                buf.push(')');
            }
        }
    }
}

#[sealed]
impl<T: Value, E: Value> Value for Result<T, E>
where
    T::Transformed: Clone,
    E::Transformed: Clone,
{
    type Transformed = RotoResult<T::Transformed, E::Transformed>;
    type AsParam = *mut Self::Transformed;

    fn transform(self) -> Self::Transformed {
        match self {
            Self::Ok(a) => RotoResult::Ok(a.transform()),
            Self::Err(r) => RotoResult::Err(r.transform()),
        }
    }

    fn untransform(transformed: Self::Transformed) -> Self {
        match transformed {
            RotoResult::Ok(a) => Self::Ok(T::untransform(a)),
            RotoResult::Err(r) => Self::Err(E::untransform(r)),
        }
    }

    #[allow(private_interfaces)]
    fn resolve() -> Ty {
        let t = T::resolve().type_id;
        let e = E::resolve().type_id;

        let desc = TypeDescription::Result(t, e);
        TypeRegistry::store::<Self>(desc)
    }

    fn hash(this: &Self::Transformed, h: &mut DefaultHasher) {
        match this {
            RotoResult::Ok(x) => {
                Hash::hash(&1u8, h);
                T::hash(x, h);
            }
            RotoResult::Err(x) => {
                Hash::hash(&0u8, h);
                E::hash(x, h);
            }
        }
    }

    fn debug(this: &Self::Transformed, buf: &mut String) {
        match this {
            RotoResult::Ok(x) => {
                buf.push_str("Ok(");
                T::debug(x, buf);
                buf.push(')');
            }
            RotoResult::Err(x) => {
                buf.push_str("Err(");
                E::debug(x, buf);
                buf.push(')');
            }
        }
    }
}

#[sealed]
impl<T: Value> Value for Option<T> {
    type Transformed = RotoOption<T::Transformed>;
    type AsParam = *mut Self::Transformed;

    fn transform(self) -> Self::Transformed {
        match self {
            Some(t) => RotoOption::Some(t.transform()),
            None => RotoOption::None,
        }
    }

    fn untransform(transformed: Self::Transformed) -> Self {
        match transformed {
            RotoOption::Some(t) => Some(T::untransform(t)),
            RotoOption::None => None,
        }
    }

    #[allow(private_interfaces)]
    fn resolve() -> Ty {
        let t = T::resolve().type_id;

        let desc = TypeDescription::Option(t);
        TypeRegistry::store::<Self>(desc)
    }

    fn hash(this: &Self::Transformed, h: &mut DefaultHasher) {
        match this {
            RotoOption::Some(x) => {
                Hash::hash(&1u8, h);
                T::hash(x, h);
            }
            RotoOption::None => {
                Hash::hash(&0u8, h);
            }
        }
    }

    fn debug(this: &Self::Transformed, buf: &mut String) {
        match this {
            RotoOption::Some(x) => {
                buf.push_str("Some(");
                T::debug(x, buf);
                buf.push(')');
            }
            RotoOption::None => {
                buf.push_str("None");
            }
        }
    }
}

impl<T> Param<Val<T>> for *mut T {
    fn as_param(value: &mut Val<T>) -> Self {
        &raw mut value.0
    }

    fn to_value(self) -> Val<T> {
        Val(unsafe { std::ptr::read(self) })
    }

    #[cfg(test)]
    fn from_ir_value(
        mem: &mut Memory,
        value: IrValue,
    ) -> Result<Self, IrValueDoesNotMatchType> {
        let IrValue::Pointer(p) = value else {
            return Err(IrValueDoesNotMatchType);
        };
        Ok(mem.read_slice(p, std::mem::size_of::<T>()).as_ptr() as *mut T)
    }
}

#[sealed]
impl<T: 'static + Clone + PartialEq + Hash + Send + Sync + Debug> Value
    for Val<T>
{
    type Transformed = Self;
    type AsParam = *mut T;

    fn transform(self) -> Self::Transformed {
        self
    }

    fn untransform(transformed: Self::Transformed) -> Self {
        transformed
    }

    #[allow(private_interfaces)]
    fn resolve() -> Ty {
        let t = TypeId::of::<T>();

        let desc = TypeDescription::Val(t);
        TypeRegistry::store::<Self>(desc)
    }

    fn name() -> &'static str {
        std::any::type_name::<T>()
    }

    fn hash(this: &Self::Transformed, h: &mut DefaultHasher) {
        Hash::hash(this, h)
    }

    fn debug(this: &Self::Transformed, buf: &mut String) {
        write_debug(&this.0, buf);
    }
}

#[sealed]
impl Value for IpAddr {
    type Transformed = Self;
    type AsParam = *mut Self;

    fn transform(self) -> Self::Transformed {
        self
    }

    fn untransform(transformed: Self::Transformed) -> Self {
        transformed
    }

    #[allow(private_interfaces)]
    fn resolve() -> Ty {
        TypeRegistry::store::<Self>(TypeDescription::Leaf)
    }

    fn hash(this: &Self::Transformed, h: &mut DefaultHasher) {
        Hash::hash(this, h)
    }

    fn debug(this: &Self::Transformed, buf: &mut String) {
        write_display(this, buf);
    }
}

#[sealed]
impl Value for Prefix {
    type Transformed = Self;
    type AsParam = *mut Self;

    fn transform(self) -> Self::Transformed {
        self
    }

    fn untransform(transformed: Self::Transformed) -> Self {
        transformed
    }

    #[allow(private_interfaces)]
    fn resolve() -> Ty {
        TypeRegistry::store::<Self>(TypeDescription::Leaf)
    }

    fn hash(this: &Self::Transformed, h: &mut DefaultHasher) {
        Hash::hash(this, h)
    }

    fn debug(this: &Self::Transformed, buf: &mut String) {
        write_display(this, buf);
    }
}

#[sealed]
impl Value for RotoString {
    type Transformed = Self;
    type AsParam = *mut Self;

    fn transform(self) -> Self::Transformed {
        self
    }

    fn untransform(transformed: Self::Transformed) -> Self {
        transformed
    }

    #[allow(private_interfaces)]
    fn resolve() -> Ty {
        TypeRegistry::store::<Self>(TypeDescription::Leaf)
    }

    fn hash(this: &Self::Transformed, h: &mut DefaultHasher) {
        Hash::hash(this, h)
    }

    fn debug(this: &Self::Transformed, buf: &mut String) {
        write_debug(this, buf);
    }
}

#[sealed]
impl Value for StringBytes {
    type Transformed = Self;
    type AsParam = *mut Self;

    fn transform(self) -> Self::Transformed {
        self
    }

    fn untransform(transformed: Self::Transformed) -> Self {
        transformed
    }

    #[allow(private_interfaces)]
    fn resolve() -> Ty {
        TypeRegistry::store::<Self>(TypeDescription::Leaf)
    }

    fn hash(this: &Self::Transformed, h: &mut DefaultHasher) {
        Hash::hash(this, h)
    }

    fn debug(this: &Self::Transformed, buf: &mut String) {
        write_debug(this, buf);
    }
}

#[sealed]
impl Value for StringChars {
    type Transformed = Self;
    type AsParam = *mut Self;

    fn transform(self) -> Self::Transformed {
        self
    }

    fn untransform(transformed: Self::Transformed) -> Self {
        transformed
    }

    #[allow(private_interfaces)]
    fn resolve() -> Ty {
        TypeRegistry::store::<Self>(TypeDescription::Leaf)
    }

    fn hash(this: &Self::Transformed, h: &mut DefaultHasher) {
        Hash::hash(this, h)
    }

    fn debug(this: &Self::Transformed, buf: &mut String) {
        write_debug(this, buf);
    }
}

#[sealed]
impl Value for StringLines {
    type Transformed = Self;
    type AsParam = *mut Self;

    fn transform(self) -> Self::Transformed {
        self
    }

    fn untransform(transformed: Self::Transformed) -> Self {
        transformed
    }

    #[allow(private_interfaces)]
    fn resolve() -> Ty {
        TypeRegistry::store::<Self>(TypeDescription::Leaf)
    }

    fn hash(this: &Self::Transformed, h: &mut DefaultHasher) {
        Hash::hash(this, h)
    }

    fn debug(this: &Self::Transformed, buf: &mut String) {
        write_debug(this, buf);
    }
}

#[sealed]
impl Value for ErasedList {
    type Transformed = Self;
    type AsParam = *mut Self;

    fn transform(self) -> Self::Transformed {
        self
    }

    fn untransform(transformed: Self::Transformed) -> Self {
        transformed
    }

    fn resolve() -> Ty {
        TypeRegistry::store::<Self>(TypeDescription::Leaf)
    }

    fn hash(this: &Self::Transformed, h: &mut DefaultHasher) {
        ErasedList::hash_impl(this, h)
    }

    fn debug(this: &Self::Transformed, buf: &mut String) {
        ErasedList::debug_impl(this, buf)
    }
}

#[sealed]
impl<T: Value> Value for List<T> {
    type Transformed = Self;
    type AsParam = *mut Self;

    fn transform(self) -> Self::Transformed {
        self
    }

    fn untransform(transformed: Self::Transformed) -> Self {
        transformed
    }

    #[allow(private_interfaces)]
    fn resolve() -> Ty {
        let t = T::resolve().type_id;

        let desc = TypeDescription::List(t);
        TypeRegistry::store::<Self>(desc)
    }

    fn hash(this: &Self::Transformed, h: &mut DefaultHasher) {
        this.hash_impl(h);
    }

    fn debug(this: &Self::Transformed, buf: &mut String) {
        this.debug_impl(buf);
    }
}

#[sealed]
impl Value for ErasedMap {
    type Transformed = Self;
    type AsParam = *mut Self;

    fn transform(self) -> Self::Transformed {
        self
    }

    fn untransform(transformed: Self::Transformed) -> Self {
        transformed
    }

    fn resolve() -> Ty {
        TypeRegistry::store::<Self>(TypeDescription::Leaf)
    }

    fn hash(this: &Self::Transformed, h: &mut DefaultHasher) {
        this.hash_impl(h);
    }

    fn debug(this: &Self::Transformed, buf: &mut String) {
        this.debug_impl(buf);
    }
}

#[sealed]
impl<K: Value, V: Value> Value for Map<K, V> {
    type Transformed = Self;
    type AsParam = *mut Self;

    fn transform(self) -> Self::Transformed {
        self
    }

    fn untransform(transformed: Self::Transformed) -> Self {
        transformed
    }

    #[allow(private_interfaces)]
    fn resolve() -> Ty {
        let k = K::resolve().type_id;
        let v = V::resolve().type_id;

        let desc = TypeDescription::Map(k, v);
        TypeRegistry::store::<Self>(desc)
    }

    fn hash(this: &Self::Transformed, h: &mut DefaultHasher) {
        this.hash_impl(h);
    }

    fn debug(this: &Self::Transformed, buf: &mut String) {
        this.debug_impl(buf);
    }
}

#[sealed]
impl Value for VTable {
    type Transformed = Self;

    type AsParam = *mut Self;

    fn transform(self) -> Self::Transformed {
        self
    }

    fn untransform(transformed: Self::Transformed) -> Self {
        transformed
    }

    #[allow(private_interfaces)]
    fn resolve() -> Ty {
        TypeRegistry::store::<Self>(TypeDescription::Leaf)
    }

    fn hash(this: &Self::Transformed, h: &mut DefaultHasher) {
        Hash::hash(this, h)
    }

    fn debug(_this: &Self::Transformed, _buf: &mut String) {
        // this is undefined
    }
}

impl Param<DynVal> for DynVal {
    fn as_param(value: &mut DynVal) -> Self {
        *value
    }

    fn to_value(self) -> DynVal {
        self
    }

    #[cfg(test)]
    fn from_ir_value(
        _mem: &mut Memory,
        _value: IrValue,
    ) -> Result<Self, IrValueDoesNotMatchType> {
        panic!("not supported in IR evaluation")
    }
}

#[sealed]
impl Value for DynVal {
    type Transformed = Self;

    type AsParam = Self;

    fn transform(self) -> Self::Transformed {
        self
    }

    fn untransform(transformed: Self::Transformed) -> Self {
        transformed
    }

    fn resolve() -> Ty {
        TypeRegistry::store::<Self>(TypeDescription::Leaf)
    }

    fn hash(_this: &Self::Transformed, _h: &mut DefaultHasher) {
        // this is undefined
    }

    fn debug(_this: &Self::Transformed, _buf: &mut String) {
        // this is undefined
    }
}

#[cfg(test)]
impl TryFrom<&IrValue> for () {
    type Error = ();

    fn try_from(_: &IrValue) -> Result<Self, Self::Error> {
        Err(())
    }
}

impl Param<()> for () {
    fn as_param(_: &mut ()) -> Self {}

    fn to_value(self) {}

    #[cfg(test)]
    fn from_ir_value(
        _mem: &mut Memory,
        _value: IrValue,
    ) -> Result<Self, IrValueDoesNotMatchType> {
        Ok(())
    }
}

#[sealed]
impl Value for () {
    type Transformed = Self;
    type AsParam = Self;

    fn transform(self) -> Self::Transformed {
        self
    }

    fn untransform(transformed: Self::Transformed) -> Self {
        transformed
    }

    #[allow(private_interfaces)]
    fn resolve() -> Ty {
        TypeRegistry::store::<Self>(TypeDescription::Leaf)
    }

    fn hash(this: &Self::Transformed, h: &mut DefaultHasher) {
        Hash::hash(this, h)
    }

    fn debug(_this: &Self::Transformed, buf: &mut String) {
        buf.push_str("()");
    }
}

macro_rules! simple_value {
    ($t:ty, $ir:ident, $p:path) => {
        simple_value!($t, $ir, $p, write_debug);
    };
    ($t:ty, $ir:ident, $p:path, $d:path) => {
        #[cfg(test)]
        impl From<$t> for IrValue {
            fn from(value: $t) -> Self {
                IrValue::$ir(value)
            }
        }

        #[cfg(test)]
        impl TryFrom<&IrValue> for $t {
            type Error = ();

            fn try_from(value: &IrValue) -> Result<Self, Self::Error> {
                match value {
                    IrValue::$ir(x) => Ok(*x),
                    _ => Err(()),
                }
            }
        }

        impl Param<$t> for $t {
            fn as_param(value: &mut $t) -> Self {
                *value
            }

            fn to_value(self) -> $t {
                self
            }

            #[cfg(test)]
            fn from_ir_value(
                _: &mut Memory,
                value: IrValue,
            ) -> Result<Self, IrValueDoesNotMatchType> {
                let IrValue::$ir(p) = value else {
                    return Err(IrValueDoesNotMatchType);
                };
                Ok(p)
            }
        }

        #[sealed]
        impl Value for $t {
            type Transformed = Self;
            type AsParam = Self;

            fn transform(self) -> Self::Transformed {
                self
            }

            fn untransform(transformed: Self::Transformed) -> Self {
                transformed
            }

            #[allow(private_interfaces)]
            fn resolve() -> Ty {
                TypeRegistry::store::<Self>(TypeDescription::Leaf)
            }

            fn hash(this: &Self::Transformed, h: &mut DefaultHasher) {
                $p(this, h)
            }

            fn debug(this: &Self::Transformed, buf: &mut String) {
                $d(this, buf)
            }
        }
    };
}

fn hash_f32<H: Hasher>(x: &f32, hasher: &mut H) {
    u32::from_ne_bytes(x.to_ne_bytes()).hash(hasher)
}

fn hash_f64<H: Hasher>(x: &f64, hasher: &mut H) {
    u64::from_ne_bytes(x.to_ne_bytes()).hash(hasher)
}

fn write_debug<T: Debug>(x: &T, buf: &mut String) {
    let _ = write!(buf, "{x:?}");
}

fn write_display<T: Display>(x: &T, buf: &mut String) {
    let _ = write!(buf, "{x}");
}

simple_value!(bool, Bool, Hash::hash);
simple_value!(u8, U8, Hash::hash);
simple_value!(u16, U16, Hash::hash);
simple_value!(u32, U32, Hash::hash);
simple_value!(u64, U64, Hash::hash);
simple_value!(i8, I8, Hash::hash);
simple_value!(i16, I16, Hash::hash);
simple_value!(i32, I32, Hash::hash);
simple_value!(i64, I64, Hash::hash);
simple_value!(f32, F32, hash_f32);
simple_value!(f64, F64, hash_f64);
simple_value!(char, Char, Hash::hash);
simple_value!(Asn, Asn, Hash::hash, write_display);
