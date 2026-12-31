use std::{
    net::{IpAddr, Ipv4Addr, Ipv6Addr},
    ptr::NonNull,
};

use inetnum::{addr::Prefix, asn::Asn};

use crate::{
    library,
    runtime::{func::OutPtr, items::Library},
    value::{
        DynVal, ErasedList, List, RotoString, StringBuf, StringBytes,
        StringChars, StringLines, VTable, Val,
        list::ffi::{list_get, list_remove},
        map::{
            ErasedMap,
            ffi::{map_get, map_remove},
        },
    },
};

fn format_num(val: i128) -> std::string::String {
    let num = val
        .abs()
        .to_string()
        .as_bytes()
        .rchunks(3)
        .rev()
        .map(str::from_utf8)
        .collect::<Result<Vec<&str>, _>>()
        .unwrap()
        .join(",");

    if val < 0 { format!("-{num}") } else { num }
}

macro_rules! int_docs {
    ($t:ty) => {&{
        #[allow(unused_comparisons)]
        let signed = if <$t>::MIN < 0 { "signed" } else { "unsigned" };
        let bits = <$t>::BITS;
        let min = format_num(<$t>::MIN as i128);
        let max = format_num(<$t>::MAX as i128);
        format!("The {signed} {bits}-bit integer type.\n\nThis type can represent integers from {min} up to (and including) {max}.")
    }};
}

macro_rules! to_string_impl {
    ($t:ty) => {
        library! {
            impl $t {
                /// Convert this value into a `String`.
                fn to_string(self) -> RotoString {
                    self.to_string().into()
                }
            }
        }
    };
}

macro_rules! float_docs {
    ($t:ty) => {
        &{
            #[allow(unused_comparisons)]
            let bits = std::mem::size_of::<$t>() * 8;
            format!("The {bits}-bit floating point type.")
        }
    };
}

macro_rules! float_impl {
    ($t:ty) => {
        library! {
            impl $t {
                /// Returns the smallest integer greater than or equal to self.
                fn floor(self) -> Self {
                    self.floor()
                }

                /// Returns the smallest integer greater than or equal to self.
                fn ceil(self) -> Self {
                    self.ceil()
                }

                /// Returns the nearest integer to self. If a value is half-way between two integers, round away from 0.0.
                fn round(self) -> Self {
                    self.round()
                }

                /// Computes the absolute value of self.
                fn abs(self) -> Self {
                    self.abs()
                }

                /// Returns the square root of a number.
                fn sqrt(self) -> Self {
                    self.sqrt()
                }

                /// Raises a number to a floating point power.
                fn pow(self, exp: Self) -> Self {
                    self.powf(exp)
                }

                /// Returns true if this value is NaN.
                fn is_nan(self) -> bool {
                    self.is_nan()
                }

                /// Returns true if this value is positive infinity or negative infinity, and false otherwise.
                fn is_infinite(self) -> bool {
                    self.is_infinite()
                }

                /// Returns true if this number is neither infinite nor NaN.
                fn is_finite(self) -> bool {
                    self.is_finite()
                }
            }
        }
    };
}

macro_rules! int_impl {
    ($t:ty) => {
        library! {
            impl $t {
                /// Raises a number to an integer power.
                fn pow(self, exp: u32) -> Self {
                    self.wrapping_pow(exp)
                }
            }
        }
    };
}

fn ip_addr_methods() -> Library {
    library! {
        impl IpAddr {
            /// Check whether two IP addresses are equal.
            ///
            /// A more convenient but equivalent method for checking equality is via the `==` operator.
            ///
            /// An IPv4 address is never equal to an IPv6 address. IP addresses are considered equal if
            /// all their bits are equal.
            ///
            /// ```roto
            /// let a = 192.0.0.0 == 192.0.0.0;   // -> true
            /// let b = ::0 == ::0;               // -> true
            /// let c = 192.0.0.0 == 192.0.0.1;   // -> false
            /// let d = 0.0.0.0 == 0::0;          // -> false
            ///
            /// // or equivalently:
            /// let e = 192.0.0.0.eq(192.0.0.0);  // -> true
            /// ```
            fn eq(self, other: IpAddr) -> bool {
                self == other
            }

            /// Returns true if this address is an IPv4 address, and false otherwise.
            ///
            /// ```roto
            /// let a = 1.1.1.1.is_ipv4(); // -> true
            /// let b = ::.is_ipv4();      // -> false
            /// ```
            fn is_ipv4(self) -> bool {
                self.is_ipv4()
            }

            /// Returns true if this address is an IPv6 address, and false otherwise.
            ///
            /// ```roto
            /// let a = 1.1.1.1.is_ipv6(); // -> false
            /// let b = ::.is_ipv6();      // -> true
            /// ```
            fn is_ipv6(self) -> bool {
                self.is_ipv6()
            }

            /// Converts this address to an IPv4 if it is an IPv4-mapped IPv6 address; otherwise, it returns self as-is.
            fn to_canonical(self) -> IpAddr {
                self.to_canonical()
            }

            /// The IPv4 address pointing to localhost: `127.0.0.1`
            const LOCALHOSTV4: IpAddr = IpAddr::from(Ipv4Addr::LOCALHOST);

            /// The IPv6 address pointing to localhost: `::1`
            const LOCALHOSTV6: IpAddr = IpAddr::from(Ipv6Addr::LOCALHOST);
        }
    }
}

fn string_methods() -> Library {
    library! {
        impl RotoString {
            /// Create a new string from a list of characters.
            ///
            /// ```roto
            /// let a = String.from_chars(['h', 'e', 'l', 'l', 'o']); // -> "hello"
            /// ```
            fn from_chars(chars: List<char>) -> RotoString {
                RotoString::from_chars(chars)
            }

            /// Append a string to another, creating a new string.
            ///
            /// ```roto
            /// let a = "hello".append(" ").append("world"); // -> "hello world"
            /// ```
            fn append(self, other: Self) -> Self {
                format!("{self}{other}").into()
            }

            /// Check whether a string contains another string.
            ///
            /// ```roto
            /// let a = "haystack".contains("hay");  // -> true
            /// let b = "haystack".contains("corn"); // -> false
            /// ```
            fn contains(self, needle: Self) -> bool {
                self.contains(&needle)
            }

            /// Check whether a string starts with a given prefix.
            ///
            /// ```roto
            /// let a = "haystack".starts_with("hay");   // -> true
            /// let b = "haystack".starts_with("trees"); // -> false
            /// ```
            fn starts_with(self, prefix: Self) -> bool {
                self.starts_with(&prefix)
            }

            /// Check whether a string ends with a given suffix.
            ///
            /// ```roto
            /// let a = "haystack".ends_with("stack"); // -> true
            /// let b = "haystack".ends_with("black"); // -> false
            /// ```
            fn ends_with(self, suffix: Self) -> bool {
                self.ends_with(&suffix)
            }

            /// Create a new string with all characters converted to lowercase.
            ///
            /// ```roto
            /// let a = "LOUD".to_lowercase(); // -> "loud"
            /// ```
            fn to_lowercase(self) -> Self {
                self.to_lowercase()
            }

            /// Create a new string with all characters converted to uppercase.
            ///
            /// ```roto
            /// let a = "quiet".to_uppercase(); // -> "QUIET"
            /// ```
            fn to_uppercase(self) -> Self {
                self.to_uppercase()
            }

            /// Repeat a string `n` times and join them.
            ///
            /// ```roto
            /// let a = "ha".repeat(6); // -> "hahahahahaha"
            /// ```
            fn repeat(self, n: u64) -> Self {
                self.repeat(n as usize)
            }

            /// Check for string equality.
            fn eq(self, other: Self) -> bool {
                self.eq(&other)
            }

            /// Replace all occurrences of `from` with `to`.
            ///
            /// ```roto
            /// let a = "In rust we trust".replace("rust", "roto"); // -> "In roto we troto"
            /// ```
            fn replace(self, from: Self, to: Self) -> Self {
                self.replace(&from, &to)
            }

            /// Split a string by a separator.
            ///
            /// ```roto
            /// let a = "one, two, three".split(", "); // -> ["one", "two", "three"]
            /// ```
            fn split(self, separator: RotoString) -> List<RotoString> {
                self.split(&separator)
            }

            /// Get a view of this string indexed by bytes.
            fn bytes(self) -> StringBytes {
                self.bytes()
            }

            /// Get a view of this string indexed by chars.
            fn chars(self) -> StringChars {
                self.chars()
            }

            /// Get a view of this string indexed by lines.
            fn lines(self) -> StringLines {
                self.lines()
            }

            /// Create a new string by removing leading and trailing
            /// whitespace.
            ///
            /// ```roto
            /// let a = "  Roto!  ".trim(); // -> "Roto!"
            /// ```
            fn trim(self) -> Self {
                self.trim()
            }

            /// Create a new string by removing leading whitespace.
            ///
            /// ```roto
            /// let a = "  Roto!  ".trim_start(); // -> "Roto!  "
            /// ```
            fn trim_start(self) -> Self {
                self.trim_start()
            }

            /// Create a new string by removing trailing whitespace.
            ///
            /// ```roto
            /// let a = "  Roto!  ".trim_end(); // -> "  Roto!"
            /// ```
            fn trim_end(self) -> Self {
                self.trim_end()
            }

            /// Create a new string by removing a given prefix.
            ///
            /// Returns `None` if the string does not contain the prefix.
            ///
            /// ```roto
            /// let a = "RustRoto!".strip_prefix("Rust"); // -> "Roto!"
            /// ```
            fn strip_prefix(self, prefix: RotoString) -> Option<RotoString> {
                self.strip_prefix(&prefix)
            }

            /// Create a new string by removing a given suffix.
            ///
            /// Returns `None` if the string does not contain the suffix.
            ///
            /// ```roto
            /// let a = "Roto!Rust".strip_suffix("Rust"); // -> "Roto!"
            /// ```
            fn strip_suffix(self, suffix: RotoString) -> Option<RotoString> {
                self.strip_suffix(&suffix)
            }

            /// Splits this string at `separator` at most `n` times.
            ///
            /// If there are more than `n - 1` separators, the last list element
            /// will contain the rest of the string.
            ///
            /// ```roto
            /// let a = "Rust!Roto!String".splitn(2, "!");
            /// // -> ["Rust", "Roto!String"]
            /// ```
            fn splitn(self, n: u64, separator: RotoString) -> List<RotoString> {
                self.splitn(n as usize, &separator)
            }

            /// Splits this string at `separator` at most `n` times starting
            /// from the end.
            ///
            /// If there are more than `n - 1` separators, the last list element
            /// will contain the remaining prefix of the string.
            ///
            /// ```roto
            /// let a = "Rust!Roto!String".rsplitn(2, "!");
            /// // -> ["String", "Rust!Roto"]
            /// ```
            fn rsplitn(self, n: u64, separator: RotoString) -> List<RotoString> {
                self.rsplitn(n as usize, &separator)
            }
        }

        impl StringBytes {
            /// Get the length of the string in bytes.
            fn len(self) -> u64 {
                self.len() as u64
            }

            /// Get the character at byte offset `idx`.
            fn get(self, idx: u64) -> Option<char> {
                let idx = idx.try_into().ok()?;
                self.get(idx)
            }

            /// Slice this string based on byte indices.
            ///
            /// The byte at index `end` is not included in the returned
            /// string.
            ///
            /// This method returns `None` if either `start` or `end` is out of
            /// bounds or if `start` is greater than `end`. Additionally, this
            /// method also returns `None` if the resulting string would not be
            /// valid UTF-8, i.e. when the one of the indices is within a code
            /// point.
            fn slice(self, start: u64, end: u64) -> Option<RotoString> {
                let start = start.try_into().ok()?;
                let end = end.try_into().ok()?;
                self.slice(start, end)
            }

            /// Returns the list of bytes of this string.
            fn list(self) -> List<u8> {
                self.list()
            }
        }

        impl StringChars {
            /// Get the number of characters in a string.
            fn len(self) -> u64 {
                self.len() as u64
            }

            /// Get the nth character of this string.
            fn get(self, idx: u64) -> Option<char> {
                let idx = idx.try_into().ok()?;
                self.get(idx)
            }

            /// Slice this string based on the character indices.
            ///
            /// The character at index `end` is not included in the returned
            /// string.
            ///
            /// This method returns `None` if either `start` or `end` is out of
            /// bounds or if `start` is greater than `end`.
            fn slice(self, start: u64, end: u64) -> Option<RotoString> {
                let start = start.try_into().ok()?;
                let end = end.try_into().ok()?;
                self.slice(start, end)
            }

            /// Get a list of characters that this string consists of.
            fn list(self) -> List<char> {
                self.list()
            }
        }

        impl StringLines {
            /// Get the number of lines in this string.
            fn len(self) -> u64 {
                self.len() as u64
            }

            /// Get the nth line in this string.
            fn get(self, idx: u64) -> Option<char> {
                let idx = idx.try_into().ok()?;
                self.get(idx)
            }

            /// Slice this string by lines.
            ///
            /// The line at index `end` is not included in the returned string.
            ///
            /// This method returns `None` if either `start` or `end` is out of
            /// bounds or if `start` is greater than `end`.
            fn slice(self, start: u64, end: u64) -> Option<RotoString> {
                let start = start.try_into().ok()?;
                let end = end.try_into().ok()?;
                self.slice(start, end)
            }

            /// Get a list of lines.
            fn list(self) -> List<RotoString> {
                self.list()
            }
        }
    }
}

pub fn built_ins() -> Library {
    library! {
        use Option::{Some, None};
        use Result::{Ok, Err};

        /// Hash the value and return the result.
        ///
        /// This is not in the prelude, so you have to access it via `std.hash`.
        /// The result is **not** guaranteed to be identical to the same value
        /// hashed in Rust, even though in many cases it will appear to be the
        /// same.
        #[vtables(T)]
        #[sig = "fn[T](T) -> u64"]
        fn hash(v: VTable, x: DynVal) -> u64 {
            use std::hash::DefaultHasher;
            use std::hash::Hasher;
            let mut hasher = DefaultHasher::new();
            let hasher_ptr = &raw mut hasher;
            unsafe { (v.hash_fn)(hasher_ptr, x.0) };
            if let Some(f) = v.drop_fn {
                unsafe { f(x.0) }
            }
            hasher.finish()
        }

        /// Generate the debug representation of the value and return the result.
        ///
        /// This is not in the prelude, so you have to access it via `std.debug`.
        #[vtables(T)]
        #[sig = "fn[T](T) -> String"]
        fn debug(v: VTable, x: DynVal) -> RotoString {
            let mut buf = String::new();
            unsafe { (v.debug_fn)(&raw mut buf, x.0) };
            if let Some(f) = v.drop_fn {
                unsafe { f(x.0) }
            }
            buf.into()
        }

        /// The boolean type.
        ///
        /// This type has two possible values: `true` and `false`. Several
        /// boolean operations can be used with booleans, such as `&&` (
        /// logical and), `||` (logical or) and `not`.
        #[value]
        type bool = bool;

        #[doc = int_docs!(u8)]
        #[value]
        type u8 = u8;

        #[doc = int_docs!(u16)]
        #[value]
        type u16 = u16;

        #[doc = int_docs!(u32)]
        #[value]
        type u32 = u32;

        #[doc = int_docs!(u64)]
        #[value]
        type u64 = u64;

        #[doc = int_docs!(i8)]
        #[value]
        type i8 = i8;

        #[doc = int_docs!(i16)]
        #[value]
        type i16 = i16;

        #[doc = int_docs!(i32)]
        #[value]
        type i32 = i32;

        #[doc = int_docs!(i64)]
        #[value]
        type i64 = i64;

        #[doc = float_docs!(f32)]
        #[value]
        type f32 = f32;

        #[doc = float_docs!(f64)]
        #[value]
        type f64 = f64;

        /// A character in a `String`.
        ///
        /// A `char` represents a Unicode code point.
        #[value]
        type char = char;

        /// An ASN: an Autonomous System Number.
        ///
        /// An AS number can contain a number of 32-bits and is therefore similar to a [`u32`](u32).
        /// However, AS numbers cannot be manipulated with arithmetic operations. An AS number
        /// is constructed with the `AS` prefix followed by a number.
        ///
        /// Can be used to store both 2-byte and 4-byte ASNs.
        ///
        /// ```roto
        /// let a = AS0;
        /// let b = AS1010;
        /// let c = AS4294967295;
        /// ```
        #[value] type Asn = Asn;

        /// An IP address.
        ///
        /// Can be either IPv4 or IPv6.
        ///
        /// For IPv4, only dot-separated quad notation is supported.
        ///
        /// ```roto
        /// // IPv4 examples
        /// let a = 127.0.0.1;
        /// let b = 0.0.0.0;
        /// let c = 255.255.255.255;
        ///
        /// // IPv6 examples
        /// let d = 0:0:0:0:0:0:0:1;
        /// let e = ::1;
        /// let f = ::;
        /// ```
        #[copy] type IpAddr = IpAddr;

        /// An IP address prefix: the combination of an IP address and a prefix length.
        ///
        /// A prefix can be constructed with the `/` operator or with the
        /// [`Prefix.new`](Prefix.new) function. This operator takes an [`IpAddr`](IpAddr)
        /// and a [`u8`](u8) as operands.
        ///
        /// ```roto
        /// let a = 1.1.1.0 / 8;
        /// let b = 192.0.0.0 / 24;
        /// ```
        #[copy] type Prefix = Prefix;

        /// The string type.
        ///
        /// A `String` literal is created by putting some text between double
        /// quotes.
        ///
        /// ```roto
        /// let a = "Hello!";
        /// ```
        ///
        /// See [the language reference](#lang_strings) for more information.
        /// Roto supports string formatting when a string literal is prefixed
        /// with an `f`.
        #[clone] type String = RotoString;

        impl RotoString {
            /// Convert this value into a `String`
            fn to_string(self) -> Self {
                self
            }
        }

        /// A view into a string indexed by bytes.
        #[clone] type StringBytes = StringBytes;

        /// A view into a string indexed by chars.
        #[clone] type StringChars = StringChars;

        /// A view into a string indexed by lines.
        #[clone] type StringLines = StringLines;

        include!(to_string_impl!(bool));
        include!(to_string_impl!(u8));
        include!(to_string_impl!(u16));
        include!(to_string_impl!(u32));
        include!(to_string_impl!(u64));
        include!(to_string_impl!(i8));
        include!(to_string_impl!(i16));
        include!(to_string_impl!(i32));
        include!(to_string_impl!(i64));
        include!(to_string_impl!(f32));
        include!(to_string_impl!(f64));
        include!(to_string_impl!(char));
        include!(to_string_impl!(IpAddr));
        include!(to_string_impl!(Prefix));
        include!(to_string_impl!(Asn));

        include!(float_impl!(f32));
        include!(float_impl!(f64));

        include!(int_impl!(u8));
        include!(int_impl!(u16));
        include!(int_impl!(u32));
        include!(int_impl!(u64));
        include!(int_impl!(i8));
        include!(int_impl!(i16));
        include!(int_impl!(i32));
        include!(int_impl!(i64));

        impl Prefix {
            /// Construct a new prefix.
            ///
            /// A prefix can also be constructed with the `/` operator.
            ///
            /// ```roto
            /// let a = Prefix.new(192.169.0.0, 16);
            ///
            /// // or equivalently
            /// let b = 192.169.0.0 / 16;
            /// ```
            fn new(ip: IpAddr, len: u8) -> Prefix {
                Prefix::new_relaxed(ip, len).unwrap()
            }

            /// Returns the IP address part of a prefix.
            fn addr(self) -> IpAddr {
                self.addr()
            }

            /// Returns the smallest address of the prefix.
            ///
            /// This is the same as `Prefix.addr`.
            fn min_addr(self) -> IpAddr {
                self.min_addr()
            }

            /// Returns the largest address of the prefix.
            fn max_addr(self) -> IpAddr {
                self.max_addr()
            }

            /// Returns the length part of a prefix.
            fn len(self) -> u8 {
                self.len()
            }

            /// Check whether those prefixes are the same.
            fn eq(self, other: Self) -> bool {
                self == other
            }
        }

        include!(ip_addr_methods());
        include!(string_methods());

        /// A mutable string type.
        ///
        /// It is possible to mutate this type in place, allowing for faster
        /// manipulation. In particular, adding `char`s or `String` to the end
        /// of this type is much cheaper than using `+` or `String.append`.
        #[clone] type StringBuf = Val<StringBuf>;

        impl Val<StringBuf> {
            /// Create a new empty `StringBuf`.
            fn new() -> Self {
                Val(StringBuf::new())
            }

             /// Create a `StringBuf` with an initial `String`.
            fn from(s: RotoString) -> Self {
                Val(StringBuf::from(s))
            }

            /// Add a `char` to the end of this `StringBuf`.
            fn push_char(self, c: char) {
                self.0.push_char(c);
            }

            /// Add a `String` to the end of this `StringBuf`.
            fn push_string(self, s: RotoString) {
                self.0.push_string(s);
            }

            /// Get the underlying `String` of this `StringBuf`.
            fn as_string(self) -> RotoString {
                self.0.as_string()
            }
        }

        /// A growable array.
        #[clone] type List<T> = ErasedList;

        impl ErasedList {
            /// Create a new empty list.
            #[sig = "fn[T]() -> List[T]"]
            #[vtables(T)]
            fn new(vtable: VTable) -> Self {
                Self::new(vtable)
            }

            /// Append an element to the end of this list.
            #[sig = "fn[T](List[T], T)"]
            fn push(self, elem: DynVal) {
                // SAFETY: Roto ensures we don't get a null value
                let ptr = unsafe { NonNull::new_unchecked(elem.0) };

                // SAFETY: The Roto signature ensures that the types match up
                // between the list and the element.
                unsafe { self.push(ptr) };
            }

            /// Returns `true` if this list contains the given item, and `false` otherwise.
            #[sig = "fn[T](List[T], T) -> bool"]
            fn contains(self, item: DynVal) -> bool {
                // SAFETY: Roto ensures we don't get a null value
                let ptr = unsafe { NonNull::new_unchecked(item.0) };

                // SAFETY: The Roto signature ensures that the types match up
                // between the list and the element. We get item by value so we
                // can pass it to contains_owned.
                unsafe { self.contains(ptr) }
            }

            /// Returns the index of the first occurrence of the given item in
            /// this list, or `None` if the item is not found.
            #[sig = "fn[T](List[T], T) -> u64?"]
            fn index(self, item: DynVal) -> Option<u64> {
                // SAFETY: Roto ensures we don't get a null value
                let ptr = unsafe { NonNull::new_unchecked(item.0) };

                // SAFETY: The Roto signature ensures that the types match up
                // between the list and the element. We get item by value so we
                // can pass it to contains_owned.
                let idx_usize = unsafe { self.index(ptr) };
                idx_usize.map(|i| i as u64)
            }

            /// Concatenate this list with another, returning the result.
            ///
            /// The arguments are not mutated by this function.
            #[sig = "fn[T](List[T], List[T]) -> List[T]"]
            fn concat(self, other: Self) -> Self {
                // SAFETY: Roto ensures that both lists have the same
                // element type.
                unsafe { self.concat(&other) }
            }

            /// Get an element from the list.
            ///
            /// This function returns `None` if the index is out of bounds.
            #[sig = "fn[T](List[T], u64) -> T?"]
            fn get(out: OutPtr<DynVal>, self_: Self, idx: u64) {
                // SAFETY: Roto ensures that the return type of this function
                // matches the element type of the list.
                unsafe { list_get(out.ptr.cast(), self_, idx) }
            }

            /// Remove and return an element from the list.
            ///
            /// All elements to the right of the element are shifted to the left.
            ///
            /// This function returns `None` if the index is out of bounds.
            #[sig = "fn[T](List[T], u64) -> T?"]
            fn remove(out: OutPtr<DynVal>, self_: Self, idx: u64) {
                // SAFETY: Roto ensures that the return type of this function
                // matches the element type of the list.
                unsafe { list_remove(out.ptr.cast(), self_, idx) }
            }

            /// Remove all elements from the list.
            #[sig = "fn[T](List[T])"]
            fn clear(self) {
                self.clear()
            }

            /// Replace the element at the given index in this list.
            ///
            /// Returns `false` if the index is out of bounds.
            #[sig = "fn[T](List[T], u64, T) -> bool"]
            fn set(self, idx: u64, elem: DynVal) -> bool {
                // SAFETY: Roto ensures we don't get a null value
                let ptr = unsafe { NonNull::new_unchecked(elem.0) };

                // An index that doesn't fit in a usize is out of bounds. We
                // still pass it on, because the element needs to be dropped.
                let idx = usize::try_from(idx).unwrap_or(usize::MAX);

                // SAFETY: The Roto signature ensures that the types match up.
                unsafe { self.set(idx, ptr) }
            }

            /// Swap two elements in this list at the given indices.
            ///
            /// This function does nothing if either `i` or `j` is out of bounds.
            #[sig = "fn[T](List[T], u64, u64)"]
            fn swap(self, i: u64, j: u64) {
                self.swap(i as usize, j as usize);
            }

            /// Returns the length of this list.
            #[sig = "fn[T](List[T]) -> u64"]
            fn len(self) -> u64 {
                self.len() as u64
            }

            /// Returns the capacity of the current allocation of this list.
            #[sig = "fn[T](List[T]) -> u64"]
            fn capacity(self) -> u64 {
                self.capacity() as u64
            }

            /// Returns whether is list is empty.
            #[sig = "fn[T](List[T]) -> bool"]
            fn is_empty(self) -> bool {
                self.is_empty()
            }

            /// Join the strings in a list into a single string.
            #[sig = "fn(List[String], String) -> String"]
            fn join(self, separator: RotoString) -> RotoString {
                let list = unsafe { std::mem::transmute::<ErasedList, List<RotoString>>(self) };

                let s: std::string::String = list
                    .to_vec()
                    .join(&separator);
                s.into()
            }
        }

        /// A map from one set of value to another.
        #[clone] type Map<K, V> = ErasedMap;

        impl ErasedMap {
            /// Create a new empty map.
            #[sig = "fn[K, V]() -> Map[K, V]"]
            #[vtables(K)]
            #[vtables(V)]
            fn new(key_vtable: VTable, value_vtable: VTable) -> Self {
                Self::new(key_vtable, value_vtable)
            }

            /// Insert a new value into the map.
            ///
            /// If the key is already present in the map, its value is overwritten.
            #[sig = "fn[K, V](Map[K, V], K, V)"]
            fn insert(self, key: DynVal, value: DynVal) {
                // SAFETY: Roto ensures we don't get a null value
                let key_ptr = unsafe { NonNull::new_unchecked(key.0) };

                // SAFETY: Roto ensures we don't get a null value
                let value_ptr = unsafe { NonNull::new_unchecked(value.0) };

                // SAFETY: The Roto signature ensures that the types match up
                // between the list and the element.
                unsafe { self.insert(key_ptr, value_ptr) };
            }

            /// Get a value from the map.
            ///
            /// This function returns `None` if the key is not in the map.
            #[sig = "fn[K, V](Map[K, V], K) -> V?"]
            fn get(out: OutPtr<DynVal>, self_: Self, key: DynVal) {
                // SAFETY: Roto ensures we don't get a null value
                let key_ptr = unsafe { NonNull::new_unchecked(key.0) };

                // SAFETY: Roto ensures that the return type of this function
                // matches the element type of the list.
                unsafe { map_get(out.ptr.cast(), self_, key_ptr) }
            }

            /// Get a value from the map.
            ///
            /// This function returns `None` if the key is not in the map.
            #[sig = "fn[K, V](Map[K, V], K) -> V?"]
            fn remove(out: OutPtr<DynVal>, self_: Self, key: DynVal) {
                // SAFETY: Roto ensures we don't get a null value
                let key_ptr = unsafe { NonNull::new_unchecked(key.0) };

                // SAFETY: Roto ensures that the return type of this function
                // matches the element type of the list.
                unsafe { map_remove(out.ptr.cast(), self_, key_ptr) }
            }

            /// Returns whether the map contains a certain key.
            #[sig = "fn[K, V](Map[K, V], K) -> bool"]
            fn contains(self, key: DynVal) -> bool {
                // SAFETY: Roto ensures we don't get a null value
                let key_ptr = unsafe { NonNull::new_unchecked(key.0) };

                // SAFETY: Roto ensures that `key` is valid and we give
                // ownership over it.
                unsafe { self.contains(key_ptr) }
            }

            /// Removes all elements from a map.
            #[sig = "fn[K, V](Map[K, V])"]
            fn clear(self) {
                self.clear()
            }

            /// Returns the number of items in the map.
            #[sig = "fn[K, V](Map[K, V]) -> u64"]
            fn len(self) -> u64 {
                self.len() as u64
            }

            /// Returns the capacity of the current allocation of this map.
            #[sig = "fn[K, V](Map[K, V]) -> u64"]
            fn capacity(self) -> u64 {
                self.capacity() as u64
            }
        }
    }
}
