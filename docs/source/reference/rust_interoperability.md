(rust_interop)=
# Rust Interoperability

Roto types map directly to Rust types for interoperability. The `inetnum`
types use the [inetnum crate](https://crates.io/crates/inetnum).

| Roto type                               | Rust type                                                                                  |
| --------------------------------------- | ------------------------------------------------------------------------------------------ |
| {roto:ref}`bool`                        | [`bool`](https://doc.rust-lang.org/stable/std/primitive.bool.html)                         |
| {roto:ref}`u8`                          | [`u8`](https://doc.rust-lang.org/stable/std/primitive.u8.html)                             |
| {roto:ref}`u16`                         | [`u16`](https://doc.rust-lang.org/stable/std/primitive.u16.html)                           |
| {roto:ref}`u32`                         | [`u32`](https://doc.rust-lang.org/stable/std/primitive.u32.html)                           |
| {roto:ref}`u64`                         | [`u64`](https://doc.rust-lang.org/stable/std/primitive.u64.html)                           |
| {roto:ref}`i8`                          | [`i8`](https://doc.rust-lang.org/stable/std/primitive.i8.html)                             |
| {roto:ref}`i16`                         | [`i16`](https://doc.rust-lang.org/stable/std/primitive.i16.html)                           |
| {roto:ref}`i32`                         | [`i32`](https://doc.rust-lang.org/stable/std/primitive.i32.html)                           |
| {roto:ref}`i64`                         | [`i64`](https://doc.rust-lang.org/stable/std/primitive.i64.html)                           |
| {roto:ref}`f32`                         | [`f32`](https://doc.rust-lang.org/stable/std/primitive.f32.html)                           |
| {roto:ref}`f64`                         | [`f64`](https://doc.rust-lang.org/stable/std/primitive.f64.html)                           |
| {roto:ref}`String`                      | [`roto::value::RotoString`](https://docs.rs/roto/latest/roto/value/struct.RotoString.html) |
| [`List[T]`](#List)                      | [`roto::List<T>`](https://docs.rs/roto/latest/roto/value/struct.List.html)                 |
| {roto:ref}`IpAddr`                      | [`std::net::IpAddr`](https://doc.rust-lang.org/stable/std/net/enum.IpAddr.html)            |
| {roto:ref}`Prefix`                      | [`inetnum::addr::Prefix`](https://docs.rs/inetnum/latest/inetnum/addr/struct.Prefix.html)  |
| {roto:ref}`Asn`                         | [`inetnum::asn::Asn`](https://docs.rs/inetnum/latest/inetnum/asn/struct.Asn.html)          |
| [`Verdict[A, R]`](#Verdict)             | [`roto::value::Verdict<A, R>`](https://docs.rs/roto/latest/roto/value/enum.Verdict.html)   |
| [`Result[T, E]`](#Result)               | [`Result<T, E>`](https://doc.rust-lang.org/stable/std/result/enum.Result.html)             |
| [`T?`](#Option), [`Option[T]`](#Option) | [`Option<T>`](https://doc.rust-lang.org/stable/std/option/enum.Option.html)                |
| other types `T`                         | [`roto::value::Val<T>`](https://docs.rs/roto/latest/roto/value/struct.Val.html)            |
