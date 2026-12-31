# Prefix
`````{roto:type} Prefix
An IP address prefix: the combination of an IP address and a prefix length.

A prefix can be constructed with the `/` operator or with the
[`Prefix.new`](Prefix.new) function. This operator takes an [`IpAddr`](IpAddr)
and a [`u8`](u8) as operands.

```roto
let a = 1.1.1.0 / 8;
let b = 192.0.0.0 / 24;
```
`````


## Methods

````{roto:method} Prefix.addr(self: Prefix) -> IpAddr
Returns the IP address part of a prefix.
````

````{roto:method} Prefix.eq(self: Prefix, other: Prefix) -> bool
Check whether those prefixes are the same.
````

````{roto:method} Prefix.len(self: Prefix) -> u8
Returns the length part of a prefix.
````

````{roto:method} Prefix.max_addr(self: Prefix) -> IpAddr
Returns the largest address of the prefix.
````

````{roto:method} Prefix.min_addr(self: Prefix) -> IpAddr
Returns the smallest address of the prefix.

This is the same as `Prefix.addr`.
````

````{roto:method} Prefix.new(ip: IpAddr, len: u8) -> Prefix
Construct a new prefix.

A prefix can also be constructed with the `/` operator.

```roto
let a = Prefix.new(192.169.0.0, 16);

// or equivalently
let b = 192.169.0.0 / 16;
```
````

````{roto:method} Prefix.to_string(self: Prefix) -> String
Convert this value into a `String`.
````

