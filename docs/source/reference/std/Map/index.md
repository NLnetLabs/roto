# Map
`````{roto:type} Map
A map from one set of value to another.
`````


## Methods

````{roto:method} Map.capacity(self: Map[K, V]) -> u64
Returns the capacity of the current allocation of this map.
````

````{roto:method} Map.clear(self: Map[K, V])
Removes all elements from a map.
````

````{roto:method} Map.contains(self: Map[K, V], key: K) -> bool
Returns whether the map contains a certain key.
````

````{roto:method} Map.get(self: Map[K, V], key: K) -> Option[V]
Get a value from the map.

This function returns `None` if the key is not in the map.
````

````{roto:method} Map.insert(self: Map[K, V], key: K, value: V)
Insert a new value into the map.

If the key is already present in the map, its value is overwritten.
````

````{roto:method} Map.len(self: Map[K, V]) -> u64
Returns the number of items in the map.
````

````{roto:method} Map.new() -> Map[K, V]
Create a new empty map.
````

````{roto:method} Map.remove(self: Map[K, V], key: K) -> Option[V]
Get a value from the map.

This function returns `None` if the key is not in the map.
````

