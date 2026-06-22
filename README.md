# sml-patricia

A compressed radix (Patricia) trie as a purely functional, persistent key-value
map for Standard ML, parameterised over a key type with prefix operations.

## Overview

A Patricia trie stores keys that share a common prefix once, branching only
where keys differ. This makes it especially efficient for sets of strings (or
other prefix-structured keys) with shared prefixes — e.g. routing tables, IP
prefixes, file paths.

## Usage

```sml
(* Use the built-in string instance: *)
structure P = StringPatricia

val t = P.fromList [("foo", 1), ("foobar", 2), ("foobaz", 3)]

val _ = P.lookup ("foobar", t)          (* SOME 2 *)
val _ = P.longestPrefixMatch ("foobar.baz", t)  (* SOME ("foobar", 2) *)
val _ = P.prefixSearch ("foo", t)       (* [("foo",1),("foobar",2),("foobaz",3)] *)
val _ = P.toList t                      (* sorted list of (key, value) pairs *)
```

To use a custom key type, implement `PATRICIA_KEY` and apply the `Patricia`
functor:

```sml
structure MyKey : PATRICIA_KEY = struct ... end
structure MyPatricia = Patricia(MyKey)
```

## `PATRICIA_KEY` requirements

| Value | Description |
|-------|-------------|
| `compare : t * t -> order` | Total order used for sorted output |
| `commonPrefix : t * t -> t` | Longest key that is a prefix of both arguments |
| `stripPrefix : t -> t -> t option` | Remove prefix; `NONE` if not a prefix |
| `isEmpty : t -> bool` | True for the empty / zero-length key |

## Operations

| Operation | Description |
|-----------|-------------|
| `empty` / `isEmpty` | Empty trie / emptiness test |
| `insert (key, value, t)` | Insert or overwrite |
| `lookup (key, t)` | Exact-match lookup |
| `delete (key, t)` | Remove a key |
| `longestPrefixMatch (key, t)` | Longest stored key that is a prefix of `key` |
| `prefixSearch (prefix, t)` | All stored keys that start with `prefix` |
| `toList t` | All entries, sorted by `Key.compare` |
| `fromList pairs` | Build from a list |
| `size t` | Number of stored entries |

## Building

```
make          # compile with MLton
make test     # compile + run tests
make test-poly # run tests with Poly/ML
make all-tests # both compilers
```

## Dependencies

None (pure SML, no external libraries).
