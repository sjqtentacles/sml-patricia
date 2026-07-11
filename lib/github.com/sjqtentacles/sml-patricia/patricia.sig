(* patricia.sig

   A compressed radix (Patricia) trie as a purely functional, persistent
   key-value map, parameterised over a key type with prefix operations.

   The Key signature
   -----------------
   The functor is parameterised over a key type `t` equipped with:

     - `compare : t * t -> order`      - total order, used for sorted output
     - `commonPrefix : t * t -> t`     - the longest common prefix of two keys
     - `stripPrefix : t -> t -> t option`
                                        - remove a prefix from a key; returns
                                          NONE if the first argument is not a
                                          prefix of the second
     - `isProperPrefixOf : t * t -> bool` (optional; derivable)
     - `isEmpty : t -> bool`           - true for the empty prefix / zero key

   The Patricia trie
   -----------------
   A Patricia trie stores keys that share a common prefix once, branching only
   where keys differ. This makes it especially efficient for sets of strings
   (or other prefix-structured keys) with shared prefixes -- e.g. routing
   tables, IP prefixes, file paths.

   Operations
   ----------
     - `empty`, `isEmpty`
     - `insert : key * 'v * 'v t -> 'v t`
     - `lookup : key * 'v t -> 'v option`     (exact match)
     - `delete : key * 'v t -> 'v t`
     - `longestPrefixMatch : key * 'v t -> (key * 'v) option`
         the longest *stored* key that is a prefix of the query key
     - `prefixSearch : key * 'v t -> (key * 'v) list`
         all entries whose key begins with the query key (i.e. the query is
         a prefix of the stored key), sorted by `Key.compare`
     - `toList : 'v t -> (key * 'v) list`     (sorted by `Key.compare`)
     - `fromList : (key * 'v) list -> 'v t`

   All operations are persistent: updates return a new trie. *)

signature PATRICIA_KEY =
sig
  type t

  (* Total order on keys. Used for `toList` sorted output and tie-breaking. *)
  val compare : t * t -> order

  (* The longest key that is a prefix of BOTH arguments. For two keys with no
     common prefix, this is the empty key. *)
  val commonPrefix : t * t -> t

  (* `stripPrefix p k`: if `p` is a prefix of `k`, return `k` with `p` removed
     (the suffix). Otherwise return NONE. *)
  val stripPrefix : t -> t -> t option

  (* True for the empty / zero-length key. Used to detect leaf conditions. *)
  val isEmpty : t -> bool
end

signature PATRICIA =
sig
  structure Key : PATRICIA_KEY
  type key = Key.t
  type 'v t

  val empty     : 'v t
  val isEmpty   : 'v t -> bool

  val insert    : key * 'v * 'v t -> 'v t
  val lookup    : key * 'v t -> 'v option
  val delete    : key * 'v t -> 'v t

  (* The longest *stored* key that is a prefix of the query (or NONE). *)
  val longestPrefixMatch : key * 'v t -> (key * 'v) option

  (* All entries whose key begins with the query (i.e. the query is a
     prefix of the stored key), sorted by Key.compare. *)
  val prefixSearch : key * 'v t -> (key * 'v) list

  val toList   : 'v t -> (key * 'v) list
  val fromList : (key * 'v) list -> 'v t

  val size     : 'v t -> int
end
