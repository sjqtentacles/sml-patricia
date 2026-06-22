(* patricia.sml
   
   Patricia trie (compressed radix tree) functor, plus a StringPatricia
   convenience structure for string keys.

   Representation
   --------------
   Each node is one of:
     Empty       - empty (sub)trie
     Leaf(k, v)  - a single stored entry; k is the FULL original key
     Branch(p, vopt, kids)
                 - p is the longest common prefix of ALL keys in this subtrie;
                   vopt = SOME v if p itself is a stored key;
                   kids is a sorted list of (child_prefix, child_subtrie) pairs.
                   Invariant: for any two kids (cp1,_) and (cp2,_),
                     commonPrefix(cp1,cp2) = p  (they diverge immediately after p).

   Because full keys are stored in Leaf nodes and in Branch.prefix, toList
   and all search operations reconstruct keys without extra bookkeeping. *)

functor Patricia(Key : PATRICIA_KEY) :> PATRICIA where type key = Key.t =
struct
  structure Key = Key
  type key = Key.t

  datatype 'v t
    = Empty
    | Leaf of key * 'v
    | Branch of key * 'v option * (key * 'v t) list

  val empty = Empty

  fun isEmpty Empty = true
    | isEmpty _     = false

  fun size Empty = 0
    | size (Leaf _) = 1
    | size (Branch (_, vopt, kids)) =
        (case vopt of SOME _ => 1 | NONE => 0) +
        List.foldl (fn ((_, c), acc) => acc + size c) 0 kids

  (* Compress trivial Branch nodes after modification. *)
  fun normalize (Branch (_, NONE, []))          = Empty
    | normalize (Branch (p, SOME v, []))        = Leaf (p, v)
    | normalize (Branch (_, NONE, [(_, child)])) = child
    | normalize t                               = t

  (* ------------------------------------------------------------------ lookup *)

  fun lookup (k, Empty) = NONE
    | lookup (k, Leaf (k', v)) =
        if Key.compare (k, k') = EQUAL then SOME v else NONE
    | lookup (k, Branch (p, vopt, kids)) =
        (case Key.stripPrefix p k of
           NONE        => NONE
         | SOME suffix =>
             if Key.isEmpty suffix then vopt
             else findKid (k, kids))

  and findKid (_, []) = NONE
    | findKid (k, (cp, child) :: rest) =
        (case Key.stripPrefix cp k of
           SOME _ => lookup (k, child)
         | NONE   => findKid (k, rest))

  (* ------------------------------------------------------------------ insert *)

  (* Insert (k, t) into a sorted kids list in the correct sorted position. *)
  fun insertSorted (k, t) []                   = [(k, t)]
    | insertSorted (k, t) ((k', t') :: rest) =
        case Key.compare (k, k') of
          LESS => (k, t) :: (k', t') :: rest
        | _    => (k', t') :: insertSorted (k, t) rest

  (* Create a Branch for two distinct keys k1, k2 sharing longest common
     prefix p.  Neither k1 nor k2 must equal p unless it is their common
     prefix. *)
  fun mergePair (p, k1, v1, k2, v2) =
    case (Key.compare (p, k1), Key.compare (p, k2)) of
      (EQUAL, _) =>
        (* k1 = p: k1 is a prefix of k2 *)
        Branch (p, SOME v1, [(k2, Leaf (k2, v2))])
    | (_, EQUAL) =>
        (* k2 = p: k2 is a prefix of k1 *)
        Branch (p, SOME v2, [(k1, Leaf (k1, v1))])
    | _ =>
        Branch (p, NONE,
          case Key.compare (k1, k2) of
            LESS => [(k1, Leaf (k1, v1)), (k2, Leaf (k2, v2))]
          | _    => [(k2, Leaf (k2, v2)), (k1, Leaf (k1, v1))])

  fun insert (k, v, t) =
    case t of
      Empty => Leaf (k, v)
    | Leaf (k', v') =>
        if Key.compare (k, k') = EQUAL then Leaf (k, v)
        else
          let val p = Key.commonPrefix (k, k')
          in mergePair (p, k, v, k', v') end
    | Branch (p, vopt, kids) =>
        let val cp = Key.commonPrefix (p, k)
        in
          if Key.compare (cp, p) = EQUAL then
            (* p is a prefix of k *)
            case Key.stripPrefix p k of
              NONE        => raise Fail "patricia: impossible (insert)"
            | SOME suffix =>
                if Key.isEmpty suffix then
                  Branch (p, SOME v, kids)
                else
                  Branch (p, vopt, insertIntoKids (k, v, p, kids))
          else
            (* cp is a proper prefix of p: new Branch above current node *)
            let val old = Branch (p, vopt, kids)
            in
              if Key.compare (cp, k) = EQUAL then
                (* k is a prefix of p: k becomes the new parent *)
                Branch (k, SOME v, [(p, old)])
              else
                (* Split at cp *)
                Branch (cp, NONE,
                  case Key.compare (k, p) of
                    LESS => [(k, Leaf (k, v)), (p, old)]
                  | _    => [(p, old), (k, Leaf (k, v))])
            end
        end

  and insertIntoKids (k, v, p, kids) =
    let
      fun go [] = (false, [])
        | go ((cp, child) :: rest) =
            let val inter = Key.commonPrefix (cp, k)
            in
              if Key.compare (inter, p) = EQUAL then
                (* inter = p: this kid shares no more than p with k, skip *)
                let val (found, rest') = go rest
                in (found, (cp, child) :: rest') end
              else
                (* inter > p: this is the uniquely matching kid *)
                let
                  val newEntry =
                    case (Key.stripPrefix cp k, Key.stripPrefix k cp) of
                      (SOME _, _) =>
                        (* cp is a prefix of k: recurse deeper *)
                        (cp, insert (k, v, child))
                    | (_, SOME _) =>
                        (* k is a prefix of cp: k becomes new parent of cp *)
                        (k, Branch (k, SOME v, [(cp, child)]))
                    | (NONE, NONE) =>
                        (* Neither is prefix of the other: split at inter *)
                        (inter, Branch (inter, NONE,
                          case Key.compare (k, cp) of
                            LESS => [(k, Leaf (k, v)), (cp, child)]
                          | _    => [(cp, child), (k, Leaf (k, v))]))
                in (true, newEntry :: rest) end
            end
      val (found, kids') = go kids
    in
      if found then kids'
      else insertSorted (k, Leaf (k, v)) kids
    end

  (* ------------------------------------------------------------------ delete *)

  fun delete (k, t) =
    case t of
      Empty => Empty
    | Leaf (k', _) =>
        if Key.compare (k, k') = EQUAL then Empty else t
    | Branch (p, vopt, kids) =>
        (case Key.stripPrefix p k of
           NONE        => t
         | SOME suffix =>
             if Key.isEmpty suffix then
               normalize (Branch (p, NONE, kids))
             else
               let
                 fun delFromKids [] = []
                   | delFromKids ((cp, child) :: rest) =
                       (case Key.stripPrefix cp k of
                          SOME _ =>
                            let val child' = delete (k, child)
                            in
                              if isEmpty child' then rest
                              else (cp, child') :: rest
                            end
                        | NONE =>
                            (cp, child) :: delFromKids rest)
               in
                 normalize (Branch (p, vopt, delFromKids kids))
               end)

  (* -------------------------------------------------------- longestPrefixMatch *)

  (* Find the longest stored key that is a prefix of the query key. *)
  fun longestPrefixMatch (k, t) =
    let
      fun go (Empty, best) = best
        | go (Leaf (k', v), best) =
            (case Key.stripPrefix k' k of
               SOME _ => SOME (k', v)   (* k' is a prefix of k *)
             | NONE   => best)
        | go (Branch (p, vopt, kids), best) =
            (case Key.stripPrefix p k of
               NONE    => best   (* p is not a prefix of k: no match here *)
             | SOME _  =>
                 let
                   val best' = case vopt of SOME v => SOME (p, v) | NONE => best
                   fun searchKids [] = best'
                     | searchKids ((cp, child) :: rest) =
                         (case Key.stripPrefix cp k of
                            SOME _ => go (child, best')   (* cp is prefix of k *)
                          | NONE   => searchKids rest)
                 in searchKids kids end)
    in go (t, NONE) end

  (* ------------------------------------------------------------ prefixSearch *)

  (* Collect all entries in a subtrie (sorted by Key.compare). *)
  fun collectAll (Empty, acc)           = acc
    | collectAll (Leaf (k, v), acc)     = (k, v) :: acc
    | collectAll (Branch (p, vopt, kids), acc) =
        let val acc' = List.foldl (fn ((_, c), a) => collectAll (c, a))
                           acc (List.rev kids)
        in case vopt of SOME v => (p, v) :: acc' | NONE => acc' end

  (* Return all entries whose key begins with `query` (i.e., query is a
     prefix of the stored key). Results are sorted by Key.compare. *)
  fun prefixSearch (query, t) =
    let
      fun search Empty = []
        | search (Leaf (k, v)) =
            (case Key.stripPrefix query k of
               SOME _ => [(k, v)]
             | NONE   => [])
        | search (Branch (p, vopt, kids)) =
            (case Key.stripPrefix query p of
               SOME _ =>
                 (* query is a prefix of p: every entry in this subtrie qualifies *)
                 collectAll (Branch (p, vopt, kids), [])
             | NONE =>
                 (case Key.stripPrefix p query of
                    NONE => []   (* no common prefix relationship: no match *)
                  | SOME _ =>
                      (* p is a strict prefix of query: descend *)
                      let
                        fun searchKids [] = []
                          | searchKids ((cp, child) :: rest) =
                              (case Key.stripPrefix query cp of
                                 SOME _ =>
                                   (* query is a prefix of cp: collect all *)
                                   collectAll (child, [])
                               | NONE =>
                                   (case Key.stripPrefix cp query of
                                      SOME _ => search child
                                    | NONE   => searchKids rest))
                      in searchKids kids end))
    in search t end

  (* ------------------------------------------------------------------ toList *)

  (* Return all entries sorted ascending by Key.compare. *)
  fun toList t =
    let
      fun collect (Empty, acc) = acc
        | collect (Leaf (k, v), acc) = (k, v) :: acc
        | collect (Branch (p, vopt, kids), acc) =
            let val acc' = List.foldl (fn ((_, c), a) => collect (c, a))
                               acc (List.rev kids)
            in case vopt of SOME v => (p, v) :: acc' | NONE => acc' end
    in collect (t, []) end

  fun fromList pairs =
    List.foldl (fn ((k, v), acc) => insert (k, v, acc)) empty pairs

end

(* -------------------------------------------------------------------- *)
(* StringKey: PATRICIA_KEY instance for standard strings.                *)
(* -------------------------------------------------------------------- *)

structure StringKey : PATRICIA_KEY =
struct
  type t = string

  val compare = String.compare

  fun commonPrefix (s1, s2) =
    let
      val n1 = String.size s1
      val n2 = String.size s2
      val lim = Int.min (n1, n2)
      fun go i =
        if i >= lim then i
        else if String.sub (s1, i) = String.sub (s2, i) then go (i + 1)
        else i
    in
      String.substring (s1, 0, go 0)
    end

  fun stripPrefix prefix s =
    let
      val pLen = String.size prefix
      val sLen = String.size s
    in
      if pLen > sLen then NONE
      else if String.substring (s, 0, pLen) = prefix
           then SOME (String.extract (s, pLen, NONE))
           else NONE
    end

  fun isEmpty s = s = ""
end

structure StringPatricia = Patricia(StringKey)
