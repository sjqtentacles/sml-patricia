(* Tests for sml-patricia.
   All tests use StringPatricia (string keys) and the Harness check functions. *)

structure PatriciaTests =
struct
  open Harness

  structure P = StringPatricia

  (* ---- helpers ---- *)

  fun keys t = List.map #1 (P.toList t)
  fun vals t = List.map #2 (P.toList t)

  fun fromPairs pairs = P.fromList pairs

  fun lookupOpt k t = P.lookup (k, t)

  fun isSome NONE = false | isSome (SOME _) = true

  fun getOpt (SOME x) = x
    | getOpt NONE = raise Fail "getOpt: NONE"

  fun run () =
    let

      (* ==================================================== *)
      val () = section "basic lookup"
      (* ==================================================== *)

      val t0 = P.empty
      val () = checkBool "empty isEmpty" (true, P.isEmpty t0)
      val () = checkInt "empty size" (0, P.size t0)

      val t1 = P.insert ("hello", 1, t0)
      val () = checkBool "single insert not empty" (false, P.isEmpty t1)
      val () = checkInt "single insert size" (1, P.size t1)
      val () = checkBool "lookup hit" (true, lookupOpt "hello" t1 = SOME 1)
      val () = checkBool "lookup miss" (true, lookupOpt "world" t1 = NONE)
      val () = checkBool "lookup empty key miss" (true, lookupOpt "" t1 = NONE)

      (* overwrite *)
      val t1b = P.insert ("hello", 99, t1)
      val () = checkBool "overwrite existing key" (true, lookupOpt "hello" t1b = SOME 99)
      val () = checkInt "overwrite size unchanged" (1, P.size t1b)

      (* ==================================================== *)
      val () = section "shared prefix inserts"
      (* ==================================================== *)

      val t2 = fromPairs [("foo", 1), ("foobar", 2), ("foobaz", 3)]
      val () = checkInt "3-key size" (3, P.size t2)
      val () = checkBool "foo lookup" (true, lookupOpt "foo" t2 = SOME 1)
      val () = checkBool "foobar lookup" (true, lookupOpt "foobar" t2 = SOME 2)
      val () = checkBool "foobaz lookup" (true, lookupOpt "foobaz" t2 = SOME 3)
      val () = checkBool "foob miss" (true, lookupOpt "foob" t2 = NONE)
      val () = checkBool "fo miss" (true, lookupOpt "fo" t2 = NONE)
      val () = checkBool "foobar2 miss" (true, lookupOpt "foobar2" t2 = NONE)

      (* ==================================================== *)
      val () = section "delete"
      (* ==================================================== *)

      val t3 = P.delete ("foobar", t2)
      val () = checkBool "deleted key gone" (true, lookupOpt "foobar" t3 = NONE)
      val () = checkBool "foo sibling intact" (true, lookupOpt "foo" t3 = SOME 1)
      val () = checkBool "foobaz sibling intact" (true, lookupOpt "foobaz" t3 = SOME 3)
      val () = checkInt "size after delete" (2, P.size t3)

      (* delete non-existent: no crash, trie unchanged *)
      val t3b = P.delete ("nothere", t2)
      val () = checkInt "delete nonexistent: size unchanged" (3, P.size t3b)
      val () = checkBool "delete nonexistent: foo intact" (true, lookupOpt "foo" t3b = SOME 1)

      (* delete the middle shared-prefix node *)
      val t4 = fromPairs [("foo", 10), ("foobar", 20), ("foobaz", 30)]
      val t4b = P.delete ("foo", t4)
      val () = checkBool "delete prefix key: foobar intact" (true, lookupOpt "foobar" t4b = SOME 20)
      val () = checkBool "delete prefix key: foobaz intact" (true, lookupOpt "foobaz" t4b = SOME 30)
      val () = checkBool "delete prefix key: foo gone" (true, lookupOpt "foo" t4b = NONE)
      val () = checkInt "size after prefix-key delete" (2, P.size t4b)

      (* ==================================================== *)
      val () = section "longestPrefixMatch"
      (* ==================================================== *)

      val rt = fromPairs [("192.168", 1), ("192.168.1", 2), ("10", 3)]

      val () = checkBool "lpm: exact match 192.168"
        (true, P.longestPrefixMatch ("192.168", rt) = SOME ("192.168", 1))

      val () = checkBool "lpm: 192.168.1.1 => 192.168.1"
        (true, P.longestPrefixMatch ("192.168.1.1", rt) = SOME ("192.168.1", 2))

      val () = checkBool "lpm: 10.0.0.1 => 10"
        (true, P.longestPrefixMatch ("10.0.0.1", rt) = SOME ("10", 3))

      val () = checkBool "lpm: 172.16.0.1 => NONE"
        (true, P.longestPrefixMatch ("172.16.0.1", rt) = NONE)

      val () = checkBool "lpm: empty query on non-empty => NONE"
        (true, P.longestPrefixMatch ("", rt) = NONE)

      (* ==================================================== *)
      val () = section "prefixSearch"
      (* ==================================================== *)

      val ps = fromPairs [("foo", 1), ("foobar", 2), ("foobaz", 3), ("bar", 4)]

      (* All keys starting with "foo" *)
      val fooMatches = P.prefixSearch ("foo", ps)
      val () = checkStringList "prefixSearch foo: keys"
        (["foo", "foobar", "foobaz"], List.map #1 fooMatches)

      (* All keys starting with "foob" *)
      val foobMatches = P.prefixSearch ("foob", ps)
      val () = checkStringList "prefixSearch foob: keys"
        (["foobar", "foobaz"], List.map #1 foobMatches)

      (* All keys starting with "bar" *)
      val barMatches = P.prefixSearch ("bar", ps)
      val () = checkStringList "prefixSearch bar: keys"
        (["bar"], List.map #1 barMatches)

      (* Prefix that matches nothing *)
      val () = checkBool "prefixSearch baz: empty"
        (true, null (P.prefixSearch ("baz", ps)))

      (* Prefix that is a prefix of all keys *)
      val () = checkBool "prefixSearch empty: all"
        (true, List.length (P.prefixSearch ("", ps)) = 4)

      (* ==================================================== *)
      val () = section "toList sorted"
      (* ==================================================== *)

      val mixed = fromPairs [("cherry", 3), ("apple", 1), ("banana", 2),
                             ("apricot", 4), ("blueberry", 5)]
      val sortedKeys = keys mixed
      val () = checkStringList "toList sorted"
        (["apple", "apricot", "banana", "blueberry", "cherry"], sortedKeys)

      (* Verify shared-prefix case is sorted *)
      val spKeys = keys t2
      val () = checkStringList "shared-prefix toList sorted"
        (["foo", "foobar", "foobaz"], spKeys)

      (* ==================================================== *)
      val () = section "fromList / roundtrip"
      (* ==================================================== *)

      val pairs = [("alpha", 1), ("beta", 2), ("gamma", 3), ("delta", 4)]
      val built = fromPairs pairs
      val listed = P.toList built
      val rebuilt = P.fromList listed
      val () = checkBool "roundtrip: toList then fromList gives same entries"
        (true, P.toList rebuilt = listed)

      val () = checkInt "roundtrip size" (4, P.size rebuilt)

      (* ==================================================== *)
      val () = section "edge cases"
      (* ==================================================== *)

      (* Empty string as key *)
      val te = P.insert ("", 0, P.empty)
      val () = checkBool "empty-string key insert" (true, P.lookup ("", te) = SOME 0)
      val () = checkBool "empty-string: other key miss" (true, P.lookup ("a", te) = NONE)

      (* Single character keys *)
      val tc = fromPairs [("a", 1), ("b", 2), ("c", 3)]
      val () = checkBool "single-char a" (true, P.lookup ("a", tc) = SOME 1)
      val () = checkBool "single-char b" (true, P.lookup ("b", tc) = SOME 2)
      val () = checkStringList "single-char toList"
        (["a", "b", "c"], keys tc)

      (* Key that is a prefix of an existing key, then vice versa *)
      val tp = P.insert ("hello", 1, P.empty)
      val tp = P.insert ("hell", 2, tp)
      val tp = P.insert ("he", 3, tp)
      val () = checkBool "nested prefix: he" (true, P.lookup ("he", tp) = SOME 3)
      val () = checkBool "nested prefix: hell" (true, P.lookup ("hell", tp) = SOME 2)
      val () = checkBool "nested prefix: hello" (true, P.lookup ("hello", tp) = SOME 1)
      val () = checkStringList "nested prefix toList" (["he","hell","hello"], keys tp)

      (* Delete then re-insert *)
      val td = P.delete ("hell", tp)
      val () = checkBool "after delete hell: he intact" (true, P.lookup ("he", td) = SOME 3)
      val () = checkBool "after delete hell: hello intact" (true, P.lookup ("hello", td) = SOME 1)
      val () = checkBool "after delete hell: hell gone" (true, P.lookup ("hell", td) = NONE)
      val td2 = P.insert ("hell", 22, td)
      val () = checkBool "re-insert hell" (true, P.lookup ("hell", td2) = SOME 22)

      (* ==================================================== *)
      val () = section "properties (sml-check)"
      (* ==================================================== *)

      (* small alphabet + short lengths so keys/prefixes actually overlap,
         keeping test cases small and fast. *)
      val genString = Check.resize 6 (Check.stringOf (Check.charRange (#"a", #"d")))
      val smallInt = Check.choose (~500, 500)
      val genKV = Check.tuple2 (genString, smallInt)
      val genList = Check.resize 15 (Check.listOf genKV)

      fun quote s = "\"" ^ s ^ "\""
      fun showPair (k, v) = "(" ^ quote k ^ "," ^ Int.toString v ^ ")"
      fun showPairList xs = "[" ^ String.concatWith "," (List.map showPair xs) ^ "]"

      fun dedupStr ks =
        List.foldr
          (fn (k, acc) => if List.exists (fn k' => k' = k) acc then acc else k :: acc)
          [] ks

      (* insert-then-lookup round trips. *)
      val () =
        Harness.check "prop: insert-then-lookup returns the inserted value"
          (case Check.quickCheck
                  (Check.forAll
                     (Check.tuple3 (genList, genString, smallInt))
                     (fn (xs, k, v) => showPairList xs ^ " k=" ^ quote k ^ " v=" ^ Int.toString v)
                     (fn (xs, k, v) =>
                        let val t = fromPairs xs
                            val t' = P.insert (k, v, t)
                        in P.lookup (k, t') = SOME v end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* delete-then-lookup returns NONE, whether or not the key was
         present. *)
      val () =
        Harness.check "prop: delete-then-lookup returns NONE"
          (case Check.quickCheck
                  (Check.forAll
                     (Check.tuple2 (genList, genString))
                     (fn (xs, k) => showPairList xs ^ " k=" ^ quote k)
                     (fn (xs, k) =>
                        let val t = fromPairs xs
                            val t' = P.delete (k, t)
                        in P.lookup (k, t') = NONE end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* prefixSearch agrees with a naive linear scan over the trie's own
         key set using String.isPrefix. *)
      val () =
        Harness.check "prop: prefixSearch matches a naive linear-scan reference"
          (case Check.quickCheck
                  (Check.forAll
                     (Check.tuple2 (genList, genString))
                     (fn (xs, p) => showPairList xs ^ " prefix=" ^ quote p)
                     (fn (xs, p) =>
                        let
                          val t = fromPairs xs
                          val allKeys = keys t
                          val naive = List.filter (fn k => String.isPrefix p k) allKeys
                          val actual = List.map #1 (P.prefixSearch (p, t))
                        in naive = actual end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* deleting an inserted key removes it and only it. *)
      val () =
        Harness.check "prop: delete removes exactly the deleted key"
          (case Check.quickCheck
                  (Check.forAll
                     (Check.tuple3 (genList, genString, smallInt))
                     (fn (xs, k, v) => showPairList xs ^ " k=" ^ quote k ^ " v=" ^ Int.toString v)
                     (fn (xs, k, v) =>
                        let
                          val t = fromPairs xs
                          val t1 = P.insert (k, v, t)
                          val t2 = P.delete (k, t1)
                          val othersUnchanged =
                            List.all
                              (fn (k2, _) => k2 = k orelse P.lookup (k2, t2) = P.lookup (k2, t1))
                              (P.toList t1)
                        in P.lookup (k, t2) = NONE andalso othersUnchanged end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* inserting a set of distinct keys yields a trie of exactly that
         size. *)
      val () =
        Harness.check "prop: size after inserting N distinct keys = N"
          (case Check.quickCheck
                  (Check.forAll genList showPairList
                     (fn xs =>
                        let val distinct = dedupStr (List.map #1 xs)
                            val t = fromPairs (List.map (fn k => (k, 0)) distinct)
                        in P.size t = List.length distinct end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)
    in () end
end
