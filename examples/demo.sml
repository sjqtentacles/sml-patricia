(* demo.sml - builds a Patricia trie of filesystem-style paths with
   StringPatricia and exercises insert/lookup/delete, longest-prefix match,
   and prefix (subtree) search. Deterministic: identical output on every run
   and both compilers. *)

structure P = StringPatricia

fun showEntry (k, v) = "\"" ^ k ^ "\" -> " ^ Int.toString v

fun showOpt NONE = "NONE"
  | showOpt (SOME e) = "SOME " ^ showEntry e

fun showLookup NONE = "NONE"
  | showLookup (SOME v) = "SOME " ^ Int.toString v

val () = print "sml-patricia demo\n"
val () = print "==================\n\n"

val t0 =
    P.fromList
      [ ("/etc", 1)
      , ("/etc/hosts", 2)
      , ("/usr", 3)
      , ("/usr/bin", 4)
      , ("/usr/local/bin", 5)
      , ("/usr/local/lib", 6)
      ]

val () = print ("size after fromList = " ^ Int.toString (P.size t0) ^ "\n")
val () = print "sorted entries (toList):\n"
val () = List.app (fn e => print ("  " ^ showEntry e ^ "\n")) (P.toList t0)

val () = print "\nlookups:\n"
val () =
    List.app
      (fn k => print ("  lookup \"" ^ k ^ "\" = " ^ showLookup (P.lookup (k, t0)) ^ "\n"))
      ["/usr/bin", "/usr/local", "/var"]

val () = print "\nlongestPrefixMatch (longest stored key that is a prefix of the query):\n"
val () =
    List.app
      (fn k =>
          print ("  longestPrefixMatch \"" ^ k ^ "\" = "
                 ^ showOpt (P.longestPrefixMatch (k, t0)) ^ "\n"))
      ["/usr/local/bin/gcc", "/etc/hosts.d/x", "/opt/app"]

val () = print "\nprefixSearch (all stored keys starting with the query, subtree listing):\n"
val () =
    List.app
      (fn q =>
          let val () = print ("  prefixSearch \"" ^ q ^ "\":\n")
          in List.app (fn e => print ("    " ^ showEntry e ^ "\n")) (P.prefixSearch (q, t0)) end)
      ["/usr", "/usr/local"]

val t1 = P.delete ("/usr/bin", t0)
val () = print "\nafter delete \"/usr/bin\":\n"
val () = print ("  size = " ^ Int.toString (P.size t1) ^ "\n")
val () = print ("  lookup \"/usr/bin\" = " ^ showLookup (P.lookup ("/usr/bin", t1)) ^ "\n")
val () = print ("  lookup \"/usr\"     = " ^ showLookup (P.lookup ("/usr", t1)) ^ "\n")
