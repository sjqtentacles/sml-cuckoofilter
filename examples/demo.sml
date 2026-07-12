(* demo.sml - build a small cuckoo filter, insert/query/delete a fixed set
   of strings, and print the results. Deterministic: identical output on
   every run and both compilers. *)

structure CF = Cuckoofilter

fun yn b = if b then "yes" else "no"

val fruits = ["apple", "banana", "cherry", "date", "elderberry"]
val strangers = ["mango", "papaya", "kiwi"]

val () = print "Cuckoo filter (16 buckets x 4 slots), inserting 5 fruits:\n"
val f0 = CF.empty { numBuckets = 16, slotsPerBucket = 4 }
val f1 =
  List.foldl
    (fn (x, t) =>
       case CF.insert t x of
         SOME t' => (print ("  insert " ^ x ^ " -> ok\n"); t')
       | NONE    => (print ("  insert " ^ x ^ " -> FULL\n"); t))
    f0 fruits

val () = print "\nMembership queries:\n"
val () =
  List.app
    (fn x => print ("  member \"" ^ x ^ "\" = " ^ yn (CF.member f1 x) ^ "\n"))
    (fruits @ strangers)

val () = print "\nDelete \"banana\", then re-query it and its neighbors:\n"
val f2 = CF.delete f1 "banana"
val () =
  List.app
    (fn x => print ("  member \"" ^ x ^ "\" = " ^ yn (CF.member f2 x) ^ "\n"))
    fruits
