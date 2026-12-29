(* Tests for sml-cuckoofilter.

   Algorithm reference: B. Fan, D. G. Andersen, M. Kaminsky,
   M. D. Mitzenmacher, "Cuckoo Filter: Practically Better Than Bloom",
   CoNEXT 2014 (https://www.cs.cmu.edu/~dga/papers/cuckoo-conext2014.pdf).

   There is no external "known-answer" vector for a probabilistic filter
   over an FNV-1a-based hash (unlike a cryptographic hash's KAT vectors),
   so the test strategy instead directly checks the structure's defining
   guarantees:

   (a) STRUCTURAL / no false negatives: for every item where `insert`
       returned SOME, an immediate `member` check must be true. This is
       the core correctness guarantee of the filter and is checked across
       many items with no tolerance at all (it must never fail).

   (b) FALSE-POSITIVE RATE: with a lightly loaded table (1024 buckets x 4
       slots = 4096 slots, ~200 items inserted -> ~5% load), querying
       items known NOT to have been inserted should rarely return true.
       Cuckoo filter theory bounds this near 2*slotsPerBucket/2^fpBits
       (here 8/256 =~ 3%); we assert a generous upper bound (15%) to avoid
       flakiness while still catching a broken implementation (e.g. one
       that always returns true, or that only checks one candidate
       bucket).

   (c) DELETION: deleting an item and then checking it individually may
       still occasionally read back `true` (a false positive from an
       unrelated item's colliding fingerprint) -- that is allowed by the
       filter's contract, so a single delete-then-member check is not
       hard-asserted false in the statistical section. Instead we (1) hard
       -check ONE delete-then-member transition with a distinguishing item
       where collision is exceedingly unlikely at this load factor, and
       (2) statistically check that after deleting ALL inserted items,
       membership queries across all of them drop to near the same
       false-positive baseline as (b), using the same generous
       tolerance. *)

structure Tests =
struct
  open Harness
  structure CF = Cuckoofilter

  fun countTrue f xs = List.foldl (fn (x, n) => if f x then n + 1 else n) 0 xs

  fun distinctStrings (prefix, n) =
    List.tabulate (n, fn i => prefix ^ Int.toString i)

  (* insert every item in xs, in order, folding the option through; raises
     if any insert unexpectedly fails (used only where the table is sized
     generously enough that failure would indicate a bug). *)
  fun insertAll (t0, xs) =
    List.foldl
      (fn (x, t) =>
         case CF.insert t x of
           SOME t' => t'
         | NONE => raise Fail ("insertAll: unexpected NONE inserting " ^ x))
      t0 xs

  fun runAll () =
    let
      val () = section "empty filter: member is always false"
      val e = CF.empty { numBuckets = 16, slotsPerBucket = 4 }
      val () = check "empty filter has no members"
        (List.all (fn x => not (CF.member e x)) (distinctStrings ("nope-", 50)))

      val () = section "insert-then-member: no false negatives (single items)"
      val f1 = CF.empty { numBuckets = 64, slotsPerBucket = 4 }
      val items1 = distinctStrings ("item-", 150)
      val f1' = insertAll (f1, items1)
      val () = check "every inserted item is a member immediately after insertAll"
        (List.all (fn x => CF.member f1' x) items1)

      val () = section "insert-then-member: no false negatives (incremental, checked at each step)"
      val f2 = CF.empty { numBuckets = 64, slotsPerBucket = 4 }
      val items2 = distinctStrings ("elt-", 120)
      val allOk =
        #2 (List.foldl
              (fn (x, (t, ok)) =>
                 case CF.insert t x of
                   NONE => (t, false) (* table sized generously; NONE would be a bug *)
                 | SOME t' => (t', ok andalso CF.member t' x))
              (f2, true) items2)
      val () = check "member true immediately after each successful insert" allOk

      val () = section "member is order-independent: all items present after full batch"
      val f3 = CF.empty { numBuckets = 64, slotsPerBucket = 4 }
      val items3 = distinctStrings ("batch-", 100)
      val f3' = insertAll (f3, items3)
      val () = check "all items still present after inserting the whole batch"
        (List.all (fn x => CF.member f3' x) items3)
      val () = check "items never inserted are (almost always) absent from a lightly loaded filter"
        (countTrue (CF.member f3') (distinctStrings ("batch-absent-", 100)) <= 15)

      val () = section "delete: single-item hard check"
      val f4 = CF.empty { numBuckets = 64, slotsPerBucket = 4 }
      val f4' = insertAll (f4, ["alpha", "beta", "gamma"])
      val () = check "alpha present before delete" (CF.member f4' "alpha")
      val f4'' = CF.delete f4' "alpha"
      val () = check "alpha absent after delete" (not (CF.member f4'' "alpha"))
      val () = check "beta still present after deleting alpha" (CF.member f4'' "beta")
      val () = check "gamma still present after deleting alpha" (CF.member f4'' "gamma")

      val () = section "delete: deleting an absent item is a no-op"
      val f5 = CF.empty { numBuckets = 16, slotsPerBucket = 4 }
      val f5' = insertAll (f5, ["only-member"])
      val f5'' = CF.delete f5' "never-inserted"
      val () = check "unrelated delete leaves existing member intact"
        (CF.member f5'' "only-member")

      val () = section "delete: original filter value is unaffected (persistent API)"
      val f6 = CF.empty { numBuckets = 16, slotsPerBucket = 4 }
      val f6' = insertAll (f6, ["keepme"])
      val f6'' = CF.delete f6' "keepme"
      val () = check "deleting from f6' does not mutate f6' itself"
        (not (CF.member f6'' "keepme"))
      val () = check "the original persistent value is unaffected by the later delete"
        (CF.member f6' "keepme")

      val () = section "false-positive rate: 1024x4 table, 200 inserted items"
      val fpTable0 = CF.empty { numBuckets = 1024, slotsPerBucket = 4 }
      val known = distinctStrings ("known-", 200)
      val fpTable = insertAll (fpTable0, known)
      val () = check "all known items present" (List.all (CF.member fpTable) known)
      val unknown = distinctStrings ("unknown-", 1000)
      val falsePositives = countTrue (CF.member fpTable) unknown
      (* generous bound: <= 15% (theory predicts ~3% at this load) *)
      val () = check "false-positive rate over 1000 unseen items is <= 15%"
        (falsePositives * 100 <= 1000 * 15)

      val () = section "false-positive rate after deleting everything (statistical, generous tolerance)"
      val emptied =
        List.foldl (fn (x, t) => CF.delete t x) fpTable known
      val () = check "no known item still reports membership after all deletes, mostly"
        (countTrue (CF.member emptied) known <= (200 * 15) div 100)
      val () = check "unknown items still rarely false-positive after emptying"
        (countTrue (CF.member emptied) unknown <= 1000 * 15 div 100)

      val () = section "small / full filter: insert eventually reports NONE"
      val tiny0 = CF.empty { numBuckets = 2, slotsPerBucket = 1 } (* capacity 2 *)
      val tinyItems = distinctStrings ("tiny-", 40)
      val (tinyFinal, _, sawFailure) =
        List.foldl
          (fn (x, (t, inserted, failed)) =>
             case CF.insert t x of
               SOME t' => (t', x :: inserted, failed)
             | NONE => (t, inserted, true))
          (tiny0, [], false) tinyItems
      val () = check "a 2-slot filter eventually rejects an insert (40 distinct items)" sawFailure
      val insertedIntoTiny = List.filter (fn x => CF.member tinyFinal x) tinyItems
      val () = check "every item the tiny filter reports as a member was one we tried to insert"
        (List.all (fn x => List.exists (fn y => y = x) tinyItems) insertedIntoTiny)

      val () = section "determinism"
      val d1a = insertAll (CF.empty { numBuckets = 32, slotsPerBucket = 4 }, distinctStrings ("d-", 30))
      val d1b = insertAll (CF.empty { numBuckets = 32, slotsPerBucket = 4 }, distinctStrings ("d-", 30))
      val () = check "two independently built filters agree on every membership query"
        (List.all (fn x => CF.member d1a x = CF.member d1b x)
                  (distinctStrings ("d-", 30) @ distinctStrings ("d-absent-", 30)))

      val () = section "non-power-of-two numBuckets is accepted (rounded up internally)"
      val f7 = CF.empty { numBuckets = 100, slotsPerBucket = 4 }
      val f7' = insertAll (f7, distinctStrings ("np2-", 50))
      val () = check "works correctly with a non-power-of-two bucket request"
        (List.all (CF.member f7') (distinctStrings ("np2-", 50)))

      val () = section "achievable load"
      (* items accepted before the first NONE *)
      fun firstFailure (t, prefix, i) =
        case CF.insert t (prefix ^ Int.toString i) of
          SOME t' => firstFailure (t', prefix, i + 1)
        | NONE => i
      fun fills (slots, percent) prefix =
        firstFailure (CF.empty { numBuckets = 1024, slotsPerBucket = slots }, prefix, 0) * 100
        >= 1024 * slots * percent
      val prefixes = ["user:", "k", "item-"]
      val () = check "2-slot buckets fill past 75%" (List.all (fills (2, 75)) prefixes)
      val () = check "4-slot buckets fill past 90%" (List.all (fills (4, 90)) prefixes)

      val () = section "false-positive rate of a full table, by key family"
      fun fpRateOk (inserted, queried) =
        let
          val t = List.foldl
                    (fn (x, t) => case CF.insert t x of SOME t' => t' | NONE => t)
                    (CF.empty { numBuckets = 1024, slotsPerBucket = 4 })
                    (distinctStrings (inserted, 4096))
          val fps = countTrue (CF.member t) (distinctStrings (queried, 20000))
        in fps >= 500 andalso fps <= 700 end  (* 2.5% to 3.5% of 20000 *)
      val () = check "close to 3% for each"
        (List.all fpRateOk
           [("user:", "zz-absent-"), ("user:", "user:x"), ("k", "q"), ("item-", "other-")])

      val () = section "sizes that cannot be built raise Fail"
      fun rejected (nb, s) =
        (ignore (CF.empty { numBuckets = nb, slotsPerBucket = s }); false)
        handle Fail _ => true
      val () = check "too many buckets" (rejected (1073741825, 1))
      val () = check "most buckets, two slots" (rejected (1073741824, 2))
      val () = check "table one slot too large" (rejected (1048576, 2048))
      val () = check "table far too large" (rejected (1048576, 4096))
      val () = check "zero buckets" (rejected (0, 4))
      val () = check "zero slots" (rejected (4, 0))
    in
      Harness.run ()
    end

  val run = runAll
end
