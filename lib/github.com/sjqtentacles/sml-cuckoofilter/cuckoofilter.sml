(* cuckoofilter.sml - Cuckoo filter (Fan, Andersen, Kaminsky, Mitzenmacher,
   "Cuckoo Filter: Practically Better Than Bloom", CoNEXT 2014).

   Hashing is FNV-1a (a few lines, dependency-free, deterministic) over the
   bytes of the input string. `Word32.word` and `Word8.word` are used
   explicitly throughout -- never the default `Word` type, which is 32-bit
   on MLton and 63-bit on Poly/ML and would make bucket-index/xor
   arithmetic diverge silently between the two compilers.

   A single 32-bit FNV-1a hash of the item is split into two independent
   -enough parts: the low bits (masked by numBuckets-1, since numBuckets is
   rounded up to a power of two) give the primary bucket index i1, and the
   top byte gives the fingerprint (forced non-zero, since 0 marks an empty
   slot). The alternate bucket is i1 xor (hash(fingerprint) mod
   numBuckets); xor being its own inverse is exactly what lets a kicked
   fingerprint be relocated using only the fingerprint, not the original
   item.

   The table is represented as a flat `Word8.word array` of length
   numBuckets * slotsPerBucket (0w0 = empty slot). `insert`/`delete` copy
   the table before mutating, so a filter value is never mutated out from
   under a caller still holding an older reference (this is what makes
   `insert` returning NONE on a full table leave the original filter
   value untouched). *)

structure Cuckoofilter :> CUCKOOFILTER =
struct

  type t =
    { numBuckets     : int          (* actual bucket count, power of two *)
    , slotsPerBucket : int
    , mask           : Word32.word  (* numBuckets - 1 *)
    , table          : Word8.word array
    }

  val maxKicks = 500

  (* ---- FNV-1a, 32-bit ---- *)
  val fnvOffsetBasis = 0wx811C9DC5 : Word32.word
  val fnvPrime       = 0wx01000193 : Word32.word

  fun fnv1a (s : string) : Word32.word =
    CharVector.foldl
      (fn (c, h) => Word32.* (Word32.xorb (h, Word32.fromInt (Char.ord c)), fnvPrime))
      fnvOffsetBasis s

  fun nextPow2 (n : int) : int =
    let fun go p = if p >= n then p else go (p * 2)
    in go 1 end

  fun empty { numBuckets : int, slotsPerBucket : int } : t =
    let
      val () =
        if numBuckets < 1 orelse slotsPerBucket < 1
        then raise Fail "Cuckoofilter.empty: numBuckets and slotsPerBucket must be >= 1"
        else ()
      val nb = nextPow2 numBuckets
    in
      { numBuckets = nb
      , slotsPerBucket = slotsPerBucket
      , mask = Word32.fromInt (nb - 1)
      , table = Array.array (nb * slotsPerBucket, 0w0 : Word8.word)
      }
    end

  (* split item's hash into (primary bucket index, fingerprint) *)
  fun indexAndFingerprint (item : string, mask : Word32.word) : int * Word8.word =
    let
      val h = fnv1a item
      val i1 = Word32.andb (h, mask)
      val topByte = Word32.andb (Word32.>> (h, 0w24), 0wxFF)
      val fp : Word8.word =
        if topByte = 0w0 then 0w1 else Word8.fromInt (Word32.toInt topByte)
    in (Word32.toInt i1, fp) end

  fun altIndex (bucket : int, fp : Word8.word, mask : Word32.word) : int =
    let
      val fpHash = fnv1a (String.str (Char.chr (Word8.toInt fp)))
      val d = Word32.andb (fpHash, mask)
    in Word32.toInt (Word32.xorb (Word32.fromInt bucket, d)) end

  fun copyTable (table : Word8.word array) : Word8.word array =
    Array.tabulate (Array.length table, fn i => Array.sub (table, i))

  (* find an empty slot in `bucket` and fill it with fp; true if one was found *)
  fun tryInsertInto (table : Word8.word array, slotsPerBucket : int,
                     bucket : int, fp : Word8.word) : bool =
    let
      fun go k =
        if k >= slotsPerBucket then false
        else
          let val idx = bucket * slotsPerBucket + k
          in
            if Array.sub (table, idx) = 0w0
            then (Array.update (table, idx, fp); true)
            else go (k + 1)
          end
    in go 0 end

  fun containsInBucket (table : Word8.word array, slotsPerBucket : int,
                        bucket : int, fp : Word8.word) : bool =
    let
      fun go k =
        k < slotsPerBucket
        andalso (Array.sub (table, bucket * slotsPerBucket + k) = fp orelse go (k + 1))
    in go 0 end

  fun removeFromBucket (table : Word8.word array, slotsPerBucket : int,
                        bucket : int, fp : Word8.word) : bool =
    let
      fun go k =
        if k >= slotsPerBucket then false
        else
          let val idx = bucket * slotsPerBucket + k
          in
            if Array.sub (table, idx) = fp
            then (Array.update (table, idx, 0w0); true)
            else go (k + 1)
          end
    in go 0 end

  fun insert (t : t) (item : string) : t option =
    let
      val { numBuckets, slotsPerBucket, mask, table } = t
      val table' = copyTable table
      val (i1, fp0) = indexAndFingerprint (item, mask)
      val i2 = altIndex (i1, fp0, mask)
      fun mk table'' =
        SOME { numBuckets = numBuckets, slotsPerBucket = slotsPerBucket
             , mask = mask, table = table'' }
    in
      if tryInsertInto (table', slotsPerBucket, i1, fp0) then mk table'
      else if tryInsertInto (table', slotsPerBucket, i2, fp0) then mk table'
      else
        let
          (* bounded random-walk displacement: evict a slot (deterministic
             choice -- the kick count modulo slotsPerBucket -- since this
             library has no randomness source), place the incoming
             fingerprint there, and try to re-home the evicted one. *)
          fun kick (bucket : int, fp : Word8.word, n : int) : bool =
            if n >= maxKicks then false
            else
              let
                val slot = n mod slotsPerBucket
                val idx = bucket * slotsPerBucket + slot
                val evicted = Array.sub (table', idx)
                val () = Array.update (table', idx, fp)
                val nextBucket = altIndex (bucket, evicted, mask)
              in
                if tryInsertInto (table', slotsPerBucket, nextBucket, evicted)
                then true
                else kick (nextBucket, evicted, n + 1)
              end
        in
          if kick (i1, fp0, 0) then mk table' else NONE
        end
    end

  fun member (t : t) (item : string) : bool =
    let
      val { slotsPerBucket, mask, table, ... } = t
      val (i1, fp) = indexAndFingerprint (item, mask)
      val i2 = altIndex (i1, fp, mask)
    in
      containsInBucket (table, slotsPerBucket, i1, fp)
      orelse containsInBucket (table, slotsPerBucket, i2, fp)
    end

  fun delete (t : t) (item : string) : t =
    let
      val { numBuckets, slotsPerBucket, mask, table } = t
      val table' = copyTable table
      val (i1, fp) = indexAndFingerprint (item, mask)
      val i2 = altIndex (i1, fp, mask)
      val _ =
        removeFromBucket (table', slotsPerBucket, i1, fp)
        orelse removeFromBucket (table', slotsPerBucket, i2, fp)
    in
      { numBuckets = numBuckets, slotsPerBucket = slotsPerBucket
      , mask = mask, table = table' }
    end

end
