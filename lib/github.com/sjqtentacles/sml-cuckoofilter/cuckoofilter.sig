(* cuckoofilter.sig

   A Cuckoo filter: a probabilistic approximate-set-membership structure,
   in the spirit of a Bloom filter but supporting deletion.

   Algorithm: B. Fan, D. G. Andersen, M. Kaminsky, M. D. Mitzenmacher,
   "Cuckoo Filter: Practically Better Than Bloom", CoNEXT 2014.
   https://www.cs.cmu.edu/~dga/papers/cuckoo-conext2014.pdf

   A table of `numBuckets` buckets, each holding up to `slotsPerBucket`
   short fingerprints of inserted items. Every item has two candidate
   buckets: i1 = hash(item) mod numBuckets, and
   i2 = i1 xor hash(fingerprint) mod numBuckets. Because xor is its own
   inverse, i1 can be recovered from i2 (and vice versa) using only the
   fingerprint -- so an existing occupant can be relocated to its alternate
   bucket ("kicked") using nothing but the fingerprint already stored in
   the table, without ever re-hashing the original item. Insertion tries
   both candidate buckets and, on collision, performs a bounded sequence of
   such kicks (cuckoo-hashing-style displacement) before giving up.

   `numBuckets` is rounded up internally to the next power of two, which
   the xor-based alternate-bucket trick requires to stay reversible.

   Pure and deterministic: no FFI, threads, clock, or randomness. The
   internal hash is a finalized FNV-1a (see cuckoofilter.sml), with `Word32.word`/
   `Word8.word` used explicitly throughout -- never the default `Word`
   type, which differs in width between MLton and Poly/ML. *)

signature CUCKOOFILTER =
sig
  type t

  (* numBuckets is rounded up to the next power of two; slotsPerBucket is
     used as given. Both must be >= 1, numBuckets at most 2^30, and the
     resulting table at most 2^31 - 1 slots (raises Fail otherwise). *)
  val empty : {numBuckets : int, slotsPerBucket : int} -> t

  (* SOME t' with the item added, or NONE if the filter is full and a
     bounded sequence of cuckoo displacements failed to find room (t is
     left unchanged in that case -- callers should keep using the original
     t). *)
  val insert : t -> string -> t option

  val member : t -> string -> bool

  (* No-op if the item (or an item with a colliding fingerprint in one of
     its two candidate buckets) was not present. *)
  val delete : t -> string -> t
end
