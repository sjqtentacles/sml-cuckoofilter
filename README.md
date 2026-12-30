# sml-cuckoofilter

[![CI](https://github.com/sjqtentacles/sml-cuckoofilter/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-cuckoofilter/actions/workflows/ci.yml)

A **Cuckoo filter** — a probabilistic approximate-set-membership structure,
in the spirit of a Bloom filter but supporting **deletion** — in pure
Standard ML.

No dependencies, no FFI, no threads, no clock, no randomness: the same
inputs always produce the same outputs under **MLton** and **Poly/ML**.

## How it works

Algorithm: B. Fan, D. G. Andersen, M. Kaminsky, M. D. Mitzenmacher,
["Cuckoo Filter: Practically Better Than Bloom"](https://www.cs.cmu.edu/~dga/papers/cuckoo-conext2014.pdf),
CoNEXT 2014.

A table of `numBuckets` buckets (rounded up to the next power of two),
each holding up to `slotsPerBucket` short **fingerprints** of inserted
items. Every item has two candidate buckets:

```
i1 = hash(item) mod numBuckets
i2 = i1 xor (hash(fingerprint) mod numBuckets)
```

Because xor is its own inverse, `i1` can be recovered from `i2` (and vice
versa) using *only* the fingerprint — so an existing occupant can be
relocated to its alternate bucket ("kicked") using nothing but the
fingerprint already sitting in the table, without ever re-hashing the
original item. `insert` tries both candidate buckets and, on collision,
performs a bounded sequence of such kicks (cuckoo-hashing-style
displacement) before giving up and reporting the filter full.

Hashing is FNV-1a over the input bytes, passed through the MurmurHash3
32-bit finalizer so that every input bit affects every output bit, then split into a bucket index (low
bits) and a fingerprint (top byte, forced non-zero — `0` marks an empty
slot). `Word32.word`/`Word8.word` are used explicitly throughout, never
the default `Word` type, which is 32-bit on MLton and 63-bit on Poly/ML.

## API

```sml
signature CUCKOOFILTER = sig
  type t
  val empty  : {numBuckets : int, slotsPerBucket : int} -> t
  val insert : t -> string -> t option  (* NONE if full: bounded displacement failed *)
  val member : t -> string -> bool
  val delete : t -> string -> t         (* no-op if the item wasn't present *)
end
```

`insert`/`delete` never mutate their argument: on `NONE`, the original
filter value is untouched and still usable.

## Example

```sml
val f0 = Cuckoofilter.empty { numBuckets = 16, slotsPerBucket = 4 }
val SOME f1 = Cuckoofilter.insert f0 "apple"
val true    = Cuckoofilter.member f1 "apple"
val false   = Cuckoofilter.member f1 "mango"
val f2      = Cuckoofilter.delete f1 "apple"
val false   = Cuckoofilter.member f2 "apple"
```

Running [`examples/demo.sml`](examples/demo.sml) with `make example` prints:

```
Cuckoo filter (16 buckets x 4 slots), inserting 5 fruits:
  insert apple -> ok
  insert banana -> ok
  insert cherry -> ok
  insert date -> ok
  insert elderberry -> ok

Membership queries:
  member "apple" = yes
  member "banana" = yes
  member "cherry" = yes
  member "date" = yes
  member "elderberry" = yes
  member "mango" = no
  member "papaya" = no
  member "kiwi" = no

Delete "banana", then re-query it and its neighbors:
  member "apple" = yes
  member "banana" = no
  member "cherry" = yes
  member "date" = yes
  member "elderberry" = yes
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both, plus the byte-identical gate
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-cuckoofilter
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-cuckoofilter/cuckoofilter.mlb`
from your own `.mlb` (MLton / MLKit), or feed `sources.mlb` to
`tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                       smlpkg manifest
Makefile                                      MLton + Poly/ML targets
.github/workflows/ci.yml                      CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-cuckoofilter/
  cuckoofilter.sig    CUCKOOFILTER signature
  cuckoofilter.sml    FNV-1a hash, bucket table, insert/member/delete
  sources.mlb         ordered source list
  cuckoofilter.mlb    public basis
examples/
  demo.sml            insert / query / delete walkthrough
test/
  harness.sml         shared assertion harness
  test.sml            structural, false-positive-rate, and deletion checks (29 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

29 deterministic checks, in the absence of any official known-answer
vectors for a probabilistic filter over a non-cryptographic hash:

- **Structural (no false negatives)**: every item where `insert` returns
  `SOME` is immediately a member, checked across 100-150-item batches both
  in bulk and incrementally after each single insert.
- **False-positive rate**: a 1024-bucket x 4-slot table (4096 slots) with
  200 inserted items (~5% load) is queried with 1000 known-absent items;
  the measured rate is asserted `<= 15%`, a generous bound around the
  ~3% cuckoo-filter theory predicts at this load
  (`2 * slotsPerBucket / 2^fingerprintBits`).
- **Deletion**: one hard delete-then-member check (collision at this load
  is exceedingly unlikely), plus a statistical check that deleting *all*
  inserted items drops the false-positive rate back to the same generous
  baseline as above — a single post-delete false positive is expected
  behavior for a cuckoo filter, not a bug, so it is never hard-asserted.
- Persistence (`insert`/`delete` never mutate their argument), a tiny
  2-slot filter that is driven to `NONE` (full) without corrupting itself,
  determinism across independently built filters, and non-power-of-two
  `numBuckets` requests.
- **Load and hash quality**: tables with 2-slot and 4-slot buckets fill past
  75% and 90% before the first `NONE`, and a full table's false-positive
  rate stays near 3% on several key families.
- Sizes too large to build raise `Fail` on both compilers.

Run `make all-tests` to verify identical output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
