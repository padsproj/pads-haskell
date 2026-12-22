# Changelog for pads-haskell

## 0.2.0.0

* Builds with GHC 9.10 to 9.14. Older compilers are no longer supported.
* A list with a separator and a terminator now reports an error when the file
  ends before the terminator (#10). Before, such a list counted as complete.
  The elements read so far are still returned. This includes `terminator EOR`
  when the last line of a file has no newline; `EOR` on its own already
  reported that. If the end of the file is a proper end for your list, write
  `terminator EOF`.
* Such a list no longer goes on forever when a record ends before the
  separator or the terminator. It stops there with one error.
* The package no longer contains the large sample data files (#12). They are in
  the git repository.
* Documentation comments on all exported modules (#6).
* `th-lift` and `ghc-prim` are no longer needed.
* The test suites `gen` and `extended` now fail when a test in them fails, and
  the tests for binary data run as part of `examples`.

A program that imports all of `Language.Haskell.TH.Syntax` next to
`Language.Pads.Padsc` must hide one of the two `Bytes` types:
`import Language.Haskell.TH.Syntax hiding (Bytes)`.

## 0.1.0.0

April 6, 2018:

* Removed type signature generation on Pads Tuple types (missing `Data`
  instance).
* Use [MWC](https://github.com/bos/mwc-random) instead of
  [normaldistribution](https://github.com/bjornbm/normaldistribution) (more
  recent, appears to have more frequent support).
* Lower case source directories and consolidated example files.
* Cabal-build based on an hpack package.yaml file.

