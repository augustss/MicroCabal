# MicroCabal
This repository contains a reimplementation of a subset of Cabal.

Why a reimplementation?  Because Cabal is not a Haskell tool, it is a ghc tool.
A Haskell tool should be compilable by an implementation of Haskell2010,
which Cabal is definitely not.

The implementation assumes a Unix-like system with commands like `wget` and `tar`.

To get a consistent set of packages MicroCabal uses Stackage to find compatible packages. So in a sense, MicroCabal is more like a MicroStackage. 


## Flags
Cabal flags are set with `-fFLAG` and `-f-FLAG`.
A flag that is not set on the command line gets its `default:` value.
As with Cabal, if that leaves some `build-depends` package unavailable,
flags that are not `manual: True` are negated to find an assignment where all dependencies are available.
A package counts as available if it is installed, or, with `-r`, if it is in the package list.
Version ranges are not considered.
