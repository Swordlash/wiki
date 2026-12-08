-- | How many cases this suite's properties run on each backend.
--
-- This is a copy of wiki-core's @Test.Cases@ (wiki-core/test/Test/Cases.hs),
-- with the part this suite uses: 'wasmCases'. A test suite cannot import a
-- module of another package's test suite: cabal gives another package a
-- package's libraries only. A change to the rule there is made here too.
--
-- The suite runs twice in CI: natively in the native jobs, and compiled to
-- wasm under Node in the wasm job. The code under test is pure, so the two
-- runs differ by the compiler and by what CPP gives each backend, not by
-- the inputs. A mistake only the wasm build makes (an 'Int' of 32 bits, a
-- branch of CPP) shows on most inputs, not on a rare one. So the native run
-- is where the inputs are searched, at the full count, and the wasm run
-- checks that the wasm build agrees, at a quarter of it ('wasmCases').
module Test.Cases (wasmCases) where

import Protolude
import Test.Hspec (SpecWith)
import Test.Hspec.QuickCheck (modifyMaxSuccess)

-- | Whether this is the wasm build of the suite.
onWasm :: Bool
#if defined(wasm32_HOST_ARCH)
onWasm = True
#else
onWasm = False
#endif

-- | The suite with its properties' count cut to a quarter on wasm, at
-- least one case each, and unchanged natively. Applied once, to the whole
-- suite, in its main.
-- A property given its own count ('modifyMaxSuccess' on the property
-- itself) keeps that count on both backends: that setting is applied
-- after this one.
wasmCases :: SpecWith a -> SpecWith a
wasmCases
  | onWasm = modifyMaxSuccess (\n -> max 1 (n `div` 4))
  | otherwise = identity
