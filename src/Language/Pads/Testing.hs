{-# OPTIONS_HADDOCK prune, ignore-exports #-}
{-|
  Module      : Language.Pads.Testing
  Description : Pads testing utilities
  Copyright   : (c) 2011
                Kathleen Fisher <kathleen.fisher@gmail.com>
                John Launchbury <john.launchbury@gmail.com>
  License     : MIT
  Maintainer  : Karl Cronburg <karl@cs.tufts.edu>
  Stability   : experimental

-}
module Language.Pads.Testing (
    module Test.HUnit,
    mkTestCase,
    mkFileTestCase,
    mdToError,
    mdFileToError
  )
  where

import Language.Pads.Padsc
import Test.HUnit hiding (test)

-- | The result of 'parseS' with only the number of errors in place of the
-- metadata.
mdToError ((rep,md), residual) = (rep, getTotalErrors md, residual)
-- | A test that compares the result of 'parseS' with the expected value,
-- number of errors and remaining input.
mkTestCase s expected seen = TestCase(assertEqual s expected  (mdToError seen))

-- | The result of 'parseFile' with only the number of errors in place of the
-- metadata.
mdFileToError (rep,md) = (rep, getTotalErrors md)
-- | A test that compares the result of 'parseFile' with the expected value and
-- number of errors.
mkFileTestCase s expected seen = TestCase(assertEqual s expected (mdFileToError seen))

-- | The number of errors in the metadata.
getTotalErrors :: PadsMD md => md -> Int
getTotalErrors md = numErrors $ get_md_header md

