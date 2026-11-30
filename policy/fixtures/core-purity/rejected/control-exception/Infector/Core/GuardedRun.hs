module Infector.Core.GuardedRun (attempt) where

import Control.Exception (SomeException, try)

attempt :: IO a -> IO (Either SomeException a)
attempt = try
