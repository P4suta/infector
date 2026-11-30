module Infector.Core.LiftedAction (lifted) where

import Control.Monad.IO.Class (MonadIO, liftIO)

lifted :: (MonadIO m) => IO a -> m a
lifted = liftIO
