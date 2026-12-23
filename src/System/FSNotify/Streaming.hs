{-# LANGUAGE CPP #-}

-- | A streaming wrapper around System.FSNotify.

module System.FSNotify.Streaming
  ( System.FSNotify.Streaming.watchTree
  , debounce
    -- * Re-exports
  , Event(..)
  , WatchManager
  , WatchConfig(..)
#if !MIN_VERSION_fsnotify(0,4,0)
  , Debounce(..)
#endif
  , defaultConfig
  ) where

import Control.Concurrent.Chan
import Control.Exception (bracket)
import Control.Monad
import Control.Monad.Managed
import Data.Time.Clock (NominalDiffTime, diffUTCTime)
import Streaming
import Streaming.Prelude (yield)
import qualified Streaming.Prelude as S
import System.FSNotify

watchTree
  :: WatchConfig -> FilePath -> (Event -> Bool) -> Stream (Of Event) Managed a
watchTree config path predicate = do
  chan <- liftIO newChan

  manager <- lift (managed (withManagerConf config))

  lift (managed_ (withTreeChan manager path predicate chan))

  forever (liftIO (readChan chan) >>= yield)

withTreeChan
  :: WatchManager -> FilePath -> ActionPredicate -> EventChannel -> IO a -> IO a
withTreeChan manager path predicate chan act =
  bracket
    (watchTreeChan manager path predicate chan)
    id
    (\_ -> act)

-- | Drop each event that has the same path as the event before it and
-- happened less than the given time after it, as fsnotify < 0.4 did.
debounce
  :: Monad m => NominalDiffTime -> Stream (Of Event) m r -> Stream (Of Event) m r
debounce epsilon = loop Nothing
 where
  loop previous stream = lift (S.next stream) >>= \case
    Left r -> pure r
    Right (event, rest) -> do
      unless (maybe False (bounce event) previous) (yield event)
      loop (Just event) rest

  bounce e2 e1 =
    eventPath e1 == eventPath e2 && abs (diffUTCTime (eventTime e2) (eventTime e1)) < epsilon
