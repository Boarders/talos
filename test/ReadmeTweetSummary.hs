{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}

-- | Verbatim 'TweetSummary' example from @README.md@ (kept in its own module so
-- its @retweet_count@ / @user@ fields do not collide with @Tweet@ in
-- "Main", allowing @decodeTweetStats@ to stay 100% verbatim with @README.md@).
module ReadmeTweetSummary
  ( TweetSummary(..)
  ) where

import Data.Int (Int64)
import Data.Talos
import Data.Text (Text)
import GHC.Generics (Generic, Generically(..))

data TweetSummary = TweetSummary
  { retweet_count :: !Int64
  , user          :: !(At "screen_name" Text)        -- descends into "user" -> "screen_name"
  , source        :: !(AtOpt "app" Text)             -- Nothing if absent or null
  , primaryTag    :: !(AtIndex 0 Text)               -- extracts element 0, skips the rest
  , region        :: !(AtPath '["geo", "country"] Text)
  } deriving stock (Show, Eq, Generic)
    deriving FromJson via (Generically TweetSummary)
