{-# LANGUAGE OverloadedStrings #-}

-- | @QualifiedDo@ syntax for zero-overhead JSON object and array encoding built
-- directly on the comma-interspersing 'Fields' and 'Elems' monoids from
-- 'Data.Talos.Encode'.
--
-- Because statement sequencing uses @(@'>>'@) = (@'<>'@)@, there is no 'Monad'
-- or @Writer@ overhead, and 'Fields' vs 'Elems' statically prevents mixing
-- object key-value pairs inside arrays or bare items inside objects:
--
-- @
-- {-\# LANGUAGE BlockArguments \#-}
-- {-\# LANGUAGE OverloadedStrings \#-}
-- {-\# LANGUAGE QualifiedDo \#-}
--
-- import Data.Talos.Encode (ToJson(..), (.=))
-- import qualified Data.Talos.Encode.Do as J
--
-- instance ToJson User where
--   toEncoding u = J.object J.do
--     "id"          .= userId u
--     "screen_name" .= userName u
--     J.omitNothing "bio" (userBio u)
--
-- encodeMixed :: Int -> Text -> Bool -> Encoding
-- encodeMixed n label ok = J.array J.do
--   J.item n
--   J.item label
--   J.item ok
-- @
module Data.Talos.Encode.Do
  ( -- * QualifiedDo sequencing
    (>>)
    -- * JSON object & array constructors
  , Fields
  , Elems
  , object
  , array
  , (.=)
  , fieldE
  , omitNothing
  , item
  , itemE
  , whenF
  ) where

import Data.Talos.Encode
  ( Elems, Fields, (.=), array, fieldE, item, itemE, object, omitNothing )
import Prelude hiding ((>>))

-- $setup
-- >>> :set -XBlockArguments -XOverloadedStrings -XQualifiedDo
-- >>> import Data.Talos.Encode (encode, (.=))
-- >>> import qualified Data.Talos.Encode.Do as J
-- >>> import Data.Text (Text)

-- | Sequence two 'Fields' or two 'Elems' statements inside a @QualifiedDo@
-- block by interleaving commas via 'Semigroup' ('<>').
--
-- >>> :{
-- encode $ J.object J.do
--   "address" .= ("Ash Tree Lane" :: Text)
--   "hallway_minutes" .= (5.5 :: Double)
--   J.whenF False ("minotaur" .= True)
--   J.omitNothing "author" (Just ("Zampano" :: Text))
-- :}
-- "{\"address\":\"Ash Tree Lane\",\"hallway_minutes\":5.5,\"author\":\"Zampano\"}"
{-# INLINE (>>) #-}
(>>) :: Semigroup m => m -> m -> m
(>>) = (<>)

-- | Conditionally emit 'Fields' or 'Elems' inside a @QualifiedDo@ block.
--
-- >>> :{
-- encode $ J.array J.do
--   J.item ("cherry pie" :: Text)
--   J.whenF True (J.item ("coffee" :: Text))
--   J.item (315 :: Int)
-- :}
-- "[\"cherry pie\",\"coffee\",315]"
{-# INLINE whenF #-}
whenF :: Monoid m => Bool -> m -> m
whenF True  m = m
whenF False _ = mempty
