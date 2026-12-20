-----------------------------------------------------------------------------
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}
-----------------------------------------------------------------------------
-- | Edge Functions: call one, with the user's session, and decode its
-- answer.
--
-- @
-- -- supabase.functions.invoke('hello', { body: { name: 'miso' } })
-- invoke "hello" (object [ "name" .= ("miso" :: MisoString) ]) Greeted Failed
-- @
--
-- A function that answers with an error status is an error whose
-- 'errStatus' is that status, and whose 'errDetails' is what it answered.
-----------------------------------------------------------------------------
module Supabase.Miso.Edge
  ( -- * Functions
    invoke
  , invokeWith
    -- * Types
  , InvokeOptions (..)
  , defaultInvokeOptions
  ) where
-----------------------------------------------------------------------------
import           Data.Foldable (forM_)
-----------------------------------------------------------------------------
import           Miso (Effect)
import           Miso.DSL
import           Miso.JSON
import           Miso.String (MisoString)
-----------------------------------------------------------------------------
import           Supabase.Miso.Core
-----------------------------------------------------------------------------
data InvokeOptions
  = InvokeOptions
  { ivBody :: Maybe Value
  -- ^ Sent as JSON
  , ivHeaders :: [(MisoString, MisoString)]
  -- ^ More headers (supabase-js sends the user's session)
  , ivMethod :: Maybe MisoString
  -- ^ @POST@ (the default), @GET@, @PUT@, @PATCH@ or @DELETE@
  , ivRegion :: Maybe MisoString
  -- ^ Where to run it (@us-east-1@, ...): anywhere, by default
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
defaultInvokeOptions :: InvokeOptions
defaultInvokeOptions = InvokeOptions Nothing [] Nothing Nothing
-----------------------------------------------------------------------------
instance ToJSVal InvokeOptions where
  toJSVal InvokeOptions {..} = do
    o <- create
    forM_ ivBody $ \body -> setProp "body" body o
    headers <- create
    forM_ ivHeaders $ \(name, value) -> setProp name value headers
    setProp "headers" headers o
    forM_ ivMethod $ \m -> setProp "method" m o
    forM_ ivRegion $ \region -> setProp "region" region o
    toJSVal o
-----------------------------------------------------------------------------
-- | Call a function with a body (JSON), and decode its answer: JSON, or
-- text (a 'String').
invoke
  :: (ToJSON body, FromJSON a)
  => MisoString
  -- ^ The function's name
  -> body
  -> (a -> action)
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
invoke name body = invokeWith name defaultInvokeOptions { ivBody = Just (toJSON body) }
-----------------------------------------------------------------------------
-- | 'invoke', with options.
invokeWith
  :: FromJSON a
  => MisoString
  -- ^ The function's name
  -> InvokeOptions
  -> (a -> action)
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
invokeWith name options = callSupabase [ Get "functions", method "invoke" (name, options) ]
-----------------------------------------------------------------------------
