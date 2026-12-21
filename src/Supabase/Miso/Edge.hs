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
  , setAuth
    -- * Types
  , InvokeOptions (..)
  , defaultInvokeOptions
  ) where
-----------------------------------------------------------------------------
import           Data.Char (toLower)
import           Data.Foldable (forM_)
-----------------------------------------------------------------------------
import           Miso (Effect)
import           Miso.DSL
import           Miso.JSON
import           Miso.String (MisoString, fromMisoString)
-----------------------------------------------------------------------------
import           Supabase.Miso.Core
-----------------------------------------------------------------------------
data InvokeOptions
  = InvokeOptions
  { ivBody :: Maybe Value
  -- ^ Sent as JSON (with its Content-Type, unless 'ivHeaders' has one)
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
    headers <- create
    -- encoded here: supabase-js would send a string as text, and 0, false
    -- or "" as they are
    forM_ ivBody $ \body -> do
      setProp "body" (encode body) o
      setProp "Content-Type" ("application/json" :: MisoString) headers
    -- a content-type as Content-Type, the one supabase-js looks for (else
    -- it would add text/plain to it)
    forM_ ivHeaders $ \(name, value) ->
      setProp (if isContentType name then "Content-Type" else name) value headers
    setProp "headers" headers o
    forM_ ivMethod $ \m -> setProp "method" m o
    forM_ ivRegion $ \region -> setProp "region" region o
    toJSVal o
-----------------------------------------------------------------------------
isContentType :: MisoString -> Bool
isContentType name = map toLower (fromMisoString name) == "content-type"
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
-----------------------------------------------------------------------------
-- | Call with this token (a JWT), not the session's: the @Authorization@
-- header, which is what @supabase.functions.setAuth(token)@ sets.  (That
-- would not last: @supabase.functions@ is a new client every time.)
--
-- @
-- invokeWith "hello" (setAuth token defaultInvokeOptions { ivBody = Just body }) Greeted Failed
-- @
setAuth :: MisoString -> InvokeOptions -> InvokeOptions
setAuth token options =
  options { ivHeaders = ("Authorization", "Bearer " <> token) : filter (not . isAuthorization . fst) (ivHeaders options) }
  where
    isAuthorization name = map toLower (fromMisoString name) == "authorization"
-----------------------------------------------------------------------------
