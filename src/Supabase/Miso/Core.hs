-----------------------------------------------------------------------------
{-# LANGUAGE CPP               #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase        #-}
-----------------------------------------------------------------------------
-- | How supabase-miso calls supabase-js: a call is a chain of 'Step's from
-- the client (@globalThis.supabase@), which the glue
-- (@js/supabase-miso.js@) runs, and whose answer 'runSteps' awaits.
--
-- @
-- supabase.storage.from('avatars').upload(path, file)
-- @
--
-- is
--
-- @
-- [ 'Get' "storage", 'method' "from" ["avatars"], 'method' "upload" (path, file) ]
-- @
--
-- The functions of the other modules are made with 'callSupabase' and its
-- variants; a method this library does not have yet can be called the same way.
-----------------------------------------------------------------------------
module Supabase.Miso.Core
  ( -- * Errors
    SupabaseError (..)
  , supabaseError
    -- * Steps
  , Step (..)
  , method
    -- * Calls
  , callSupabase
  , callSupabase_
  , callSupabaseWith
  , runSteps
  , callGlue
  , runStepsNow
  , withGlue
  , readAnswer
  , trySupabase
  , Answer (..)
  , decodeJSVal
  ) where
-----------------------------------------------------------------------------
import Control.Exception (SomeAsyncException, SomeException, catch, displayException, fromException, throwIO)
import Data.Maybe (isJust)
import Miso (Effect, withSink)
import Miso.DSL
#ifdef WASM
import Miso.DSL.TH.File (evalFile)
#endif
import Miso.JSON
import Miso.String (MisoString, ms)
-----------------------------------------------------------------------------
-- | An error, as supabase-js reports it: an @AuthError@ (with a 'errCode'
-- such as @invalid_credentials@ or @email_not_confirmed@, and the HTTP
-- 'errStatus'), a @PostgrestError@ (a Postgres error code such as @23505@,
-- with 'errDetails' and 'errHint'), a @StorageError@ or a @FunctionsError@;
-- or a network error, which has only a message.
data SupabaseError
  = SupabaseError
  { errMessage :: MisoString
  , errCode    :: Maybe MisoString
  , errStatus  :: Maybe Int
  , errDetails :: Maybe MisoString
  , errHint    :: Maybe MisoString
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
instance FromJSON SupabaseError where
  parseJSON = withObject "SupabaseError" $ \o ->
    SupabaseError
      <$> o .:? "message" .!= "unknown error"
      <*> o .:? "code"
      <*> o .:? "status"
      <*> o .:? "details"
      <*> o .:? "hint"
-----------------------------------------------------------------------------
instance ToJSON SupabaseError where
  toJSON (SupabaseError message code status details hint) = object
    [ "message" .= message
    , "code" .= code
    , "status" .= status
    , "details" .= details
    , "hint" .= hint
    ]
-----------------------------------------------------------------------------
-- | An error with only a message: one of supabase-miso's own, such as an
-- answer it could not decode.
supabaseError :: MisoString -> SupabaseError
supabaseError message = SupabaseError message Nothing Nothing Nothing Nothing
-----------------------------------------------------------------------------
-- | A step of a call: a property ('Get'), or a method call ('Call', with
-- its arguments, which are made when the call runs).
data Step
  = Get MisoString
  | Call MisoString (IO [JSVal])
-----------------------------------------------------------------------------
-- | A method call, with its arguments: @()@ for none, a value for one, a
-- tuple for several (or a list, when they have the same type).
method :: ToArgs args => MisoString -> args -> Step
method name args = Call name (toArgs args)
-----------------------------------------------------------------------------
-- | The answer of a call that succeeded: its @data@, and its @count@ (a
-- query that asked for one).
data Answer
  = Answer
  { answerData  :: JSVal
  , answerCount :: Maybe Int
  }
-----------------------------------------------------------------------------
-- | Run the steps from the client, and await the answer.
runSteps :: [Step] -> IO (Either SupabaseError Answer)
runSteps steps = do
  steps_ <- stepsJSVal steps
  callGlue "run" [steps_]
-----------------------------------------------------------------------------
-- | 'runSteps', for an answer that is not a promise (@onAuthStateChange@):
-- it answers at once, with no await.
runStepsNow :: [Step] -> IO (Either SupabaseError Answer)
runStepsNow steps = trySupabase $ withGlue $ \glue -> do
  steps_ <- stepsJSVal steps
  readAnswer =<< (glue # "runNow" $ [steps_])
-----------------------------------------------------------------------------
stepsJSVal :: [Step] -> IO JSVal
stepsJSVal steps = toJSVal =<< mapM stepJSVal steps
  where
    stepJSVal = \case
      Get name -> toJSVal [name]
      Call name makeArgs -> do
        name_ <- toJSVal name
        args_ <- toJSVal =<< makeArgs
        toJSVal [name_, args_]
-----------------------------------------------------------------------------
-- | Call a function of the glue (@supabaseMiso.run@, @supabaseMiso.channel@),
-- and await its answer, @{ ok, data, count }@ or @{ ok: false, error }@.
callGlue :: ToArgs args => MisoString -> args -> IO (Either SupabaseError Answer)
callGlue name args = trySupabase $ withGlue $ \glue ->
  readAnswer =<< await =<< (glue # name $ args)
-----------------------------------------------------------------------------
-- | Call the glue (@globalThis.supabaseMiso@), or answer an error when it is
-- not loaded: calling it then would throw, and a JS exception stops the
-- MicroHs runtime.  (The glue answers its own errors, and never throws.)
withGlue :: (JSVal -> IO (Either SupabaseError a)) -> IO (Either SupabaseError a)
withGlue call = do
  glue <- loadGlue
  missing <- isMissing glue
  if missing
    then pure (Left (supabaseError "supabase-miso: its glue (js/supabase-miso.js) is not loaded"))
    else call glue
  where
    isMissing glue = (||) <$> isUndefined glue <*> isNull glue
    -- GHC's WebAssembly backend has no js-sources (MicroHs and GHC's
    -- JavaScript backend load the glue with the app's code): the first call
    -- evaluates it, as miso does its own JavaScript
    loadGlue = do
      glue <- jsg "supabaseMiso"
#ifdef WASM
      missing <- isMissing glue
      if missing
        then $(evalFile "js/supabase-miso.js") >> jsg "supabaseMiso"
        else pure glue
#else
      pure glue
#endif
-----------------------------------------------------------------------------
-- | The glue's answer: @{ ok: true, data, count }@ or @{ ok: false, error }@.
readAnswer :: JSVal -> IO (Either SupabaseError Answer)
readAnswer answer = do
  ok <- fromJSValUnchecked =<< answer ! "ok"
  if ok
    then do
      data_ <- answer ! "data"
      count <- fromJSValUnchecked =<< answer ! "count"
      pure $ Right $ Answer data_ $ case fromJSON count of
        Success n -> n
        Error _ -> Nothing
    else do
      err <- fromJSValUnchecked =<< answer ! "error"
      pure $ Left $ case fromJSON err of
        Success e -> e
        Error msg -> supabaseError (ms msg)
-----------------------------------------------------------------------------
-- | Run a call, with an exception on this side (an argument that cannot
-- be made, an answer that cannot be read; a JS exception, with GHC) as an
-- error, so the error callback hears of it.  An asynchronous exception (the
-- thread was killed) is not an error: it is thrown on.
trySupabase :: IO (Either SupabaseError a) -> IO (Either SupabaseError a)
trySupabase call = call `catch` \e ->
  if isJust (fromException e :: Maybe SomeAsyncException)
    then throwIO e
    else pure (Left (supabaseError ("supabase-miso: " <> ms (displayException (e :: SomeException)))))
-----------------------------------------------------------------------------
-- | Decode the data of an answer.
decodeJSVal :: FromJSON a => JSVal -> IO (Either SupabaseError a)
decodeJSVal jsval = do
  value <- fromJSValUnchecked jsval
  pure $ case fromJSON value of
    Success a -> Right a
    Error msg -> Left (supabaseError ("supabase-miso could not decode the answer: " <> ms msg))
-----------------------------------------------------------------------------
-- | Run the steps, and decode the data of the answer.
callSupabase
  :: FromJSON a
  => [Step]
  -> (a -> action)
  -- ^ Successful, with the data
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect context props model action
callSupabase steps successful errorful =
  callSupabaseWith steps (fmap (fmap successful) . decodeJSVal . answerData) errorful
-----------------------------------------------------------------------------
-- | Run the steps, for an answer with no data (or data that is not needed).
callSupabase_
  :: [Step]
  -> action
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect context props model action
callSupabase_ steps successful errorful =
  callSupabaseWith steps (\_ -> pure (Right successful)) errorful
-----------------------------------------------------------------------------
-- | Run the steps, and read the answer in 'IO': for data that is not JSON
-- (a @Blob@), or the count of a query.
callSupabaseWith
  :: [Step]
  -> (Answer -> IO (Either SupabaseError action))
  -- ^ Read the answer
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect context props model action
callSupabaseWith steps readAnswer errorful = withSink $ \sink ->
  runSteps steps >>= \case
    Left err -> sink (errorful err)
    Right answer -> readAnswer answer >>= sink . either errorful id
-----------------------------------------------------------------------------
