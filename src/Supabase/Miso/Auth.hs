-----------------------------------------------------------------------------
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}
-----------------------------------------------------------------------------
module Supabase.Miso.Auth
  ( -- * Functions
    signUpEmail
  , signUpPhone
  , signInWithPassword
  , signOut
  , resetPasswordForEmail
  , onAuthStateChange
    -- * Types
  , User                 (..)
  , AuthData             (..)
  , Session              (..)
  , Identity             (..)
  , IdentityData         (..)
  , Email                (..)
  , Phone                (..)
  , Password             (..)
  , SignUpPhone          (..)
  , SignUpEmail          (..)
  , AppMetadata          (..)
  , SignUpChannel        (..)
  , SignUpEmailOptions   (..)
  , SignUpPhoneOptions   (..)
  , SignInCredentials    (..)
  , SignOutOptions       (..)
  , SignOutScope         (..)
  , ResetPasswordOptions (..)
  , AuthChangeEvent      (..)
  , AuthChangeCallback
  , Subscription         (..)
  -- * Smart constructors
  , defaultSignUpEmailOptions
  , defaultSignUpPhoneOptions
  , defaultSignOutOptions
  , defaultResetPasswordOptions
  -- * Helpers
  , parseAuthChangeEvent
  ) where
-----------------------------------------------------------------------------
import           GHC.Generics
import qualified Data.Map.Strict as M
import           Data.Map.Strict (Map)
import           Data.Time
import           Control.Applicative ((<|>))
import           Control.Monad (unless)
import           Data.Foldable (forM_)
import           Data.IORef (atomicModifyIORef', newIORef)
-----------------------------------------------------------------------------
import           Miso.JSON
import           Miso.String (MisoString)
import           Miso hiding ((<#))
-----------------------------------------------------------------------------
import           Supabase.Miso.Core
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/auth-api
data SignUpEmail
  = SignUpEmail
  { sueEmail :: Email
  , suePassword :: MisoString
  , sueOptions :: Maybe SignUpEmailOptions
  }
-----------------------------------------------------------------------------
data SignUpPhone
  = SignUpPhone
  { supPhone :: Phone
  , supPassword :: MisoString
  , supOptions :: Maybe SignUpPhoneOptions
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
newtype Password = Password MisoString
  deriving (Show, Eq, ToJSVal, Generic)
-----------------------------------------------------------------------------
newtype Phone = Phone MisoString
  deriving (Show, Eq, ToJSVal, Generic)
-----------------------------------------------------------------------------
newtype Email = Email MisoString
  deriving (Show, Eq, ToJSVal, Generic)
-----------------------------------------------------------------------------
data SignUpChannel = SMS | WhatsApp
 deriving (Show, Eq)
-----------------------------------------------------------------------------
instance ToJSVal SignUpChannel where
  toJSVal = \case
    SMS -> toJSVal ("sms" :: MisoString)
    WhatsApp -> toJSVal ("whatsapp" :: MisoString)
-----------------------------------------------------------------------------
defaultSignUpEmailOptions :: SignUpEmailOptions
defaultSignUpEmailOptions = SignUpEmailOptions Nothing Nothing Nothing
-----------------------------------------------------------------------------
defaultSignUpPhoneOptions :: SignUpPhoneOptions
defaultSignUpPhoneOptions = SignUpPhoneOptions Nothing Nothing Nothing
-----------------------------------------------------------------------------
data SignInCredentials
  = SignInCredentials
  { sicEmail :: Email
  , sicPassword :: Password
  }
-----------------------------------------------------------------------------
data SignOutScope = Global | Local | Others
  deriving (Show, Eq)
-----------------------------------------------------------------------------
instance ToJSVal SignOutScope where
  toJSVal = \case
    Global -> toJSVal ("global" :: MisoString)
    Local -> toJSVal ("local" :: MisoString)
    Others -> toJSVal ("others" :: MisoString)
-----------------------------------------------------------------------------
data SignOutOptions
  = SignOutOptions
  { soScope :: Maybe SignOutScope
  }
-----------------------------------------------------------------------------
defaultSignOutOptions :: SignOutOptions
defaultSignOutOptions = SignOutOptions Nothing
-----------------------------------------------------------------------------
data ResetPasswordOptions
  = ResetPasswordOptions
  { rpoRedirectTo :: Maybe MisoString
  , rpoCaptchaToken :: Maybe MisoString
  }
-----------------------------------------------------------------------------
defaultResetPasswordOptions :: ResetPasswordOptions
defaultResetPasswordOptions = ResetPasswordOptions Nothing Nothing
-----------------------------------------------------------------------------
data AuthChangeEvent
  = InitialSession
  | SignedIn
  | SignedOut
  | PasswordRecovery
  | TokenRefreshed
  | UserUpdated
  | UnknownAuthEvent MisoString  -- For forward compatibility
  deriving (Show, Eq)
-----------------------------------------------------------------------------
parseAuthChangeEvent :: MisoString -> AuthChangeEvent
parseAuthChangeEvent event = case event of
  "INITIAL_SESSION" -> InitialSession
  "SIGNED_IN" -> SignedIn
  "SIGNED_OUT" -> SignedOut
  "PASSWORD_RECOVERY" -> PasswordRecovery
  "TOKEN_REFRESHED" -> TokenRefreshed
  "USER_UPDATED" -> UserUpdated
  other -> UnknownAuthEvent other
-----------------------------------------------------------------------------
type AuthChangeCallback action = AuthChangeEvent -> Maybe Session -> action
-----------------------------------------------------------------------------
data Subscription
  = Subscription
  { subUnsubscribe :: IO ()
  -- ^ Stop listening (once: again does nothing)
  }
-----------------------------------------------------------------------------
data SignUpEmailOptions
  = SignUpEmailOptions
  { sueCaptchaToken :: Maybe MisoString
  , sueSignUpData :: Maybe Value
  , sueEmailRedirectTo :: Maybe MisoString
  }
-----------------------------------------------------------------------------
data SignUpPhoneOptions
  = SignUpPhoneOptions
  { supCaptchaToken :: Maybe MisoString
  , supChannel :: Maybe SignUpChannel
  , supSignUpData :: Maybe Value
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
instance ToJSVal SignUpPhoneOptions where
  toJSVal SignUpPhoneOptions {..} = do
    o <- create
    forM_ supCaptchaToken $ \captchaToken_ ->
      set "captchaToken" captchaToken_ o
    forM_ supChannel $ \email_ ->
      set "channel" email_ o
    forM_ supSignUpData $ \data_ ->
      flip (set "data") o =<< toJSVal data_
    toJSVal o
-----------------------------------------------------------------------------
instance ToJSVal SignUpEmailOptions where
  toJSVal SignUpEmailOptions {..} = do
    o <- create
    forM_ sueCaptchaToken $ \captchaToken_ ->
      set "captchaToken" captchaToken_ o
    forM_ sueEmailRedirectTo $ \email_ ->
      set "emailRedirectTo" email_ o
    forM_ sueSignUpData $ \data_ ->
      flip (set "data") o =<< toJSVal data_
    toJSVal o
-----------------------------------------------------------------------------
instance ToJSVal SignUpEmail where
  toJSVal = \case
    SignUpEmail {..} -> do
      o <- create
      email_ <- toJSVal sueEmail
      password_ <- toJSVal suePassword
      set "email" sueEmail o
      set "password" suePassword o
      forM_ sueOptions $ \opts -> do
        opts_ <- toJSVal opts
        set "options" opts_ o
      toJSVal o
-----------------------------------------------------------------------------
instance ToJSVal SignInCredentials where
  toJSVal SignInCredentials {..} = do
    o <- create
    set "email" sicEmail o
    set "password" sicPassword o
    toJSVal o
-----------------------------------------------------------------------------
instance ToJSVal SignOutOptions where
  toJSVal SignOutOptions {..} = do
    o <- create
    forM_ soScope $ \scope -> set "scope" scope o
    toJSVal o
-----------------------------------------------------------------------------
instance ToJSVal ResetPasswordOptions where
  toJSVal ResetPasswordOptions {..} = do
    o <- create
    forM_ rpoRedirectTo $ \redirectTo -> set "redirectTo" redirectTo o
    forM_ rpoCaptchaToken $ \captchaToken -> set "captchaToken" captchaToken o
    toJSVal o
-----------------------------------------------------------------------------
instance ToJSVal SignUpPhone where
  toJSVal = \case
    SignUpPhone {..} -> do
      o <- create
      phone_ <- toJSVal supPhone
      password_ <- toJSVal supPassword
      set "phone" phone_ o
      set "password" password_ o
      forM_ supOptions $ \opts -> do
        opts_ <- toJSVal opts
        set "options" opts_ o
      toJSVal o
-----------------------------------------------------------------------------
signUpEmail
  :: SignUpEmail
  -- ^ SignUp options
  -> (AuthData -> action)
  -- ^ Successful: the user, and the session (none until the email is
  -- confirmed, when the project asks for that)
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
signUpEmail args = callSupabase [ Get "auth", method "signUp" [args] ]
-----------------------------------------------------------------------------
signUpPhone
  :: SignUpPhone
  -- ^ SignUp options
  -> (AuthData -> action)
  -- ^ Successful: the user, and the session (none until the phone is
  -- confirmed, when the project asks for that)
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
signUpPhone args = callSupabase [ Get "auth", method "signUp" [args] ]
-----------------------------------------------------------------------------
signInWithPassword
  :: SignInCredentials
  -- ^ Sign in credentials (email and password)
  -> (AuthData -> action)
  -- ^ Successful: the user and the session
  -> (SupabaseError -> action)
  -- ^ Errorful (code @invalid_credentials@, @email_not_confirmed@, ...)
  -> Effect parent props model action
signInWithPassword credentials = callSupabase [ Get "auth", method "signInWithPassword" [credentials] ]
-----------------------------------------------------------------------------
signOut
  :: SignOutOptions
  -- ^ Sign out options (optional scope)
  -> action
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
signOut options = callSupabase_ [ Get "auth", method "signOut" [options] ]
-----------------------------------------------------------------------------
resetPasswordForEmail
  :: Email
  -- ^ User's email address
  -> ResetPasswordOptions
  -- ^ Password reset options (redirectTo, captchaToken)
  -> action
  -- ^ Successful: the email is sent
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
resetPasswordForEmail email options =
  callSupabase_ [ Get "auth", method "resetPasswordForEmail" (email, options) ]
-----------------------------------------------------------------------------
onAuthStateChange
  :: (AuthChangeEvent -> Maybe Session -> action)
  -- ^ Called on every change of the auth state: the event, and the session
  -- (none when signed out)
  -> (Subscription -> action)
  -- ^ Successful: the subscription ('subUnsubscribe' stops it)
  -> (SupabaseError -> action)
  -- ^ Errorful, also when a session cannot be decoded
  -> Effect parent props model action
onAuthStateChange callback successful errorful = withSink $ \sink -> do
  listener <- syncCallback2 $ \event_ session_ -> do
    eventName <- fromJSValUnchecked event_
    session <- fromJSValUnchecked session_
    case fromJSON session of
      Success s -> sink (callback (parseAuthChangeEvent eventName) s)
      Error msg -> sink (errorful (supabaseError ("supabase-miso could not decode the session: " <> ms msg)))
  runSteps [ Get "auth", method "onAuthStateChange" [listener] ] >>= \case
    Left err -> do
      freeFunction (Function listener)
      sink (errorful err)
    Right answer -> do
      subscription <- answerData answer ! "subscription"
      -- once: again would free the listener again
      done <- newIORef False
      sink $ successful $ Subscription $ do
        already <- atomicModifyIORef' done (\d -> (True, d))
        unless already $ do
          _ <- subscription # "unsubscribe" $ ()
          freeFunction (Function listener)
-----------------------------------------------------------------------------
data AuthData
  = AuthData
  { adUser    :: User
  , adSession :: Maybe Session
  -- ^ Nothing after signing up while the email is not confirmed yet
  } deriving (Show)
-----------------------------------------------------------------------------
data User
  = User
  { userId               :: MisoString
  , userAud              :: MisoString
  , userRole             :: MisoString
  , userEmail            :: MisoString
  , userEmailConfirmedAt :: Maybe MisoString
  , userPhone            :: MisoString
  , userLastSignInAt     :: Maybe UTCTime
  , userAppMetadata      :: AppMetadata
  , userUserMetadata     :: Map MisoString Value  -- Empty object as arbitrary JSON
  , userIdentities       :: [Identity]
  , userCreatedAt        :: UTCTime
  , userUpdatedAt        :: UTCTime
  } deriving (Show)
-----------------------------------------------------------------------------
data AppMetadata
  = AppMetadata
  { amProvider  :: MisoString
  , amProviders :: [MisoString]
  } deriving (Show)
-----------------------------------------------------------------------------
data Identity
  = Identity
  { identityIdentityId   :: MisoString
  , identityId           :: MisoString
  , identityUserId       :: MisoString
  , identityIdentityData :: IdentityData
  , identityProvider     :: MisoString
  , identityLastSignInAt :: Maybe UTCTime
  , identityCreatedAt    :: UTCTime
  , identityUpdatedAt    :: UTCTime
  , identityEmail        :: MisoString
  } deriving (Show)
-----------------------------------------------------------------------------
data IdentityData
  = IdentityData
  { idEmail          :: MisoString
  , idEmailVerified  :: Bool
  , idPhoneVerified  :: Bool
  , idSub            :: MisoString
  } deriving (Show)
-----------------------------------------------------------------------------
data Session
  = Session
  { sessionAccessToken  :: MisoString
  , sessionTokenType    :: MisoString
  , sessionExpiresIn    :: Int
  , sessionExpiresAt    :: Int
  , sessionRefreshToken :: MisoString
  , sessionUser         :: User
  } deriving (Show)
-----------------------------------------------------------------------------
instance FromJSON AuthData where
  parseJSON = withObject "AuthData" $ \v ->
    AuthData
      <$> v .: "user"
      <*> v .:? "session"
-----------------------------------------------------------------------------
instance FromJSON User where
  parseJSON = withObject "User" $ \v ->
    -- GoTrue leaves out what a user does not have (a phone user has no
    -- email, an anonymous user no identities)
    User
      <$> v .: "id"
      <*> v .: "aud"
      <*> v .:? "role" .!= ""
      <*> v .:? "email" .!= ""
      <*> v .:? "email_confirmed_at"
      <*> v .:? "phone" .!= ""
      <*> (traverse timestamp =<< v .:? "last_sign_in_at")
      <*> v .:? "app_metadata" .!= AppMetadata "" []
      <*> v .:? "user_metadata" .!= M.empty
      <*> v .:? "identities" .!= []
      <*> (timestamp =<< v .: "created_at")
      <*> (timestamp =<< v .: "updated_at")
-----------------------------------------------------------------------------
instance FromJSON AppMetadata where
  parseJSON = withObject "AppMetadata" $ \v ->
    AppMetadata
      <$> v .:? "provider" .!= ""
      <*> v .:? "providers" .!= []
-----------------------------------------------------------------------------
instance FromJSON Identity where
  parseJSON = withObject "Identity" $ \v ->
    Identity
      <$> v .: "identity_id"
      <*> v .: "id"
      <*> v .: "user_id"
      <*> v .: "identity_data"
      <*> v .: "provider"
      <*> (traverse timestamp =<< v .:? "last_sign_in_at")
      <*> (timestamp =<< v .: "created_at")
      <*> (timestamp =<< v .: "updated_at")
      <*> v .:? "email" .!= ""
-----------------------------------------------------------------------------
instance FromJSON IdentityData where
  parseJSON = withObject "IdentityData" $ \v ->
    IdentityData
      <$> v .:? "email" .!= ""
      <*> v .:? "email_verified" .!= False
      <*> v .:? "phone_verified" .!= False
      <*> v .: "sub"
-----------------------------------------------------------------------------
instance FromJSON Session where
  parseJSON = withObject "Session" $ \v ->
    Session
      <$> v .: "access_token"
      <*> v .: "token_type"
      <*> v .: "expires_in"
      <*> v .: "expires_at"
      <*> v .: "refresh_token"
      <*> v .: "user"
-----------------------------------------------------------------------------
instance ToJSON AuthData where
  toJSON (AuthData user session) = object
    [ "user" .= user
    , "session" .= session
    ]
-----------------------------------------------------------------------------
instance ToJSON User where
  toJSON User {..} = object
    [ "id"                 .= userId
    , "aud"                .= userAud
    , "role"               .= userRole
    , "email"              .= userEmail
    , "email_confirmed_at" .= userEmailConfirmedAt
    , "phone"              .= userPhone
    , "last_sign_in_at"    .= fmap formatTimestamp userLastSignInAt
    , "app_metadata"       .= userAppMetadata
    , "user_metadata"      .= userUserMetadata
    , "identities"         .= userIdentities
    , "created_at"         .= formatTimestamp userCreatedAt
    , "updated_at"         .= formatTimestamp userUpdatedAt
    ]
-----------------------------------------------------------------------------
instance ToJSON AppMetadata where
  toJSON (AppMetadata provider providers) = object
    [ "provider" .= provider
    , "providers" .= providers
    ]
-----------------------------------------------------------------------------
instance ToJSON Identity where
  toJSON Identity {..} = object
    [ "identity_id"     .= identityIdentityId
    , "id"              .= identityId
    , "user_id"         .= identityUserId
    , "identity_data"   .= identityIdentityData
    , "provider"        .= identityProvider
    , "last_sign_in_at" .= fmap formatTimestamp identityLastSignInAt
    , "created_at"      .= formatTimestamp identityCreatedAt
    , "updated_at"      .= formatTimestamp identityUpdatedAt
    , "email"           .= identityEmail
    ]
-----------------------------------------------------------------------------
instance ToJSON IdentityData where
  toJSON IdentityData{..} = object
    [ "email"          .= idEmail
    , "email_verified" .= idEmailVerified
    , "phone_verified" .= idPhoneVerified
    , "sub"            .= idSub
    ]
-----------------------------------------------------------------------------
instance ToJSON Session where
  toJSON Session {..} = object
    [ "access_token"  .= sessionAccessToken
    , "token_type"    .= sessionTokenType
    , "expires_in"    .= sessionExpiresIn
    , "expires_at"    .= sessionExpiresAt
    , "refresh_token" .= sessionRefreshToken
    , "user"          .= sessionUser
    ]
-----------------------------------------------------------------------------
-- | Timestamps are ISO 8601, as Supabase writes them:
-- 2026-10-13T12:00:00.123456Z, or with an offset (+00:00).
timestamp :: MisoString -> Parser UTCTime
timestamp t =
  let str = fromMisoString t
      utc = parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" str
      zoned = zonedTimeToUTC <$> parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q%Ez" str
  in  maybe (fail ("not an ISO 8601 time: " ++ str)) pure (utc <|> zoned)
-----------------------------------------------------------------------------
formatTimestamp :: UTCTime -> MisoString
formatTimestamp = ms . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ"
-----------------------------------------------------------------------------
