-----------------------------------------------------------------------------
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}
-----------------------------------------------------------------------------
-- | Auth: sign-ups and sign-ins (a password, a magic link or a one-time
-- password, OAuth, or anonymously), the session and the user, and the
-- changes of the auth state, as a 'Sub' ('authStateSub').
--
-- @
-- -- supabase.auth.signInWithPassword({ email, password })
-- signInWithPassword (SignInCredentials (Email email) (Password password)) SignedIn Failed
--
-- -- supabase.auth.onAuthStateChange((event, session) => ...)
-- app = (component model update view)
--   { subs = [ authStateSub AuthChanged Failed ] }  -- AuthChangeEvent -> Maybe Session -> Action
-- @
--
-- supabase-js keeps the session and refreshes it, so a page that loads again
-- is still signed in: 'authStateSub' tells it first, with 'InitialSession'.
-- A sign-in that fails is a 'SupabaseError' whose 'errCode' says why
-- (@invalid_credentials@, @email_not_confirmed@, ...).
-----------------------------------------------------------------------------
module Supabase.Miso.Auth
  ( -- * Functions
    signUpEmail
  , signUpPhone
  , signInWithPassword
  , signInWithPhonePassword
  , signInWithOtp
  , verifyOtp
  , signInWithOAuth
  , signInAnonymously
  , signOut
  , getSession
  , getUser
  , updateUser
  , resetPasswordForEmail
  , resend
    -- * Auth state
  , authStateSub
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
  , PhoneCredentials     (..)
  , OtpRecipient         (..)
  , OtpOptions           (..)
  , VerifyOtp            (..)
  , EmailOtpType         (..)
  , PhoneOtpType         (..)
  , OAuthOptions         (..)
  , AnonymousOptions     (..)
  , UserAttributes       (..)
  , Resend               (..)
  , ResendOptions        (..)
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
  , defaultOtpOptions
  , defaultOAuthOptions
  , defaultAnonymousOptions
  , defaultUserAttributes
  , defaultResendOptions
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
import           Miso.Subscription.Util (createSub)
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
-- | A phone and a password, for 'signInWithPhonePassword'.
data PhoneCredentials
  = PhoneCredentials
  { pcPhone :: Phone
  , pcPassword :: Password
  }
-----------------------------------------------------------------------------
instance ToJSVal PhoneCredentials where
  toJSVal PhoneCredentials {..} = do
    o <- create
    set "phone" pcPhone o
    set "password" pcPassword o
    toJSVal o
-----------------------------------------------------------------------------
-- | Where 'signInWithOtp' sends the one-time password: an email (a magic
-- link, or a code if the email template has one), or a phone (a code).
data OtpRecipient
  = OtpEmail Email
  | OtpPhone Phone
-----------------------------------------------------------------------------
data OtpOptions
  = OtpOptions
  { otpEmailRedirectTo :: Maybe MisoString
  -- ^ Where the magic link goes: the site URL, or one of the project's
  -- redirect URLs
  , otpShouldCreateUser :: Maybe Bool
  -- ^ Sign up an email or phone that has no user (True, the default)
  , otpData :: Maybe Value
  -- ^ The user metadata of a new user
  , otpCaptchaToken :: Maybe MisoString
  , otpChannel :: Maybe SignUpChannel
  -- ^ A phone's: SMS (the default) or WhatsApp
  }
-----------------------------------------------------------------------------
defaultOtpOptions :: OtpOptions
defaultOtpOptions = OtpOptions Nothing Nothing Nothing Nothing Nothing
-----------------------------------------------------------------------------
data OtpCredentials = OtpCredentials OtpRecipient OtpOptions
-----------------------------------------------------------------------------
instance ToJSVal OtpCredentials where
  toJSVal (OtpCredentials recipient OtpOptions {..}) = do
    o <- create
    case recipient of
      OtpEmail email -> set "email" email o
      OtpPhone phone -> set "phone" phone o
    opts <- create
    forM_ otpEmailRedirectTo $ \x -> set "emailRedirectTo" x opts
    forM_ otpShouldCreateUser $ \x -> set "shouldCreateUser" x opts
    forM_ otpData $ \x -> set "data" x opts
    forM_ otpCaptchaToken $ \x -> set "captchaToken" x opts
    forM_ otpChannel $ \x -> set "channel" x opts
    set "options" opts o
    toJSVal o
-----------------------------------------------------------------------------
-- | A one-time password to verify: a code from an email or an SMS, or the
-- token hash of an email's link (an email template's @{{ .TokenHash }}@,
-- or the @token@ of the default magic link).
data VerifyOtp
  = VerifyEmail Email MisoString EmailOtpType
  | VerifyPhone Phone MisoString PhoneOtpType
  | VerifyTokenHash MisoString EmailOtpType
-----------------------------------------------------------------------------
-- | What an email's one-time password is for.  'EmailOtp' verifies a sign
-- in or a sign up ('MagicLinkOtp' and 'SignupOtp' are older names of it).
data EmailOtpType
  = EmailOtp
  | MagicLinkOtp
  | SignupOtp
  | InviteOtp
  | RecoveryOtp
  | EmailChangeOtp
  deriving (Show, Eq)
-----------------------------------------------------------------------------
instance ToJSVal EmailOtpType where
  toJSVal = \case
    EmailOtp -> toJSVal ("email" :: MisoString)
    MagicLinkOtp -> toJSVal ("magiclink" :: MisoString)
    SignupOtp -> toJSVal ("signup" :: MisoString)
    InviteOtp -> toJSVal ("invite" :: MisoString)
    RecoveryOtp -> toJSVal ("recovery" :: MisoString)
    EmailChangeOtp -> toJSVal ("email_change" :: MisoString)
-----------------------------------------------------------------------------
-- | What a phone's one-time password is for.
data PhoneOtpType = SmsOtp | PhoneChangeOtp
  deriving (Show, Eq)
-----------------------------------------------------------------------------
instance ToJSVal PhoneOtpType where
  toJSVal = \case
    SmsOtp -> toJSVal ("sms" :: MisoString)
    PhoneChangeOtp -> toJSVal ("phone_change" :: MisoString)
-----------------------------------------------------------------------------
instance ToJSVal VerifyOtp where
  toJSVal verify = do
    o <- create
    case verify of
      VerifyEmail email token type_ -> do
        set "email" email o
        set "token" token o
        set "type" type_ o
      VerifyPhone phone token type_ -> do
        set "phone" phone o
        set "token" token o
        set "type" type_ o
      VerifyTokenHash hash type_ -> do
        set "token_hash" hash o
        set "type" type_ o
    toJSVal o
-----------------------------------------------------------------------------
data OAuthOptions
  = OAuthOptions
  { oauthRedirectTo :: Maybe MisoString
  -- ^ Where the provider sends the user back: the site URL, or one of the
  -- project's redirect URLs
  , oauthScopes :: Maybe MisoString
  -- ^ The provider's scopes, separated by spaces
  , oauthQueryParams :: Maybe Value
  -- ^ More query parameters for the provider (an object)
  , oauthSkipBrowserRedirect :: Maybe Bool
  -- ^ Answer the URL, and do not go to it
  }
-----------------------------------------------------------------------------
defaultOAuthOptions :: OAuthOptions
defaultOAuthOptions = OAuthOptions Nothing Nothing Nothing Nothing
-----------------------------------------------------------------------------
data OAuthCredentials = OAuthCredentials MisoString OAuthOptions
-----------------------------------------------------------------------------
instance ToJSVal OAuthCredentials where
  toJSVal (OAuthCredentials provider OAuthOptions {..}) = do
    o <- create
    set "provider" provider o
    opts <- create
    forM_ oauthRedirectTo $ \x -> set "redirectTo" x opts
    forM_ oauthScopes $ \x -> set "scopes" x opts
    forM_ oauthQueryParams $ \x -> set "queryParams" x opts
    forM_ oauthSkipBrowserRedirect $ \x -> set "skipBrowserRedirect" x opts
    set "options" opts o
    toJSVal o
-----------------------------------------------------------------------------
data AnonymousOptions
  = AnonymousOptions
  { anonData :: Maybe Value
  -- ^ The user metadata
  , anonCaptchaToken :: Maybe MisoString
  }
-----------------------------------------------------------------------------
defaultAnonymousOptions :: AnonymousOptions
defaultAnonymousOptions = AnonymousOptions Nothing Nothing
-----------------------------------------------------------------------------
instance ToJSVal AnonymousOptions where
  toJSVal AnonymousOptions {..} = do
    o <- create
    opts <- create
    forM_ anonData $ \x -> set "data" x opts
    forM_ anonCaptchaToken $ \x -> set "captchaToken" x opts
    set "options" opts o
    toJSVal o
-----------------------------------------------------------------------------
-- | What 'updateUser' changes: a new email or phone (confirmed first, when
-- the project asks for that), a new password, the user metadata.
data UserAttributes
  = UserAttributes
  { uaEmail :: Maybe Email
  , uaPhone :: Maybe Phone
  , uaPassword :: Maybe Password
  , uaNonce :: Maybe MisoString
  -- ^ The reauthentication nonce a new password needs, when the project
  -- asks for one
  , uaData :: Maybe Value
  -- ^ The user metadata, merged into what is there
  }
-----------------------------------------------------------------------------
defaultUserAttributes :: UserAttributes
defaultUserAttributes = UserAttributes Nothing Nothing Nothing Nothing Nothing
-----------------------------------------------------------------------------
instance ToJSVal UserAttributes where
  toJSVal UserAttributes {..} = do
    o <- create
    forM_ uaEmail $ \x -> set "email" x o
    forM_ uaPhone $ \x -> set "phone" x o
    forM_ uaPassword $ \x -> set "password" x o
    forM_ uaNonce $ \x -> set "nonce" x o
    forM_ uaData $ \x -> set "data" x o
    toJSVal o
-----------------------------------------------------------------------------
-- | The email or SMS to send again.
data Resend
  = ResendSignup Email
  | ResendEmailChange Email
  | ResendSms Phone
  | ResendPhoneChange Phone
-----------------------------------------------------------------------------
data ResendOptions
  = ResendOptions
  { rsEmailRedirectTo :: Maybe MisoString
  , rsCaptchaToken :: Maybe MisoString
  }
-----------------------------------------------------------------------------
defaultResendOptions :: ResendOptions
defaultResendOptions = ResendOptions Nothing Nothing
-----------------------------------------------------------------------------
data ResendCredentials = ResendCredentials Resend ResendOptions
-----------------------------------------------------------------------------
instance ToJSVal ResendCredentials where
  toJSVal (ResendCredentials which ResendOptions {..}) = do
    o <- create
    case which of
      ResendSignup email -> do
        set "type" ("signup" :: MisoString) o
        set "email" email o
      ResendEmailChange email -> do
        set "type" ("email_change" :: MisoString) o
        set "email" email o
      ResendSms phone -> do
        set "type" ("sms" :: MisoString) o
        set "phone" phone o
      ResendPhoneChange phone -> do
        set "type" ("phone_change" :: MisoString) o
        set "phone" phone o
    opts <- create
    forM_ rsEmailRedirectTo $ \x -> set "emailRedirectTo" x opts
    forM_ rsCaptchaToken $ \x -> set "captchaToken" x opts
    set "options" opts o
    toJSVal o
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
signInWithPhonePassword
  :: PhoneCredentials
  -> (AuthData -> action)
  -- ^ Successful: the user and the session
  -> (SupabaseError -> action)
  -- ^ Errorful (code @invalid_credentials@, @phone_not_confirmed@, ...)
  -> Effect parent props model action
signInWithPhonePassword credentials = callSupabase [ Get "auth", method "signInWithPassword" [credentials] ]
-----------------------------------------------------------------------------
-- | Send a one-time password: a magic link to an email, or a code to a
-- phone.  The user signs in by following the link (supabase-js reads the
-- session from the URL it comes back to), or with 'verifyOtp'.
signInWithOtp
  :: OtpRecipient
  -> OtpOptions
  -> action
  -- ^ Successful: it is sent
  -> (SupabaseError -> action)
  -- ^ Errorful (code @otp_disabled@ when 'otpShouldCreateUser' is False and
  -- there is no such user, @over_email_send_rate_limit@, ...)
  -> Effect parent props model action
signInWithOtp recipient options =
  callSupabase_ [ Get "auth", method "signInWithOtp" [OtpCredentials recipient options] ]
-----------------------------------------------------------------------------
-- | Sign in with a one-time password ('signInWithOtp'), or verify an
-- email's link.
verifyOtp
  :: VerifyOtp
  -> (AuthData -> action)
  -- ^ Successful: the user and the session
  -> (SupabaseError -> action)
  -- ^ Errorful (code @otp_expired@ for a wrong or old one)
  -> Effect parent props model action
verifyOtp verify = callSupabase [ Get "auth", method "verifyOtp" [verify] ]
-----------------------------------------------------------------------------
-- | Sign in with a provider (@"github"@, @"google"@, @"apple"@, ...: one
-- the project enables): supabase-js goes to the provider, which sends the
-- user back to the app signed in ('authStateSub' sees 'SignedIn').
signInWithOAuth
  :: MisoString
  -- ^ The provider
  -> OAuthOptions
  -> (MisoString -> action)
  -- ^ Successful: the provider's URL (the page is leaving for it, unless
  -- 'oauthSkipBrowserRedirect')
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
signInWithOAuth provider options =
  callField "url" [ Get "auth", method "signInWithOAuth" [OAuthCredentials provider options] ]
-----------------------------------------------------------------------------
-- | Sign in as a new anonymous user ('userIsAnonymous'), which can be
-- given an email or a phone later ('updateUser').  The project must allow
-- anonymous sign-ins.
signInAnonymously
  :: AnonymousOptions
  -> (AuthData -> action)
  -- ^ Successful: the user and the session
  -> (SupabaseError -> action)
  -- ^ Errorful (code @anonymous_provider_disabled@, ...)
  -> Effect parent props model action
signInAnonymously options = callSupabase [ Get "auth", method "signInAnonymously" [options] ]
-----------------------------------------------------------------------------
-- | The session supabase-js keeps (in local storage), refreshed if it has
-- expired: none when signed out.  It is not checked with the server; see
-- 'getUser'.
getSession
  :: (Maybe Session -> action)
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
getSession = callField "session" [ Get "auth", method "getSession" () ]
-----------------------------------------------------------------------------
-- | The signed in user, from the server.
getUser
  :: (User -> action)
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful (also when signed out)
  -> Effect parent props model action
getUser = callField "user" [ Get "auth", method "getUser" () ]
-----------------------------------------------------------------------------
-- | Change the signed in user.
updateUser
  :: UserAttributes
  -> (User -> action)
  -- ^ Successful: the user, changed
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
updateUser attributes = callField "user" [ Get "auth", method "updateUser" [attributes] ]
-----------------------------------------------------------------------------
-- | Send a sign up's confirmation, a change's confirmation, or an SMS code
-- again.
resend
  :: Resend
  -> ResendOptions
  -> action
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
resend which options = callSupabase_ [ Get "auth", method "resend" [ResendCredentials which options] ]
-----------------------------------------------------------------------------
-- | The auth state, as a 'Sub': the event and the session at every change,
-- from the 'InitialSession' (the session supabase-js kept, or none) on.
-- The listener is removed when the component unmounts.
--
-- @
-- app = (component model update view) { subs = [ authStateSub AuthChanged AuthFailed ] }
-- @
authStateSub
  :: (AuthChangeEvent -> Maybe Session -> action)
  -- ^ Called on every change of the auth state: the event, and the session
  -- (none when signed out)
  -> (SupabaseError -> action)
  -- ^ Errorful: a session that cannot be decoded
  -> Sub model action
authStateSub callback errorful sink = createSub acquire release sink
  where
    -- at once, with no await: a Sub stopped while it awaited would not be
    -- released, and its listener would stay
    acquire = do
      listener <- authListener callback errorful sink
      runStepsNow [ Get "auth", method "onAuthStateChange" [listener] ] >>= \case
        Left err -> do
          freeFunction (Function listener)
          sink (errorful err)
          pure Nothing
        Right answer -> do
          subscription <- answerData answer ! "subscription"
          pure (Just (listener, subscription))
    release acquired = forM_ acquired $ \(listener, subscription) -> do
      _ <- subscription # "unsubscribe" $ ()
      freeFunction (Function listener)
-----------------------------------------------------------------------------
-- | 'authStateSub', as an effect: the listener stays until 'subUnsubscribe'.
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
  listener <- authListener callback errorful sink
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
-- | The listener of 'authStateSub' and 'onAuthStateChange'.
authListener
  :: (AuthChangeEvent -> Maybe Session -> action)
  -> (SupabaseError -> action)
  -> Sink action
  -> IO JSVal
authListener callback errorful sink =
  syncCallback2 $ \event_ session_ -> do
    eventName <- fromJSValUnchecked event_
    session <- fromJSValUnchecked session_
    case fromJSON session of
      Success s -> sink (callback (parseAuthChangeEvent eventName) s)
      Error msg -> sink (errorful (supabaseError ("supabase-miso could not decode the session: " <> ms msg)))
-----------------------------------------------------------------------------
-- | Call, and decode a field of the answer's data: @{ user }@,
-- @{ session }@, @{ provider, url }@.
callField
  :: FromJSON a
  => MisoString
  -> [Step]
  -> (a -> action)
  -> (SupabaseError -> action)
  -> Effect parent props model action
callField key steps successful =
  callSupabaseWith steps $ \answer ->
    fmap successful <$> (decodeJSVal =<< answerData answer ! key)
-----------------------------------------------------------------------------
data AuthData
  = AuthData
  { adUser    :: User
  , adSession :: Maybe Session
  -- ^ Nothing after signing up while the email is not confirmed yet
  } deriving (Show, Eq)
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
  , userIsAnonymous      :: Bool
  -- ^ Signed in with 'signInAnonymously', and not given an email or a
  -- phone since
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
data AppMetadata
  = AppMetadata
  { amProvider  :: MisoString
  , amProviders :: [MisoString]
  } deriving (Show, Eq)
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
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
data IdentityData
  = IdentityData
  { idEmail          :: MisoString
  , idEmailVerified  :: Bool
  , idPhoneVerified  :: Bool
  , idSub            :: MisoString
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
data Session
  = Session
  { sessionAccessToken  :: MisoString
  , sessionTokenType    :: MisoString
  , sessionExpiresIn    :: Int
  , sessionExpiresAt    :: Int
  , sessionRefreshToken :: MisoString
  , sessionUser         :: User
  } deriving (Show, Eq)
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
      <*> v .:? "is_anonymous" .!= False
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
    , "is_anonymous"       .= userIsAnonymous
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
