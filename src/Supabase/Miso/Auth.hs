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
  , signInWithIdToken
  , signInWithSSO
  , signInWithWeb3
  , signInWithPasskey
  , registerPasskey
  , reauthenticate
    -- * Sessions
  , getClaims
  , refreshSession
  , setSession
  , exchangeCodeForSession
  , initialize
  , startAutoRefresh
  , stopAutoRefresh
  , dispose
    -- * Identities
  , getUserIdentities
  , linkIdentity
  , linkIdentityWithIdToken
  , unlinkIdentity
    -- * Multi-factor authentication
  , mfaEnroll
  , mfaChallenge
  , mfaVerify
  , mfaChallengeAndVerify
  , mfaUnenroll
  , mfaGetAuthenticatorAssuranceLevel
  , mfaListFactors
    -- * Passkeys
  , passkeyList
  , passkeyUpdate
  , passkeyDelete
  , passkeyStartRegistration
  , passkeyVerifyRegistration
  , passkeyStartAuthentication
  , passkeyVerifyAuthentication
    -- * OAuth server
  , oauthGetAuthorizationDetails
  , oauthApproveAuthorization
  , oauthDenyAuthorization
  , oauthListGrants
  , oauthRevokeGrant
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
  , IdTokenCredentials   (..)
  , SSOTarget            (..)
  , SSOOptions           (..)
  , Web3Chain            (..)
  , Web3Options          (..)
  , PasskeyOptions       (..)
  , Passkey              (..)
  , MfaEnroll            (..)
  , MfaEnrolled          (..)
  , Totp                 (..)
  , MfaChallengeOptions  (..)
  , MfaChallenge         (..)
  , MfaResponse          (..)
  , AssuranceLevel       (..)
  , Factor               (..)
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
  , idTokenCredentials
  , defaultSSOOptions
  , defaultWeb3Options
  , defaultPasskeyOptions
  , defaultMfaChallengeOptions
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
-- | https://supabase.com/docs/reference/javascript/auth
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
  | MfaChallengeVerified
  -- ^ 'mfaVerify' or 'mfaChallengeAndVerify' raised the session's level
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
  "MFA_CHALLENGE_VERIFIED" -> MfaChallengeVerified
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
-- | Sign in with an ID token from a provider's own sign-in (Google One Tap,
-- Sign in with Apple, ...): the project must enable the provider.
-- @supabase.auth.signInWithIdToken(credentials)@
signInWithIdToken
  :: IdTokenCredentials
  -> (AuthData -> action)
  -- ^ Successful: the user and the session
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
signInWithIdToken credentials = callSupabase [ Get "auth", method "signInWithIdToken" [credentials] ]
-----------------------------------------------------------------------------
-- | Sign in with an enterprise identity provider (SAML 2.0), by its id or
-- its users' email domain: supabase-js goes to the provider, which sends
-- the user back signed in.  @supabase.auth.signInWithSSO(params)@
signInWithSSO
  :: SSOTarget
  -> SSOOptions
  -> (MisoString -> action)
  -- ^ Successful: the provider's URL (the page is leaving for it, unless
  -- 'ssoSkipBrowserRedirect')
  -> (SupabaseError -> action)
  -- ^ Errorful (code @sso_provider_not_found@, ...)
  -> Effect parent props model action
signInWithSSO target options =
  callField "url" [ Get "auth", method "signInWithSSO" [SSOCredentials target options] ]
-----------------------------------------------------------------------------
-- | Sign in with a crypto wallet (Sign in with Solana, or with Ethereum):
-- the wallet signs a message, which the project checks.
-- @supabase.auth.signInWithWeb3(credentials)@
signInWithWeb3
  :: Web3Chain
  -> Web3Options
  -> (AuthData -> action)
  -- ^ Successful: the user and the session
  -> (SupabaseError -> action)
  -- ^ Errorful (no wallet, the user declined, ...)
  -> Effect parent props model action
signInWithWeb3 chain options = callSupabase [ Get "auth", method "signInWithWeb3" [Web3Credentials chain options] ]
-----------------------------------------------------------------------------
-- | Sign in with a passkey the user registered ('registerPasskey'): the
-- browser asks for it.  @supabase.auth.signInWithPasskey(credentials)@
signInWithPasskey
  :: PasskeyOptions
  -> (AuthData -> action)
  -- ^ Successful: the user and the session
  -> (SupabaseError -> action)
  -- ^ Errorful (the user declined, no passkey, ...)
  -> Effect parent props model action
signInWithPasskey options = callSupabase [ Get "auth", method "signInWithPasskey" [options] ]
-----------------------------------------------------------------------------
-- | Register a passkey for the signed in user: the browser makes it.
-- @supabase.auth.registerPasskey()@
registerPasskey
  :: (Passkey -> action)
  -- ^ Successful: the passkey
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
registerPasskey = callSupabase [ Get "auth", method "registerPasskey" () ]
-----------------------------------------------------------------------------
-- | Send the signed in user a one-time password (by email or SMS), which
-- 'updateUser' takes ('uaNonce') to change the password when the project
-- asks for that.  @supabase.auth.reauthenticate()@
reauthenticate
  :: action
  -- ^ Successful: it is sent
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
reauthenticate = callSupabase_ [ Get "auth", method "reauthenticate" () ]
-----------------------------------------------------------------------------
-- | The claims of the session's access token, checked (with the project's
-- public keys, or with the server): none when signed out.
-- @supabase.auth.getClaims()@
getClaims
  :: (Maybe Value -> action)
  -- ^ Successful: the claims (@sub@, @email@, @role@, @aal@, ...)
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
getClaims successful =
  callSupabaseWith [ Get "auth", method "getClaims" () ] $ \answer ->
    fmap (successful . claims) <$> decodeJSVal (answerData answer)
  where
    claims = \case
      Miso.JSON.Object o -> M.lookup "claims" o
      _ -> Nothing
-----------------------------------------------------------------------------
-- | A new session, now: with the session's refresh token, or this one.
-- @supabase.auth.refreshSession()@
refreshSession
  :: Maybe MisoString
  -- ^ A refresh token (the session's)
  -> (AuthData -> action)
  -- ^ Successful: the user and the new session
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
refreshSession token =
  callSupabase [ Get "auth", maybe (method "refreshSession" ()) (\t -> method "refreshSession" [object [ "refresh_token" .= t ]]) token ]
-----------------------------------------------------------------------------
-- | Sign in with a session's tokens (from elsewhere: a server, another
-- tab).  @supabase.auth.setSession({ access_token, refresh_token })@
setSession
  :: MisoString
  -- ^ The access token
  -> MisoString
  -- ^ The refresh token
  -> (AuthData -> action)
  -- ^ Successful: the user and the session
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
setSession access refresh =
  callSupabase [ Get "auth", method "setSession" [object [ "access_token" .= access, "refresh_token" .= refresh ]] ]
-----------------------------------------------------------------------------
-- | Sign in with the code a PKCE flow sends back (@?code=@), when the
-- client does not read it from the URL itself.
-- @supabase.auth.exchangeCodeForSession(code)@
exchangeCodeForSession
  :: MisoString
  -- ^ The code
  -> (AuthData -> action)
  -- ^ Successful: the user and the session
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
exchangeCodeForSession code = callSupabase [ Get "auth", method "exchangeCodeForSession" [code] ]
-----------------------------------------------------------------------------
-- | Wait for supabase-js to set up the session (from storage, or the URL).
-- Other calls wait for it already.  @supabase.auth.initialize()@
initialize
  :: action
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful (the URL had an error, ...)
  -> Effect parent props model action
initialize = callSupabase_ [ Get "auth", method "initialize" () ]
-----------------------------------------------------------------------------
-- | Refresh the session before it expires (supabase-js does, by default,
-- while the page is visible).  @supabase.auth.startAutoRefresh()@
startAutoRefresh
  :: action
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
startAutoRefresh = callSupabase_ [ Get "auth", method "startAutoRefresh" () ]
-----------------------------------------------------------------------------
-- | Stop refreshing the session.  @supabase.auth.stopAutoRefresh()@
stopAutoRefresh
  :: action
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
stopAutoRefresh = callSupabase_ [ Get "auth", method "stopAutoRefresh" () ]
-----------------------------------------------------------------------------
-- | Stop the client's auth: its refreshing, and its listeners (an
-- 'authStateSub' hears no more).  @supabase.auth.dispose()@
dispose
  :: action
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
dispose = callSupabase_ [ Get "auth", method "dispose" () ]
-----------------------------------------------------------------------------
-- | The identities (email, phone, providers) of the signed in user.
-- @supabase.auth.getUserIdentities()@
getUserIdentities
  :: ([Identity] -> action)
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful (also when signed out)
  -> Effect parent props model action
getUserIdentities = callField "identities" [ Get "auth", method "getUserIdentities" () ]
-----------------------------------------------------------------------------
-- | Link a provider's identity to the signed in user: supabase-js goes to
-- the provider, as 'signInWithOAuth' does.  The project must allow manual
-- linking.  @supabase.auth.linkIdentity({ provider, options })@
linkIdentity
  :: MisoString
  -- ^ The provider
  -> OAuthOptions
  -> (MisoString -> action)
  -- ^ Successful: the provider's URL
  -> (SupabaseError -> action)
  -- ^ Errorful (code @manual_linking_disabled@, ...)
  -> Effect parent props model action
linkIdentity provider options =
  callField "url" [ Get "auth", method "linkIdentity" [OAuthCredentials provider options] ]
-----------------------------------------------------------------------------
-- | Link an identity with a provider's ID token ('signInWithIdToken').
-- @supabase.auth.linkIdentity({ provider, token })@
linkIdentityWithIdToken
  :: IdTokenCredentials
  -> (AuthData -> action)
  -- ^ Successful: the user and the session
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
linkIdentityWithIdToken credentials = callSupabase [ Get "auth", method "linkIdentity" [credentials] ]
-----------------------------------------------------------------------------
-- | Unlink an identity of the signed in user (one of two or more).
-- @supabase.auth.unlinkIdentity(identity)@
unlinkIdentity
  :: Identity
  -> action
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful (code @single_identity_not_deletable@ for the only one, ...)
  -> Effect parent props model action
unlinkIdentity identity = callSupabase_ [ Get "auth", method "unlinkIdentity" [toJSON identity] ]
-----------------------------------------------------------------------------
-- | Enroll a factor for the signed in user: an authenticator app (its
-- secret, and a QR code of it, to show), a phone or WebAuthn.  It counts
-- once verified ('mfaChallengeAndVerify').  @supabase.auth.mfa.enroll(params)@
mfaEnroll
  :: MfaEnroll
  -> (MfaEnrolled -> action)
  -- ^ Successful: the factor, unverified
  -> (SupabaseError -> action)
  -- ^ Errorful (code @mfa_totp_enroll_not_enabled@, ...)
  -> Effect parent props model action
mfaEnroll params = callSupabase [ Get "auth", Get "mfa", method "enroll" [params] ]
-----------------------------------------------------------------------------
-- | A challenge of a factor, to verify ('mfaVerify'): a phone factor is
-- sent a code.  @supabase.auth.mfa.challenge({ factorId })@
mfaChallenge
  :: MisoString
  -- ^ The factor's id
  -> MfaChallengeOptions
  -> (MfaChallenge -> action)
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
mfaChallenge factor options =
  callSupabase [ Get "auth", Get "mfa", method "challenge" [MfaChallengeParams factor options] ]
-----------------------------------------------------------------------------
-- | Answer a challenge: the session's assurance level becomes @aal2@
-- ('authStateSub' sees 'MfaChallengeVerified').
-- @supabase.auth.mfa.verify({ factorId, challengeId, code })@
mfaVerify
  :: MisoString
  -- ^ The factor's id
  -> MisoString
  -- ^ The challenge's id
  -> MfaResponse
  -> (User -> action)
  -- ^ Successful: the user
  -> (SupabaseError -> action)
  -- ^ Errorful (code @mfa_verification_failed@ for a wrong code, ...)
  -> Effect parent props model action
mfaVerify factor challenge response =
  callField "user" [ Get "auth", Get "mfa", method "verify" [MfaVerifyParams factor (Just challenge) response] ]
-----------------------------------------------------------------------------
-- | 'mfaChallenge', then 'mfaVerify' with an authenticator app's code.
-- @supabase.auth.mfa.challengeAndVerify({ factorId, code })@
mfaChallengeAndVerify
  :: MisoString
  -- ^ The factor's id
  -> MisoString
  -- ^ The code
  -> (User -> action)
  -- ^ Successful: the user
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
mfaChallengeAndVerify factor code =
  callField "user" [ Get "auth", Get "mfa", method "challengeAndVerify" [MfaVerifyParams factor Nothing (MfaCode code)] ]
-----------------------------------------------------------------------------
-- | Remove a factor (a verified one needs an @aal2@ session).
-- @supabase.auth.mfa.unenroll({ factorId })@
mfaUnenroll
  :: MisoString
  -- ^ The factor's id
  -> action
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
mfaUnenroll factor = callSupabase_ [ Get "auth", Get "mfa", method "unenroll" [object [ "factorId" .= factor ]] ]
-----------------------------------------------------------------------------
-- | The session's assurance level (@aal1@, @aal2@), and the level it can
-- reach (@aal2@ when the user has a verified factor): an app asks for a
-- factor when they differ.
-- @supabase.auth.mfa.getAuthenticatorAssuranceLevel()@
mfaGetAuthenticatorAssuranceLevel
  :: (AssuranceLevel -> action)
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
mfaGetAuthenticatorAssuranceLevel =
  callSupabase [ Get "auth", Get "mfa", method "getAuthenticatorAssuranceLevel" () ]
-----------------------------------------------------------------------------
-- | The signed in user's factors, verified or not.
-- @supabase.auth.mfa.listFactors()@
mfaListFactors
  :: ([Factor] -> action)
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
mfaListFactors = callField "all" [ Get "auth", Get "mfa", method "listFactors" () ]
-----------------------------------------------------------------------------
-- | The signed in user's passkeys.  @supabase.auth.passkey.list()@
passkeyList
  :: ([Passkey] -> action)
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
passkeyList = callSupabase [ Get "auth", Get "passkey", method "list" () ]
-----------------------------------------------------------------------------
-- | Rename a passkey.  @supabase.auth.passkey.update({ passkeyId, friendlyName })@
passkeyUpdate
  :: MisoString
  -- ^ The passkey's id
  -> MisoString
  -- ^ Its new name
  -> (Passkey -> action)
  -- ^ Successful: the passkey
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
passkeyUpdate passkey name =
  callSupabase [ Get "auth", Get "passkey", method "update" [object [ "passkeyId" .= passkey, "friendlyName" .= name ]] ]
-----------------------------------------------------------------------------
-- | Remove a passkey.  @supabase.auth.passkey.delete({ passkeyId })@
passkeyDelete
  :: MisoString
  -- ^ The passkey's id
  -> action
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
passkeyDelete passkey = callSupabase_ [ Get "auth", Get "passkey", method "delete" [object [ "passkeyId" .= passkey ]] ]
-----------------------------------------------------------------------------
-- | The first half of 'registerPasskey', for a page that makes the
-- credential itself: the challenge's id, and the options for
-- @navigator.credentials.create@.  @supabase.auth.passkey.startRegistration()@
passkeyStartRegistration
  :: (Value -> action)
  -- ^ Successful: @{ challenge_id, options, expires_at }@
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
passkeyStartRegistration = callSupabase [ Get "auth", Get "passkey", method "startRegistration" () ]
-----------------------------------------------------------------------------
-- | The second half: the credential the browser made (as JSON).
-- @supabase.auth.passkey.verifyRegistration({ challengeId, credential })@
passkeyVerifyRegistration
  :: MisoString
  -- ^ The challenge's id
  -> Value
  -- ^ The credential
  -> (Passkey -> action)
  -- ^ Successful: the passkey
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
passkeyVerifyRegistration challenge credential =
  callSupabase [ Get "auth", Get "passkey", method "verifyRegistration" [object [ "challengeId" .= challenge, "credential" .= credential ]] ]
-----------------------------------------------------------------------------
-- | The first half of 'signInWithPasskey': the challenge's id, and the
-- options for @navigator.credentials.get@.
-- @supabase.auth.passkey.startAuthentication()@
passkeyStartAuthentication
  :: Maybe MisoString
  -- ^ A captcha token
  -> (Value -> action)
  -- ^ Successful: @{ challenge_id, options, expires_at }@
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
passkeyStartAuthentication captcha =
  callSupabase [ Get "auth", Get "passkey", method "startAuthentication" [object [ "options" .= object [ "captchaToken" .= c | Just c <- [captcha] ] ]] ]
-----------------------------------------------------------------------------
-- | The second half: the assertion the browser made (as JSON).
-- @supabase.auth.passkey.verifyAuthentication({ challengeId, credential })@
passkeyVerifyAuthentication
  :: MisoString
  -- ^ The challenge's id
  -> Value
  -- ^ The credential
  -> (AuthData -> action)
  -- ^ Successful: the user and the session
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
passkeyVerifyAuthentication challenge credential =
  callSupabase [ Get "auth", Get "passkey", method "verifyAuthentication" [object [ "challengeId" .= challenge, "credential" .= credential ]] ]
-----------------------------------------------------------------------------
-- | The project as an OAuth 2.1 server: what an app asks the signed in
-- user to authorize (its consent page has the @authorization_id@).
-- @supabase.auth.oauth.getAuthorizationDetails(authorizationId)@
oauthGetAuthorizationDetails
  :: MisoString
  -- ^ The authorization's id
  -> (Value -> action)
  -- ^ Successful: @{ authorization_id, client, user, scope, redirect_uri }@
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
oauthGetAuthorizationDetails authorization =
  callSupabase [ Get "auth", Get "oauth", method "getAuthorizationDetails" [authorization] ]
-----------------------------------------------------------------------------
-- | The user authorizes the app: supabase-js sends them back to it, unless
-- told not to (True).  @supabase.auth.oauth.approveAuthorization(id)@
oauthApproveAuthorization
  :: MisoString
  -- ^ The authorization's id
  -> Bool
  -- ^ Skip the redirect
  -> (Value -> action)
  -- ^ Successful: @{ redirect_url }@
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
oauthApproveAuthorization authorization skip =
  callSupabase [ Get "auth", Get "oauth", method "approveAuthorization" (authorization, object [ "skipBrowserRedirect" .= skip ]) ]
-----------------------------------------------------------------------------
-- | The user declines.  @supabase.auth.oauth.denyAuthorization(id)@
oauthDenyAuthorization
  :: MisoString
  -- ^ The authorization's id
  -> Bool
  -- ^ Skip the redirect
  -> (Value -> action)
  -- ^ Successful: @{ redirect_url }@
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
oauthDenyAuthorization authorization skip =
  callSupabase [ Get "auth", Get "oauth", method "denyAuthorization" (authorization, object [ "skipBrowserRedirect" .= skip ]) ]
-----------------------------------------------------------------------------
-- | The apps the signed in user authorized.  @supabase.auth.oauth.listGrants()@
oauthListGrants
  :: ([Value] -> action)
  -- ^ Successful: @{ client, scopes, granted_at }@ each
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
oauthListGrants = callSupabase [ Get "auth", Get "oauth", method "listGrants" () ]
-----------------------------------------------------------------------------
-- | Take back an app's authorization.
-- @supabase.auth.oauth.revokeGrant({ clientId })@
oauthRevokeGrant
  :: MisoString
  -- ^ The app's client id
  -> action
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
oauthRevokeGrant client = callSupabase_ [ Get "auth", Get "oauth", method "revokeGrant" [object [ "clientId" .= client ]] ]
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
-- | The credentials of 'signInWithIdToken' and 'linkIdentityWithIdToken'.
data IdTokenCredentials
  = IdTokenCredentials
  { idtProvider :: MisoString
  -- ^ @google@, @apple@, @azure@, @facebook@, @kakao@, or @custom:...@
  , idtToken :: MisoString
  -- ^ The ID token
  , idtAccessToken :: Maybe MisoString
  -- ^ The access token issued with it (when the ID token has an
  -- @at_hash@)
  , idtNonce :: Maybe MisoString
  -- ^ The nonce the token was asked for with (when it has one)
  , idtCaptchaToken :: Maybe MisoString
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
idTokenCredentials :: MisoString -> MisoString -> IdTokenCredentials
idTokenCredentials provider token = IdTokenCredentials provider token Nothing Nothing Nothing
-----------------------------------------------------------------------------
instance ToJSVal IdTokenCredentials where
  toJSVal IdTokenCredentials {..} = do
    o <- create
    set "provider" idtProvider o
    set "token" idtToken o
    forM_ idtAccessToken $ \x -> set "access_token" x o
    forM_ idtNonce $ \x -> set "nonce" x o
    opts <- create
    forM_ idtCaptchaToken $ \x -> set "captchaToken" x opts
    set "options" opts o
    toJSVal o
-----------------------------------------------------------------------------
-- | Which identity provider 'signInWithSSO' goes to.
data SSOTarget
  = SSOProviderId MisoString
  -- ^ By its id
  | SSODomain MisoString
  -- ^ By its users' email domain
  deriving (Show, Eq)
-----------------------------------------------------------------------------
data SSOOptions
  = SSOOptions
  { ssoRedirectTo :: Maybe MisoString
  , ssoCaptchaToken :: Maybe MisoString
  , ssoSkipBrowserRedirect :: Maybe Bool
  -- ^ Answer the URL, and do not go to it
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
defaultSSOOptions :: SSOOptions
defaultSSOOptions = SSOOptions Nothing Nothing Nothing
-----------------------------------------------------------------------------
data SSOCredentials = SSOCredentials SSOTarget SSOOptions
-----------------------------------------------------------------------------
instance ToJSVal SSOCredentials where
  toJSVal (SSOCredentials target SSOOptions {..}) = do
    o <- create
    case target of
      SSOProviderId x -> set "providerId" x o
      SSODomain x -> set "domain" x o
    opts <- create
    forM_ ssoRedirectTo $ \x -> set "redirectTo" x opts
    forM_ ssoCaptchaToken $ \x -> set "captchaToken" x opts
    forM_ ssoSkipBrowserRedirect $ \x -> set "skipBrowserRedirect" x opts
    set "options" opts o
    toJSVal o
-----------------------------------------------------------------------------
data Web3Chain = Solana | Ethereum
  deriving (Show, Eq)
-----------------------------------------------------------------------------
-- | The options of 'signInWithWeb3'.
data Web3Options
  = Web3Options
  { w3Wallet :: Maybe JSVal
  -- ^ The wallet (@window.solana@, or @window.ethereum@, by default)
  , w3Statement :: Maybe MisoString
  -- ^ What the message the user signs says
  , w3Url :: Maybe MisoString
  -- ^ The URL in the message (the page's, by default)
  , w3CaptchaToken :: Maybe MisoString
  }
-----------------------------------------------------------------------------
defaultWeb3Options :: Web3Options
defaultWeb3Options = Web3Options Nothing Nothing Nothing Nothing
-----------------------------------------------------------------------------
data Web3Credentials = Web3Credentials Web3Chain Web3Options
-----------------------------------------------------------------------------
instance ToJSVal Web3Credentials where
  toJSVal (Web3Credentials chain Web3Options {..}) = do
    o <- create
    set "chain" (case chain of Solana -> "solana"; Ethereum -> "ethereum" :: MisoString) o
    forM_ w3Wallet $ \x -> set "wallet" x o
    forM_ w3Statement $ \x -> set "statement" x o
    opts <- create
    forM_ w3Url $ \x -> set "url" x opts
    forM_ w3CaptchaToken $ \x -> set "captchaToken" x opts
    set "options" opts o
    toJSVal o
-----------------------------------------------------------------------------
-- | The options of 'signInWithPasskey'.
data PasskeyOptions
  = PasskeyOptions
  { pkCaptchaToken :: Maybe MisoString
  , pkMediation :: Maybe MisoString
  -- ^ How the browser asks: @"conditional"@ (in the email field's
  -- autofill), @"optional"@, ...
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
defaultPasskeyOptions :: PasskeyOptions
defaultPasskeyOptions = PasskeyOptions Nothing Nothing
-----------------------------------------------------------------------------
instance ToJSVal PasskeyOptions where
  toJSVal PasskeyOptions {..} = do
    o <- create
    opts <- create
    forM_ pkCaptchaToken $ \x -> set "captchaToken" x opts
    forM_ pkMediation $ \x -> set "mediation" x opts
    set "options" opts o
    toJSVal o
-----------------------------------------------------------------------------
-- | A passkey of the user.
data Passkey
  = Passkey
  { passkeyId :: MisoString
  , passkeyFriendlyName :: Maybe MisoString
  , passkeyCreatedAt :: UTCTime
  , passkeyLastUsedAt :: Maybe UTCTime
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
instance FromJSON Passkey where
  parseJSON = withObject "Passkey" $ \v ->
    Passkey
      <$> v .: "id"
      <*> v .:? "friendly_name"
      <*> (timestamp =<< v .: "created_at")
      <*> (traverse timestamp =<< v .:? "last_used_at")
-----------------------------------------------------------------------------
-- | A factor to enroll ('mfaEnroll'), with its friendly name.
data MfaEnroll
  = EnrollTotp (Maybe MisoString) (Maybe MisoString)
  -- ^ An authenticator app: the name, and the issuer the app shows (the
  -- project's URL)
  | EnrollPhone (Maybe MisoString) Phone
  -- ^ Codes sent to a phone
  | EnrollWebAuthn (Maybe MisoString)
  -- ^ A security key, or the device's
-----------------------------------------------------------------------------
instance ToJSVal MfaEnroll where
  toJSVal enroll = do
    o <- create
    case enroll of
      EnrollTotp name issuer -> do
        set "factorType" ("totp" :: MisoString) o
        forM_ name $ \x -> set "friendlyName" x o
        forM_ issuer $ \x -> set "issuer" x o
      EnrollPhone name (Phone phone) -> do
        set "factorType" ("phone" :: MisoString) o
        forM_ name $ \x -> set "friendlyName" x o
        set "phone" phone o
      EnrollWebAuthn name -> do
        set "factorType" ("webauthn" :: MisoString) o
        forM_ name $ \x -> set "friendlyName" x o
    toJSVal o
-----------------------------------------------------------------------------
-- | An enrolled factor: an authenticator app's has its secret.
data MfaEnrolled
  = MfaEnrolled
  { enrolledId :: MisoString
  , enrolledType :: MisoString
  -- ^ @totp@, @phone@ or @webauthn@
  , enrolledFriendlyName :: Maybe MisoString
  , enrolledTotp :: Maybe Totp
  , enrolledPhone :: Maybe MisoString
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
instance FromJSON MfaEnrolled where
  parseJSON = withObject "MfaEnrolled" $ \v ->
    MfaEnrolled
      <$> v .: "id"
      <*> v .: "type"
      <*> v .:? "friendly_name"
      <*> v .:? "totp"
      <*> v .:? "phone"
-----------------------------------------------------------------------------
-- | An authenticator app's secret: an SVG of a QR code of it (a data
-- URL, for an @img@), the secret, and its URI.
data Totp
  = Totp
  { totpQrCode :: MisoString
  , totpSecret :: MisoString
  , totpUri :: MisoString
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
instance FromJSON Totp where
  parseJSON = withObject "Totp" $ \v ->
    Totp <$> v .: "qr_code" <*> v .: "secret" <*> v .: "uri"
-----------------------------------------------------------------------------
-- | The options of 'mfaChallenge'.
data MfaChallengeOptions
  = MfaChallengeOptions
  { mcChannel :: Maybe SignUpChannel
  -- ^ How a phone factor is sent its code
  , mcWebAuthn :: Maybe Value
  -- ^ A WebAuthn factor's relying party (@{ rpId, rpOrigins }@)
  }
-----------------------------------------------------------------------------
defaultMfaChallengeOptions :: MfaChallengeOptions
defaultMfaChallengeOptions = MfaChallengeOptions Nothing Nothing
-----------------------------------------------------------------------------
data MfaChallengeParams = MfaChallengeParams MisoString MfaChallengeOptions
-----------------------------------------------------------------------------
instance ToJSVal MfaChallengeParams where
  toJSVal (MfaChallengeParams factor MfaChallengeOptions {..}) = do
    o <- create
    set "factorId" factor o
    forM_ mcChannel $ \x -> set "channel" x o
    forM_ mcWebAuthn $ \x -> set "webauthn" x o
    toJSVal o
-----------------------------------------------------------------------------
-- | A challenge of a factor, until it expires (in seconds since 1970).
data MfaChallenge
  = MfaChallenge
  { challengeId :: MisoString
  , challengeType :: MisoString
  , challengeExpiresAt :: Int
  , challengeWebAuthn :: Maybe Value
  -- ^ A WebAuthn factor's credential options
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
instance FromJSON MfaChallenge where
  parseJSON = withObject "MfaChallenge" $ \v ->
    MfaChallenge
      <$> v .: "id"
      <*> v .: "type"
      <*> v .: "expires_at"
      <*> v .:? "webauthn"
-----------------------------------------------------------------------------
-- | The answer to a challenge ('mfaVerify').
data MfaResponse
  = MfaCode MisoString
  -- ^ An authenticator app's code, or the one a phone was sent
  | MfaWebAuthn Value
  -- ^ A WebAuthn factor's: @{ rpId, rpOrigins, type, credential_response }@
  deriving (Show, Eq)
-----------------------------------------------------------------------------
data MfaVerifyParams = MfaVerifyParams MisoString (Maybe MisoString) MfaResponse
-----------------------------------------------------------------------------
instance ToJSVal MfaVerifyParams where
  toJSVal (MfaVerifyParams factor challenge response) = do
    o <- create
    set "factorId" factor o
    forM_ challenge $ \x -> set "challengeId" x o
    case response of
      MfaCode code -> set "code" code o
      MfaWebAuthn webauthn -> set "webauthn" webauthn o
    toJSVal o
-----------------------------------------------------------------------------
-- | A session's authenticator assurance level, and the level it can reach.
data AssuranceLevel
  = AssuranceLevel
  { aalCurrent :: Maybe MisoString
  -- ^ @aal1@ or @aal2@ (none when signed out)
  , aalNext :: Maybe MisoString
  , aalMethods :: [Value]
  -- ^ How the session was authenticated (@{ method, timestamp }@)
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
instance FromJSON AssuranceLevel where
  parseJSON = withObject "AssuranceLevel" $ \v ->
    AssuranceLevel
      <$> v .:? "currentLevel"
      <*> v .:? "nextLevel"
      <*> v .:? "currentAuthenticationMethods" .!= []
-----------------------------------------------------------------------------
-- | A factor of the user.
data Factor
  = Factor
  { factorId :: MisoString
  , factorFriendlyName :: Maybe MisoString
  , factorType :: MisoString
  -- ^ @totp@, @phone@ or @webauthn@
  , factorStatus :: MisoString
  -- ^ @verified@ or @unverified@
  , factorCreatedAt :: UTCTime
  , factorUpdatedAt :: UTCTime
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
instance FromJSON Factor where
  parseJSON = withObject "Factor" $ \v ->
    Factor
      <$> v .: "id"
      <*> v .:? "friendly_name"
      <*> v .: "factor_type"
      <*> v .: "status"
      <*> (timestamp =<< v .: "created_at")
      <*> (timestamp =<< v .: "updated_at")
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
