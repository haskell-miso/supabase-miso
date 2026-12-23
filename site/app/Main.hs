{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- | The supabase-miso website: one page, which this program (a native
-- MicroHs program: miso run) renders with miso's views to public/index.html,
-- with no JavaScript but the theme switch's (themeScript, static/theme.js).
-- build.sh makes the whole site: public/, with static/ and the API docs
-- (miso docs) in public/docs/.
-----------------------------------------------------------------------------
module Main where
-----------------------------------------------------------------------------
import qualified Data.ByteString.Lazy as L
import           Data.Char (isAlpha, isAlphaNum, isDigit, isUpper)
import           Data.List (isPrefixOf)
-----------------------------------------------------------------------------
import           Miso (View, text)
import qualified Miso.Html.Element as H
import qualified Miso.Html.Property as P
import           Miso.Html.Render (toHtml)
import           Miso.Property (textProp)
import           Miso.String (MisoString, ms)
-----------------------------------------------------------------------------
type Html = View () () () ()
-----------------------------------------------------------------------------
-- | The page, with the library's version (supabase-miso.cabal's).
main :: IO ()
main = do
  cabal <- readFile "../supabase-miso.cabal"
  case [ v | l <- lines cabal, ["version:", v] <- [words l] ] of
    v : _ -> L.writeFile "public/index.html" (toHtml (page v))
    [] -> ioError (userError "no version: in supabase-miso.cabal")
-----------------------------------------------------------------------------
repo, changelog, site :: MisoString
repo = "https://github.com/haskell-miso/supabase-miso"
changelog = repo <> "/blob/master/CHANGELOG.md"
site = "https://supabase.haskell-miso.org/"
-----------------------------------------------------------------------------
description :: MisoString
description =
  "supabase-miso calls Supabase from miso apps: sign-ins, Postgres queries, \
  \live changes, file storage and Edge Functions, written in Haskell."
-----------------------------------------------------------------------------
-- | The link previews' card (static/og-image.png, 1200x630), by its full URL.
card, cardAlt :: MisoString
card = site <> "og-image.png"
cardAlt = "miso's lambda and Supabase's bolt, joined, over the words: Supabase for miso apps."
-----------------------------------------------------------------------------
page :: String -> [Html]
page version =
  [ H.doctype_
  , H.html_ [ P.lang_ "en" ]
    [ H.head_ []
      [ H.meta_ [ P.charset_ "utf-8" ]
      , H.script_ [] themeScript
      , H.meta_ [ P.name_ "viewport", P.content_ "width=device-width, initial-scale=1" ]
      , H.title_ [] [ "supabase-miso: Supabase for miso apps" ]
      , H.meta_ [ P.name_ "description", P.content_ description ]
      , H.link_ [ P.rel_ "canonical", P.href_ site ]
      , H.meta_ [ textProp "property" "og:title", P.content_ "supabase-miso" ]
      , H.meta_ [ textProp "property" "og:description", P.content_ description ]
      , H.meta_ [ textProp "property" "og:url", P.content_ site ]
      -- the card that link previews show (Telegram, Slack, Discord, X, ...)
      , H.meta_ [ textProp "property" "og:type", P.content_ "website" ]
      , H.meta_ [ textProp "property" "og:site_name", P.content_ "supabase-miso" ]
      , H.meta_ [ textProp "property" "og:image", P.content_ card ]
      , H.meta_ [ textProp "property" "og:image:type", P.content_ "image/png" ]
      , H.meta_ [ textProp "property" "og:image:width", P.content_ "1200" ]
      , H.meta_ [ textProp "property" "og:image:height", P.content_ "630" ]
      , H.meta_ [ textProp "property" "og:image:alt", P.content_ cardAlt ]
      , H.meta_ [ P.name_ "twitter:card", P.content_ "summary_large_image" ]
      , H.meta_ [ P.name_ "twitter:site", P.content_ "@haskell_miso" ]
      , H.meta_ [ P.name_ "twitter:title", P.content_ "supabase-miso" ]
      , H.meta_ [ P.name_ "twitter:description", P.content_ description ]
      , H.meta_ [ P.name_ "twitter:image", P.content_ card ]
      , H.meta_ [ P.name_ "twitter:image:alt", P.content_ cardAlt ]
      -- haskell-miso.org's icons
      , H.link_ [ P.rel_ "icon", P.href_ "favicon.svg", P.type_ "image/svg+xml" ]
      , H.link_ [ P.rel_ "icon", P.href_ "favicon-32.png", P.type_ "image/png", textProp "sizes" "32x32" ]
      , H.link_ [ P.rel_ "icon", P.href_ "favicon.png", P.type_ "image/png", textProp "sizes" "64x64" ]
      , H.link_ [ P.rel_ "apple-touch-icon", P.href_ "apple-touch-icon.png", textProp "sizes" "180x180" ]
      , H.link_
        [ P.rel_ "stylesheet"
        , P.href_ "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700;800&family=JetBrains+Mono:wght@400;500&display=swap"
        ]
      , H.link_ [ P.rel_ "stylesheet", P.href_ "style.css" ]
      ]
    , H.body_ []
      [ topbar version
      , H.main_ []
        [ hero version
        , effects
        , modules
        , coverage
        , template
        , install version
        ]
      , footer
      , H.script_ [ P.src_ "theme.js" ] ""
      ]
    ]
  ]
-----------------------------------------------------------------------------
topbar :: String -> Html
topbar version =
  H.header_ [ P.class_ "topbar" ]
  [ H.a_ [ P.class_ "brand", P.href_ "./" ]
    [ H.span_ [ P.class_ "mark" ] []  -- the lambda, in the text's colour
    , H.span_ [] [ "supabase-miso" ]
    ]
  , H.span_ [ P.class_ "version" ] [ text (ms ("v" ++ version)) ]
  , H.nav_ []
    [ H.a_ [ P.href_ "docs/" ] [ "Docs" ]
    , H.a_ [ P.class_ "changelog", P.href_ changelog ] [ "Changelog" ]
    , H.a_ [ P.href_ repo ] [ "GitHub" ]
    ]
  -- shown by style.css when themeScript has set the theme; theme.js flips it
  , H.button_
    [ P.class_ "theme-toggle", P.type_ "button", P.title_ "Toggle theme"
    , textProp "aria-label" "Toggle theme"
    ]
    [ H.span_ [ P.class_ "icon" ] [] ]
  ]
-----------------------------------------------------------------------------
-- | Before the page is drawn: the theme chosen with the switch, or else the
-- system's, as data-theme on <html> (as on haskell-miso.org).
themeScript :: MisoString
themeScript =
  "(function(){var t=matchMedia('(prefers-color-scheme: dark)').matches?'dark':'light';\
  \try{var s=localStorage.getItem('miso.theme');if(s==='light'||s==='dark')t=s;}catch(e){}\
  \document.documentElement.setAttribute('data-theme',t);})();"
-----------------------------------------------------------------------------
-- | What the library is: miso's lambda and Supabase's bolt, a call going one
-- way and its answer coming back; and supabase-js's query beside the
-- library's, line for line.
hero :: String -> Html
hero version =
  H.section_ [ P.class_ "hero" ]
  [ H.div_ [ P.class_ "lockup" ]
    [ H.span_ [ P.class_ "tile miso" ] [ H.img_ [ P.src_ "lambda.svg", P.alt_ "miso", P.width_ "44", P.height_ "44" ] ]
    , H.span_ [ P.class_ "wire", textProp "aria-hidden" "true" ]
      [ H.span_ [ P.class_ "call" ] [], H.span_ [ P.class_ "answer" ] [] ]
    , H.span_ [ P.class_ "tile supabase" ] [ H.img_ [ P.src_ "supabase.svg", P.alt_ "Supabase", P.width_ "42", P.height_ "44" ] ]
    ]
  , H.a_ [ P.class_ "pill", P.href_ (repo <> "/releases/tag/v" <> ms version) ]
    [ H.span_ [ P.class_ "pill-tag" ] [ text (ms ("v" ++ version)) ]
    , "A query builder, Realtime and OAuth"
    ]
  , H.h1_ []
    [ H.span_ [] [ "Supabase" ]
    , H.span_ [ P.class_ "grad" ] [ "for miso apps." ]
    ]
  , H.p_ [ P.class_ "lede" ]
    [ "Sign users in, query Postgres, hear changes as they happen, store \
      \files and call Edge Functions, all from your app's "
    , H.code_ [] [ "update" ], "."
    ]
  , H.div_ [ P.class_ "actions" ]
    [ H.a_ [ P.class_ "button primary", P.href_ "docs/" ] [ "Read the docs" ]
    , H.a_ [ P.class_ "button", P.href_ repo ] [ H.span_ [ P.class_ "github" ] [], "View on GitHub" ]
    ]
  , H.p_ [ P.class_ "builds" ]
    [ "Builds with"
    , H.span_ [] [ "MicroHs" ]
    , H.span_ [] [ "GHC JavaScript" ]
    , H.span_ [] [ "GHC WebAssembly" ]
    ]
  , H.div_ [ P.class_ "pair" ]
    [ H.figure_ []
      [ H.figcaption_ [] [ "supabase-js" ]
      , sample JavaScript
          "supabase.from(\"todos\")\n\
          \  .select(\"*\")\n\
          \  .eq(\"is_complete\", false)\n\
          \  .order(\"inserted_at\")"
      ]
    , H.figure_ [ P.class_ "ours" ]
      [ H.figcaption_ [] [ "supabase-miso" ]
      , sample Haskell
          "DB.from \"todos\"\n\
          \  & DB.select \"*\"\n\
          \  & DB.eq \"is_complete\" False\n\
          \  & DB.order \"inserted_at\" DB.Asc"
      ]
    ]
  ]
-----------------------------------------------------------------------------
-- | How every call works.
effects :: Html
effects =
  H.section_ [ P.class_ "effects" ]
  [ H.h2_ [] [ "Calls are effects. Answers are actions." ]
  , H.p_ []
    [ "Each call runs from ", H.code_ [] [ "update" ], ", as an "
    , H.code_ [] [ "Effect" ], ", and takes two actions: one for the answer, \
      \decoded from JSON into your own types, and one for a "
    , H.code_ [] [ "SupabaseError" ], ". Sessions and live changes are \
      \subscriptions, which send actions for as long as they run."
    ]
  ]
-----------------------------------------------------------------------------
-- | A row for each module: what it does, a sample, and its docs.
modules :: Html
modules =
  H.section_ [ P.class_ "modules" ]
  [ row "Sign-ins" "Supabase.Miso.Auth"
      [ "Passwords, magic links, one-time codes, passkeys, OAuth providers \
        \such as GitHub, ID tokens, SSO, Web3 wallets and anonymous sign-ins, \
        \with MFA on top. ", H.code_ [] [ "authStateSub" ]
      , " sends the session when the app starts, and again whenever it changes."
      ]
      "SignIn ->\n\
      \  signInWithPassword\n\
      \    (SignInCredentials (Email email) (Password password))\n\
      \    (const Ignore) Failed\n\
      \WithGitHub ->\n\
      \  signInWithOAuth \"github\" defaultOAuthOptions (const Ignore) Failed\n\
      \Anonymously ->\n\
      \  signInAnonymously defaultAnonymousOptions (const Ignore) Failed\n\
      \\n\
      \-- the session at start, and each sign-in and sign-out\n\
      \subs = [ authStateSub AuthChanged Failed ]"
  , row "Queries" "Supabase.Miso.Database"
      [ "Build a query in the order supabase-js takes it: a table or a \
        \Postgres function, what to do, then filters and modifiers. "
      , H.code_ [] [ "runQuery" ], " sends it, and decodes the rows that row \
        \level security lets the user see."
      ]
      "import qualified Supabase.Miso.Database as DB\n\
      \\n\
      \-- the new row, with its id\n\
      \DB.runQuery\n\
      \  (DB.from \"todos\" & DB.insert (object [ \"task\" .= task ])\n\
      \    & DB.select \"*\" & DB.single)\n\
      \  Added\n\
      \  Failed"
  , row "Live changes" "Supabase.Miso.Realtime"
      [ "A Realtime channel is a subscription: Postgres inserts, updates and \
        \deletes, broadcasts and presence come to ", H.code_ [] [ "update" ]
      , " as actions, until the subscription stops."
      ]
      "todoChanges :: Sub Model Action\n\
      \todoChanges =\n\
      \  channelSub \"todos\" defaultChannelOptions\n\
      \    [ OnPostgresChanges (postgresChanges \"todos\") Changed ]\n\
      \    ChannelChanged"
  , row "Files" "Supabase.Miso.Storage"
      [ "Upload, download, move and list files in Storage buckets, and make \
        \public or signed links to them."
      ]
      "-- a File from an <input type=\"file\">\n\
      \uploadFile \"avatars\" \"ada.png\" file Null Uploaded Failed\n\
      \\n\
      \-- a link to a private file, for an hour\n\
      \createSignedUrl \"avatars\" \"ada.png\" 3600 GotLink Failed"
  , row "Edge Functions" "Supabase.Miso.Edge"
      [ "Call a function with a JSON body, as the signed-in user, and decode \
        \what it answers."
      ]
      "invoke \"hello\" (object [ \"name\" .= name ]) Greeted Failed"
  ]
  where
    row :: MisoString -> MisoString -> [Html] -> String -> Html
    row title moduleName about code =
      H.article_ [ P.class_ "module" ]
      [ H.div_ []
        [ H.h3_ [] [ text title ]
        , H.p_ [] about
        , H.a_ [ P.class_ "module-link", P.href_ ("docs/#" <> moduleName) ] [ text moduleName ]
        ]
      , sample Haskell code
      ]
-----------------------------------------------------------------------------
-- | How much of supabase-js 2.120.1 each module wraps: the README's API
-- coverage, in numbers.
coverage :: Html
coverage =
  H.section_ [ P.class_ "coverage" ]
  [ H.h2_ [] [ "Nearly all of supabase-js" ]
  , H.p_ []
    [ "138 of the 139 methods a page may call, from sign-ins to presence. \
      \Each function has a test, which CI runs in headless Chrome against a \
      \local Supabase."
    ]
  , H.ul_ []
    [ row "Auth" 49 49
    , row "Database" 54 54
    , row "Realtime" 13 13
    , row "Storage" 20 21
    , row "Edge Functions" 2 2
    ]
  , H.p_ [ P.class_ "coverage-notes" ]
    [ "Not yet: reading a bucket's lifecycle, which the Supabase CLI's local \
      \stack has off. Left out on purpose: ", H.code_ [] [ "supabase.auth.admin" ]
    , ", emptying a bucket, changing its lifecycle, analytics and vector \
      \buckets, and purging the CDN's cache, which need the secret key: a \
      \page must never have it. "
    , H.a_ [ P.href_ (repo <> "#api-coverage") ] [ "Every method, in the README" ]
    ]
  ]
  where
    row :: MisoString -> Int -> Int -> Html
    row name done total =
      H.li_ []
      [ H.span_ [ P.class_ "coverage-name" ] [ text name ]
      , H.span_ [ P.class_ "coverage-bar", textProp "aria-hidden" "true" ]
        [ H.span_ [ textProp "style" ("width: " <> ms (done * 100 `div` total) <> "%") ] [] ]
      , H.span_ [ P.class_ "coverage-count" ] [ text (ms done <> " of " <> ms total) ]
      ]
-----------------------------------------------------------------------------
-- | The CLI's template, in the order to run it.
template :: Html
template =
  H.section_ [ P.class_ "template" ]
  [ H.h2_ [] [ "Start from the template" ]
  , H.p_ []
    [ "The miso CLI's supabase template is a todo list on a local Supabase \
      \(which runs in Docker): sign-ins with a password, a magic link, \
      \GitHub or no account, row level security, and changes from other tabs \
      \as they happen. Its README says how to move it to a project on \
      \supabase.com."
    ]
  -- the README's screenshots of it: the one of the theme shown (style.css)
  , H.div_ [ P.class_ "shots" ]
    [ H.img_
      [ P.class_ c, P.src_ ("todos-" <> c <> ".png"), P.width_ "1980", P.height_ "1080", textProp "loading" "lazy"
      , P.alt_ "The template's app, a todo list kept in Supabase, in a browser window and on a phone: \
               \signed in anonymously, live, with two of four todos checked off"
      ]
    | c <- [ "light", "dark" ]
    ]
  , H.ol_ []
    [ step "Make the project" "miso new my-app --template supabase"
    , step "Start a local Supabase" "cd my-app\nsupabase start"
    , step "Run it on port 8000" "miso dev --port 8000"
    ]
  ]
  where
    step :: MisoString -> String -> Html
    step what command = H.li_ [] [ H.p_ [] [ text what ], sample Shell command ]
-----------------------------------------------------------------------------
-- | The dependency, for each compiler, and the page that makes the client.
install :: String -> Html
install version =
  H.section_ [ P.class_ "install" ]
  [ H.h2_ [] [ "Add it to a project" ]
  , H.p_ []
    [ "Depend on a release tag, and load supabase-js in the page before the \
      \app: the library calls the client the page makes."
    ]
  , H.div_ [ P.class_ "files" ]
    [ file "miso.yml" "MicroHs, with the miso CLI" Yaml
        ( "dependencies:\n\
          \  - miso\n\
          \  - name: supabase-miso\n\
          \    git: https://github.com/haskell-miso/supabase-miso\n\
          \    rev: v" ++ version )
    , file "cabal.project" "GHC" Yaml
        ( "source-repository-package\n\
          \  type: git\n\
          \  location: https://github.com/haskell-miso/supabase-miso\n\
          \  tag: v" ++ version )
    , file "index.html" "The page, before the app" Markup
        "<script src=\"https://cdn.jsdelivr.net/npm/@supabase/supabase-js@2\"></script>\n\
        \<script>\n\
        \  globalThis.supabase = supabase.createClient(\n\
        \    \"https://YOUR-PROJECT.supabase.co\",\n\
        \    \"YOUR-PUBLISHABLE-KEY\"\n\
        \  );\n\
        \</script>"
    ]
  ]
  where
    file :: MisoString -> MisoString -> Lang -> String -> Html
    file name what lang code =
      H.figure_ []
      [ H.figcaption_ [] [ H.span_ [ P.class_ "file-name" ] [ text name ], text what ]
      , sample lang code
      ]
-----------------------------------------------------------------------------
footer :: Html
footer =
  H.footer_ [ P.class_ "footer" ]
  [ H.p_ [] [ "supabase-miso is BSD-3-Clause licensed. This site is made with miso, by MicroHs." ]
  , H.nav_ []
    [ H.a_ [ P.href_ "docs/" ] [ "Docs" ]
    , H.a_ [ P.href_ repo ] [ "GitHub" ]
    , H.a_ [ P.href_ changelog ] [ "Changelog" ]
    , H.a_ [ P.href_ (repo <> "#api-coverage") ] [ "API coverage" ]
    , H.a_ [ P.href_ "https://haskell-miso.org" ] [ "haskell-miso.org" ]
    ]
  ]
-----------------------------------------------------------------------------
-- * Code samples
-----------------------------------------------------------------------------
data Lang = Haskell | JavaScript | Yaml | Shell | Markup
  deriving Eq
-----------------------------------------------------------------------------
-- | A code sample, highlighted.
sample :: Lang -> String -> Html
sample lang code =
  H.pre_ [ P.class_ "code" ]
  [ H.code_ [] [ if cls == "" then text (ms s) else H.span_ [ P.class_ cls ] [ text (ms s) ] | (cls, s) <- tokens lang code ] ]
-----------------------------------------------------------------------------
-- | A sample's tokens: (class, text), with "" for plain text.
tokens :: Lang -> String -> [(MisoString, String)]
tokens lang = merge . go
  where
    go [] = []
    go s@(c : cs)
      | any (`isPrefixOf` s) comments = let (a, b) = break (== '\n') s in ("tk-comment", a) : go b
      | c == '"' = let (a, b) = quoted cs in ("tk-str", '"' : a) : go b
      | isDigit c, lang `elem` [ Haskell, JavaScript ] = let (a, b) = span isDigit s in ("tk-num", a) : go b
      | isAlpha c || c == '_' =
          let (w, rest) = span ident s in
          case rest of
            -- a module's name, before what it qualifies (DB.from)
            '.' : d : rest' | lang == Haskell, isUpper c, isAlpha d -> ("tk-type", w ++ ".") : go (d : rest')
            _ -> (wordClass w rest, w) : go rest
      | lang == Markup, c == '<' =
          let (t, rest) = span (\x -> isAlphaNum x || x == '/') cs in ("tk-kw", c : t) : go rest
      | lang == Haskell, c `elem` operators =
          let (o, rest) = span (`elem` operators) s in ("tk-op", o) : go rest
      | otherwise = ("", [c]) : go cs
    comments = case lang of
      Haskell -> [ "-- " ]
      Yaml -> [ "# " ]
      Shell -> [ "# " ]
      _ -> []
    ident x = isAlphaNum x || x == '_' || x == '\'' || (lang == Yaml && x == '-')
    wordClass w rest
      | lang == Haskell, w `elem` keywords = "tk-kw"
      | lang == Haskell, isUpper (head w) = "tk-type"
      | lang == JavaScript, w `elem` [ "false", "true" ] = "tk-kw"
      | lang == Yaml, ':' : r <- rest, not ("//" `isPrefixOf` r) = "tk-kw"
      | lang == Shell, w `elem` [ "miso", "supabase", "cd" ] = "tk-cmd"
      | otherwise = ""
    keywords = [ "import", "qualified", "as", "module", "where", "data", "type", "case", "of", "let", "in", "do" ]
    operators = "&.=<>$|:-+*/\\"
    quoted ('\\' : x : rest) = let (a, b) = quoted rest in ('\\' : x : a, b)
    quoted ('"' : rest) = ("\"", rest)
    quoted (x : rest) = let (a, b) = quoted rest in (x : a, b)
    quoted [] = ([], [])
    merge ((a, x) : (b, y) : rest) | a == b = merge ((a, x ++ y) : rest)
    merge (t : rest) = t : merge rest
    merge [] = []
-----------------------------------------------------------------------------
