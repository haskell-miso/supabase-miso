-----------------------------------------------------------------------------
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}
{-# LANGUAGE LambdaCase        #-}
-----------------------------------------------------------------------------
-- | Queries, as supabase-js builds them: a table ('from') or a Postgres
-- function ('rpc'), then what to do ('select', 'insert', 'update',
-- 'upsert', 'delete'), then filters and modifiers, in the order supabase-js
-- takes them.  'runQuery' runs one, and decodes its rows.
--
-- Its names are supabase-js's ('select' is also "Miso"'s, and 'update' an
-- app's), so import it qualified:
--
-- @
-- import qualified Supabase.Miso.Database as DB
--
-- -- supabase.from('todos').select('*').eq('is_complete', false).order('inserted_at')
-- DB.runQuery
--   (DB.from "todos" & DB.select "*" & DB.eq "is_complete" False & DB.order "inserted_at" DB.Asc)
--   GotTodos
--   Failed
--
-- -- the new row, with its id: supabase.from('todos').insert(todo).select().single()
-- DB.runQuery (DB.from "todos" & DB.insert todo & DB.select "*" & DB.single) Added Failed
-- @
-----------------------------------------------------------------------------
module Supabase.Miso.Database
  ( -- * Queries
    Query
  , from
  , rpc
  , rpcWith
    -- * Reading and writing
  , select
  , selectWith
  , insert
  , insertWith
  , upsert
  , upsertWith
  , update
  , updateWith
  , delete
  , deleteWith
    -- * Filters
  , eq
  , neq
  , gt
  , gte
  , lt
  , lte
  , like
  , ilike
  , is
  , in_
  , notIn
  , contains
  , containedBy
  , overlaps
  , textSearch
  , match
  , not_
  , or_
  , filter_
    -- * Modifiers
  , Order (..)
  , order
  , limit
  , range
  , single
  , maybeSingle
    -- * Running
  , runQuery
  , runQuery_
  , runQueryCount
  , runCount
    -- * Options
  , Count (..)
  , FetchOptions (..)
  , defaultFetchOptions
  , InsertOptions (..)
  , defaultInsertOptions
  , UpsertOptions (..)
  , defaultUpsertOptions
  , UpdateOptions (..)
  , defaultUpdateOptions
  , DeleteOptions (..)
  , defaultDeleteOptions
  , RpcOptions (..)
  , defaultRpcOptions
  ) where
-----------------------------------------------------------------------------
import           Data.Foldable (forM_)
-----------------------------------------------------------------------------
import           Miso (Effect)
import           Miso.DSL (ToJSVal (..), create, setProp)
import qualified Miso.DSL
import           Miso.JSON
import           Miso.String (MisoString)
-----------------------------------------------------------------------------
import           Supabase.Miso.Core
-----------------------------------------------------------------------------
-- | A query: the steps from the client, as supabase-js chains them.
newtype Query = Query [Step]
-----------------------------------------------------------------------------
-- | Add a step to a query.
andThen :: Step -> Query -> Query
andThen step (Query steps) = Query (steps ++ [step])
-----------------------------------------------------------------------------
-- | A query of a table (or a view): @supabase.from(table)@.
from :: MisoString -> Query
from table = Query [ method "from" [table] ]
-----------------------------------------------------------------------------
-- | A call of a Postgres function, with its arguments (an object;
-- 'emptyObject' for none): @supabase.rpc(fn, args)@.  Its answer can be
-- filtered and modified as a 'select'\'s.
rpc :: ToJSON args => MisoString -> args -> Query
rpc fn args = Query [ method "rpc" (fn, toJSON args) ]
-----------------------------------------------------------------------------
-- | 'rpc', with options.
rpcWith :: ToJSON args => RpcOptions -> MisoString -> args -> Query
rpcWith options fn args = Query [ method "rpc" (fn, toJSON args, options) ]
-----------------------------------------------------------------------------
-- | The columns to read (@"*"@ for all, @"id, task"@, or with related
-- tables: @"*, lists(name)"@): @.select(columns)@.  After 'insert',
-- 'update', 'upsert' or 'delete', it answers the rows they wrote.
select :: MisoString -> Query -> Query
select columns = andThen (method "select" [columns])
-----------------------------------------------------------------------------
-- | 'select', with options: a count ('runQueryCount', 'runCount'), or only
-- the count ('foHead').
selectWith :: FetchOptions -> MisoString -> Query -> Query
selectWith options columns = andThen (method "select" (columns, options))
-----------------------------------------------------------------------------
-- | Insert a row (an object), or rows (a list): @.insert(values)@.  It
-- answers no rows unless a 'select' follows.
insert :: ToJSON a => a -> Query -> Query
insert values = andThen (method "insert" [toJSON values])
-----------------------------------------------------------------------------
insertWith :: ToJSON a => InsertOptions -> a -> Query -> Query
insertWith options values = andThen (method "insert" (toJSON values, options))
-----------------------------------------------------------------------------
-- | Insert a row, or update the one with its primary key (or the columns
-- of 'upOnConflict'): @.upsert(values)@.
upsert :: ToJSON a => a -> Query -> Query
upsert values = andThen (method "upsert" [toJSON values])
-----------------------------------------------------------------------------
upsertWith :: ToJSON a => UpsertOptions -> a -> Query -> Query
upsertWith options values = andThen (method "upsert" (toJSON values, options))
-----------------------------------------------------------------------------
-- | Set columns (an object) of the rows the filters that follow choose:
-- @.update(values)@.
update :: ToJSON a => a -> Query -> Query
update values = andThen (method "update" [toJSON values])
-----------------------------------------------------------------------------
updateWith :: ToJSON a => UpdateOptions -> a -> Query -> Query
updateWith options values = andThen (method "update" (toJSON values, options))
-----------------------------------------------------------------------------
-- | Delete the rows the filters that follow choose: @.delete()@.
delete :: Query -> Query
delete = andThen (method "delete" ())
-----------------------------------------------------------------------------
deleteWith :: DeleteOptions -> Query -> Query
deleteWith options = andThen (method "delete" [options])
-----------------------------------------------------------------------------
-- | A filter of a column and a value: @.eq(column, value)@, ...
filterStep :: ToJSON a => MisoString -> MisoString -> a -> Query -> Query
filterStep name column value = andThen (method name (column, toJSON value))
-----------------------------------------------------------------------------
eq, neq, gt, gte, lt, lte :: ToJSON a => MisoString -> a -> Query -> Query
eq = filterStep "eq"
neq = filterStep "neq"
gt = filterStep "gt"
gte = filterStep "gte"
lt = filterStep "lt"
lte = filterStep "lte"
-----------------------------------------------------------------------------
-- | A pattern (@%@ for any characters): @.like(column, pattern)@; 'ilike'
-- ignores case.
like, ilike :: MisoString -> MisoString -> Query -> Query
like = filterStep "like"
ilike = filterStep "ilike"
-----------------------------------------------------------------------------
-- | @IS@: null ('Nothing'), true or false.
is :: MisoString -> Maybe Bool -> Query -> Query
is = filterStep "is"
-----------------------------------------------------------------------------
-- | The column's value is one of the values: @.in(column, values)@.
in_ :: ToJSON a => MisoString -> [a] -> Query -> Query
in_ = filterStep "in"
-----------------------------------------------------------------------------
-- | The column's value is none of the values: @.notIn(column, values)@.
notIn :: ToJSON a => MisoString -> [a] -> Query -> Query
notIn = filterStep "notIn"
-----------------------------------------------------------------------------
-- | An array, range or JSON column contains the value, is contained by
-- it, or overlaps it.
contains, containedBy, overlaps :: ToJSON a => MisoString -> a -> Query -> Query
contains = filterStep "contains"
containedBy = filterStep "containedBy"
overlaps = filterStep "overlaps"
-----------------------------------------------------------------------------
-- | Full text search of a @tsvector@ column: @.textSearch(column, query)@.
textSearch :: MisoString -> MisoString -> Query -> Query
textSearch = filterStep "textSearch"
-----------------------------------------------------------------------------
-- | Each column of the object equals its value: @.match(object)@.
match :: ToJSON a => a -> Query -> Query
match values = andThen (method "match" [toJSON values])
-----------------------------------------------------------------------------
-- | The filter (PostgREST's operator, such as @"is"@ or @"eq"@) does not
-- hold: @.not(column, operator, value)@.
not_ :: ToJSON a => MisoString -> MisoString -> a -> Query -> Query
not_ column operator value = andThen (method "not" (column, operator, toJSON value))
-----------------------------------------------------------------------------
-- | One of the filters holds, in PostgREST's syntax:
-- @or_ "is_complete.eq.true,task.ilike.*milk*"@.
or_ :: MisoString -> Query -> Query
or_ filters = andThen (method "or" [filters])
-----------------------------------------------------------------------------
-- | A filter with any of PostgREST's operators:
-- @.filter(column, operator, value)@.
filter_ :: ToJSON a => MisoString -> MisoString -> a -> Query -> Query
filter_ column operator value = andThen (method "filter" (column, operator, toJSON value))
-----------------------------------------------------------------------------
data Order = Asc | Desc
  deriving (Show, Eq)
-----------------------------------------------------------------------------
-- | Order the rows by a column: @.order(column, { ascending })@.  Another
-- 'order' orders the rows its column leaves equal.
order :: MisoString -> Order -> Query -> Query
order column dir = andThen (method "order" (column, options))
  where
    options = object [ "ascending" .= (dir == Asc) ]
-----------------------------------------------------------------------------
-- | At most this many rows: @.limit(n)@.
limit :: Int -> Query -> Query
limit n = andThen (method "limit" [n])
-----------------------------------------------------------------------------
-- | The rows from one index to another, both included, from 0:
-- @.range(from, to)@.
range :: Int -> Int -> Query -> Query
range from_ to = andThen (method "range" (from_, to))
-----------------------------------------------------------------------------
-- | One row, as an object, not a list: an error (code @PGRST116@) when
-- there is none, or more: @.single()@.
single :: Query -> Query
single = andThen (method "single" ())
-----------------------------------------------------------------------------
-- | One row or none (@null@, which decodes as 'Nothing'): @.maybeSingle()@.
maybeSingle :: Query -> Query
maybeSingle = andThen (method "maybeSingle" ())
-----------------------------------------------------------------------------
-- | Run a query, and decode what it answers: a list of rows, a row (after
-- 'single'), or a function's result.
runQuery
  :: FromJSON a
  => Query
  -> (a -> action)
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
runQuery (Query steps) = callSupabase steps
-----------------------------------------------------------------------------
-- | Run a query whose answer is not needed.
runQuery_
  :: Query
  -> action
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
runQuery_ (Query steps) = callSupabase_ steps
-----------------------------------------------------------------------------
-- | Run a query, with the count it asked for (a 'Count' in its options).
runQueryCount
  :: FromJSON a
  => Query
  -> (a -> Maybe Int -> action)
  -- ^ Successful: the rows, and the count
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
runQueryCount (Query steps) successful =
  callSupabaseWith steps $ \answer ->
    fmap (\rows -> successful rows (answerCount answer)) <$> decodeJSVal (answerData answer)
-----------------------------------------------------------------------------
-- | Run a query for its count only:
--
-- @
-- runCount (from "todos" & selectWith defaultFetchOptions { foCount = Just Exact, foHead = Just True } "*")
-- @
runCount
  :: Query
  -> (Int -> action)
  -- ^ Successful: the count
  -> (SupabaseError -> action)
  -- ^ Errorful, also when the query asked for no count
  -> Effect parent props model action
runCount (Query steps) successful =
  callSupabaseWith steps $ \answer -> pure $
    case answerCount answer of
      Just n -> Right (successful n)
      Nothing -> Left (supabaseError "the query asked for no count: give its options a Count")
-----------------------------------------------------------------------------
-- | Set a field of an options object only when it has a value: supabase-js
-- takes a missing option for its default, but null for a value.
setJust :: ToJSVal a => MisoString -> Maybe a -> Miso.DSL.Object -> IO ()
setJust key value o = forM_ value $ \v -> setProp key v o
-----------------------------------------------------------------------------
-- | How to count the rows: exactly (@COUNT(*)@), with Postgres' statistics
-- (planned), or exactly when there are few (estimated).
data Count = Exact | Planned | Estimated
  deriving (Show, Eq)
-----------------------------------------------------------------------------
instance ToJSVal Count where
  toJSVal = \case
    Exact -> toJSVal ("exact" :: MisoString)
    Planned -> toJSVal ("planned" :: MisoString)
    Estimated -> toJSVal ("estimated" :: MisoString)
-----------------------------------------------------------------------------
-- | The options of 'selectWith'.
data FetchOptions
  = FetchOptions
  { foCount :: Maybe Count
  , foHead :: Maybe Bool
  -- ^ Only the count, no rows
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
defaultFetchOptions :: FetchOptions
defaultFetchOptions = FetchOptions Nothing Nothing
-----------------------------------------------------------------------------
instance ToJSVal FetchOptions where
  toJSVal FetchOptions {..} = do
    o <- create
    setJust "count" foCount o
    setJust "head" foHead o
    toJSVal o
-----------------------------------------------------------------------------
-- | The options of 'insertWith'.
data InsertOptions
  = InsertOptions
  { ioCount :: Maybe Count
  , ioDefaultToNull :: Maybe Bool
  -- ^ A column a row leaves out is null (True, the default), or its default
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
defaultInsertOptions :: InsertOptions
defaultInsertOptions = InsertOptions Nothing Nothing
-----------------------------------------------------------------------------
instance ToJSVal InsertOptions where
  toJSVal InsertOptions {..} = do
    o <- create
    setJust "count" ioCount o
    setJust "defaultToNull" ioDefaultToNull o
    toJSVal o
-----------------------------------------------------------------------------
-- | The options of 'upsertWith'.
data UpsertOptions
  = UpsertOptions
  { upCount :: Maybe Count
  , upOnConflict :: Maybe MisoString
  -- ^ The columns of a unique constraint (comma separated), when not the
  -- primary key
  , upIgnoreDuplicates :: Maybe Bool
  -- ^ Leave a row that is there already as it is
  , upDefaultToNull :: Maybe Bool
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
defaultUpsertOptions :: UpsertOptions
defaultUpsertOptions = UpsertOptions Nothing Nothing Nothing Nothing
-----------------------------------------------------------------------------
instance ToJSVal UpsertOptions where
  toJSVal UpsertOptions {..} = do
    o <- create
    setJust "count" upCount o
    setJust "onConflict" upOnConflict o
    setJust "ignoreDuplicates" upIgnoreDuplicates o
    setJust "defaultToNull" upDefaultToNull o
    toJSVal o
-----------------------------------------------------------------------------
-- | The options of 'updateWith'.
newtype UpdateOptions
  = UpdateOptions
  { uoCount :: Maybe Count
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
defaultUpdateOptions :: UpdateOptions
defaultUpdateOptions = UpdateOptions Nothing
-----------------------------------------------------------------------------
instance ToJSVal UpdateOptions where
  toJSVal UpdateOptions {..} = do
    o <- create
    setJust "count" uoCount o
    toJSVal o
-----------------------------------------------------------------------------
-- | The options of 'deleteWith'.
newtype DeleteOptions
  = DeleteOptions
  { doCount :: Maybe Count
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
defaultDeleteOptions :: DeleteOptions
defaultDeleteOptions = DeleteOptions Nothing
-----------------------------------------------------------------------------
instance ToJSVal DeleteOptions where
  toJSVal DeleteOptions {..} = do
    o <- create
    setJust "count" doCount o
    toJSVal o
-----------------------------------------------------------------------------
-- | The options of 'rpcWith'.
data RpcOptions
  = RpcOptions
  { roCount :: Maybe Count
  , roHead :: Maybe Bool
  -- ^ Only the count, no rows
  , roGet :: Maybe Bool
  -- ^ Call the function with GET (read-only), not POST
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
defaultRpcOptions :: RpcOptions
defaultRpcOptions = RpcOptions Nothing Nothing Nothing
-----------------------------------------------------------------------------
instance ToJSVal RpcOptions where
  toJSVal RpcOptions {..} = do
    o <- create
    setJust "count" roCount o
    setJust "head" roHead o
    setJust "get" roGet o
    toJSVal o
-----------------------------------------------------------------------------
