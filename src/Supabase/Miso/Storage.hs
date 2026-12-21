-----------------------------------------------------------------------------
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}
{-# LANGUAGE LambdaCase        #-}
-----------------------------------------------------------------------------
-- | Storage: buckets, and the files in them: upload, download, list, copy,
-- move and remove them, and make URLs for them, public or signed.
--
-- @
-- -- supabase.storage.from('avatars').upload('me.png', file, { upsert: true })
-- uploadFile "avatars" "me.png" file (object [ "upsert" .= True ]) Uploaded Failed
--
-- -- supabase.storage.from('avatars').createSignedUrl('me.png', 60)
-- createSignedUrl "avatars" "me.png" 60 GotUrl Failed
-- @
--
-- A file to upload is a 'File' (from an @\<input type="file"\>@, say), and
-- a download answers one.  What supabase-js answers as an object (a bucket,
-- an uploaded file's path, a URL) is a 'Value'.
-----------------------------------------------------------------------------
module Supabase.Miso.Storage
  ( -- * Functions
    createBucket
  , getBucket
  , listBuckets
  , updateBucket
  , deleteBucket
  , emptyBucket
  , uploadFile
  , downloadFile
  , listAllFiles
  , replaceFile
  , moveFile
  , copyFile
  , deleteFiles
  , createSignedUrl
  , createSignedUrls
  , createSignedUploadUrl
  , uploadToSignedUrl
  , getPublicUrl
  , fileExists
  , fileInfo
  , listFilesV2
    -- * Types
  , BucketOptions(..)
  , SortBy
  , sortColumn
  , sortOrder
  , SearchOptions
  , listLimit
  , listOffset
  , listSearch
  , listSortBy
  ) where
-----------------------------------------------------------------------------
import           Control.Applicative
import qualified Data.Map.Strict as M
import           Data.Map.Strict (Map)
import           Data.Foldable (forM_)
-----------------------------------------------------------------------------
import           Miso hiding ((<#))
import           Miso.JSON
-----------------------------------------------------------------------------
import           Supabase.Miso.Core
-----------------------------------------------------------------------------
data BucketOptions
  = BucketOptions
  { boPublic :: Bool
  , boAllowedMimeTypes :: [MisoString]
  , boFileSizeLimit :: Int
  } deriving (Show, Eq)
-----------------------------------------------------------------------------
instance ToJSVal BucketOptions where
  toJSVal BucketOptions {..} = do
    o <- create
    set "public" boPublic o
    set "allowedMimeTypes" boAllowedMimeTypes o
    set "fileSizeLimit" boFileSizeLimit o
    toJSVal o
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-createbucket
createBucket
  :: MisoString
  -- ^ Bucket identifier
  -> BucketOptions
  -> (Value -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
createBucket args bucketOptions =
  callSupabase [ Get "storage", method "createBucket" (args, bucketOptions) ]
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-getbucket
getBucket
  :: MisoString
  -- ^ Bucket identifier
  -> (Value -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
getBucket args =
  callSupabase [ Get "storage", method "getBucket" [args] ]
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-listbuckets
listBuckets
  :: ([Value] -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
listBuckets =
  callSupabase [ Get "storage", method "listBuckets" () ]
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-updatebucket
updateBucket
  :: MisoString
  -- ^ Bucket identifier
  -> BucketOptions
  -> (Value -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
updateBucket args bucketOptions =
  callSupabase [ Get "storage", method "updateBucket" (args, bucketOptions) ]
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-deletebucket
deleteBucket
  :: MisoString
  -- ^ Bucket identifier
  -> (Value -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
deleteBucket args =
  callSupabase [ Get "storage", method "deleteBucket" [args] ]
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-emptybucket
emptyBucket
  :: MisoString
  -- ^ Bucket identifier
  -> (Value -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
emptyBucket args =
  callSupabase [ Get "storage", method "emptyBucket" [args] ]
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-upload
uploadFile
  :: MisoString
  -- ^ Bucket identifier
  -> MisoString
  -- ^ The file name
  -> File
  -- ^ The file to upload
  -> Value
  -- ^ Options
  -> (Value -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
uploadFile bucket fileName file options =
  callSupabase [ Get "storage", method "from" [bucket], method "upload" (fileName, file, options) ]
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-download
downloadFile
  :: MisoString
  -- ^ Bucket identifier
  -> MisoString
  -- ^ The file name
  -> Value
  -- ^ Options
  -> (File -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
downloadFile bucket fileName opts successful =
  callSupabaseWith [ Get "storage", method "from" [bucket], method "download" (fileName, opts) ]
    (\answer -> Right . successful <$> fromJSValUnchecked (answerData answer))
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-list
data SortBy = SortBy
  { _column :: Maybe MisoString
  , _order :: Maybe MisoString
  } 
-----------------------------------------------------------------------------
instance ToJSVal SortBy where
  toJSVal SortBy{..} = do
    o <- create
    forM_ _column $ \x -> set "column" x o
    forM_ _order $ \x -> set "order" x o
    toJSVal o
-----------------------------------------------------------------------------
instance Semigroup SortBy where
  SortBy c1 o1 <> SortBy c2 o2 = SortBy (c2 <|> c1) (o2 <|> o1)
-----------------------------------------------------------------------------
instance Monoid SortBy where
  mempty = SortBy Nothing Nothing
-----------------------------------------------------------------------------
-- | The column to sort by (@name@, @created_at@, ...), and the order
-- (@asc@ or @desc@).
sortColumn, sortOrder :: MisoString -> SortBy
sortColumn x = mempty { _column = Just x }
sortOrder x = mempty { _order = Just x }
-----------------------------------------------------------------------------
data SearchOptions = SearchOptions
  { _limit :: Maybe Int
  , _offset :: Maybe Int
  , _search :: Maybe MisoString
  , _sortBy :: Maybe SortBy
  }
-----------------------------------------------------------------------------
instance ToJSVal SearchOptions where
  toJSVal SearchOptions{..} = do
    o <- create
    forM_ _limit $ \x -> set "limit" x o
    forM_ _offset $ \x -> set "offset" x o
    forM_ _search $ \x -> set "search" x o
    forM_ _sortBy $ \x -> set "sortBy" x o
    toJSVal o
-----------------------------------------------------------------------------
instance Semigroup SearchOptions where
  SearchOptions l1 o1 s1 sb1 <> SearchOptions l2 o2 s2 sb2 =
    SearchOptions (l2 <|> l1) (o2 <|> o1) (s2 <|> s1) (sb2 <|> sb1)
-----------------------------------------------------------------------------
instance Monoid SearchOptions where
  mempty = SearchOptions Nothing Nothing Nothing Nothing
-----------------------------------------------------------------------------
-- | At most this many files, and from which: @listLimit 10 <> listOffset 20@.
listLimit, listOffset :: Int -> SearchOptions
listLimit x = mempty { _limit = Just x }
listOffset x = mempty { _offset = Just x }
-----------------------------------------------------------------------------
-- | Only the files whose names have this in them.
listSearch :: MisoString -> SearchOptions
listSearch x = mempty { _search = Just x }
-----------------------------------------------------------------------------
-- | @listSortBy (sortColumn "name" <> sortOrder "desc")@
listSortBy :: SortBy -> SearchOptions
listSortBy x = mempty { _sortBy = Just x }
-----------------------------------------------------------------------------
listAllFiles
  :: MisoString
  -- ^ Bucket identifier
  -> MisoString
  -- ^ The file name
  -> SearchOptions
  -- ^ Options
  -> ([Value] -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Errorful
  -> Effect parent props model action
listAllFiles bucket fileName options =
  callSupabase [ Get "storage", method "from" [bucket], method "list" (fileName, options) ]
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-list
replaceFile
  :: MisoString
  -- ^ Bucket identifier
  -> MisoString
  -- ^ The file name
  -> File
  -- ^ The file to upload
  -> Value
  -- ^ Options
  -> (Value -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
replaceFile bucket fileName file options =
  callSupabase [ Get "storage", method "from" [bucket], method "update" (fileName, file, options) ]
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-move
moveFile
  :: MisoString
  -- ^ Bucket identifier
  -> MisoString
  -- ^ Target file
  -> MisoString
  -- ^ New file
  -> Value
  -- ^ Options
  -> (Value -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
moveFile bucket target destination opts =
  callSupabase [ Get "storage", method "from" [bucket], method "move" (target, destination, opts) ]
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-copy
copyFile
  :: MisoString
  -- ^ Bucket identifier
  -> MisoString
  -- ^ Target file
  -> MisoString
  -- ^ New file
  -> Value
  -- ^ Options
  -> (Value -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
copyFile bucket target destination opts =
  callSupabase [ Get "storage", method "from" [bucket], method "copy" (target, destination, opts) ]
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-remove
deleteFiles
  :: MisoString
  -- ^ Bucket identifier
  -> [MisoString]
  -- ^ Files to remove
  -> (Value -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
deleteFiles bucket files =
  callSupabase [ Get "storage", method "from" [bucket], method "remove" [files] ]
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-createsignedurl
createSignedUrl
  :: MisoString
  -- ^ Bucket identifier
  -> MisoString
  -- ^ File to sign
  -> Int
  -- ^ Expiration time
  -> (Value -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
createSignedUrl bucket file expiry =
  callSupabase [ Get "storage", method "from" [bucket], method "createSignedUrl" (file, expiry) ]
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-createsignedurls
createSignedUrls
  :: MisoString
  -- ^ Bucket identifier
  -> [MisoString]
  -- ^ Files to sign
  -> Int
  -- ^ Expiration time
  -> (Value -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
createSignedUrls bucket files expiry =
  callSupabase [ Get "storage", method "from" [bucket], method "createSignedUrls" (files, expiry) ]
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-createsigneduploadurl
createSignedUploadUrl
  :: MisoString
  -- ^ Bucket identifier
  -> MisoString
  -- ^ File to upload
  -> Value
  -- ^ Options
  -> (Value -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
createSignedUploadUrl bucket file opts =
  callSupabase [ Get "storage", method "from" [bucket], method "createSignedUploadUrl" (file, opts) ]
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-uploadtosignedurl
uploadToSignedUrl
  :: MisoString
  -- ^ Bucket identifier
  -> MisoString
  -- ^ File name
  -> MisoString
  -- ^ Token
  -> File
  -- ^ File to upload
  -> Value
  -- ^ Options
  -> (Value -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
uploadToSignedUrl bucket fileName token file opts =
  callSupabase [ Get "storage", method "from" [bucket], method "uploadToSignedUrl" (fileName, token, file, opts) ]
-----------------------------------------------------------------------------
-- | https://supabase.com/docs/reference/javascript/file-buckets-getpublicurl
getPublicUrl
  :: MisoString
  -- ^ Bucket identifier
  -> MisoString
  -- ^ File name
  -> Value
  -- ^ Options
  -> (Value -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
getPublicUrl bucket fileName opts =
  callSupabase [ Get "storage", method "from" [bucket], method "getPublicUrl" (fileName, opts) ]
-----------------------------------------------------------------------------
-----------------------------------------------------------------------------
-- | Whether there is a file at the path.
-- https://supabase.com/docs/reference/javascript/file-buckets-exists
fileExists
  :: MisoString
  -- ^ Bucket identifier
  -> MisoString
  -- ^ The file name
  -> (Bool -> action)
  -- ^ Successful
  -> (SupabaseError -> action)
  -- ^ Errorful: another error than a missing file (a missing bucket, ...)
  -> Effect parent props model action
fileExists bucket path successful errorful = withSink $ \sink ->
  runSteps [ Get "storage", method "from" [bucket], method "exists" [path] ] >>= \case
    Right _ -> sink (successful True)
    -- supabase-js answers false, with the error, for a missing file: the
    -- code NoSuchKey, or a 404 with no code (the glue makes the status
    -- the code then); it throws for another (NoSuchBucket, ...)
    Left err
      | errCode err == Just "NoSuchKey" -> sink (successful False)
      | errStatus err == Just 404 && errCode err `elem` [Nothing, Just "404"] -> sink (successful False)
      | otherwise -> sink (errorful err)
-----------------------------------------------------------------------------
-- | A file's details: its size, content type, metadata, ...
-- https://supabase.com/docs/reference/javascript/file-buckets-info
fileInfo
  :: MisoString
  -- ^ Bucket identifier
  -> MisoString
  -- ^ The file name
  -> Value
  -- ^ Options (@versionId@)
  -> (Value -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
fileInfo bucket path opts =
  callSupabase [ Get "storage", method "from" [bucket], method "info" (path, opts) ]
-----------------------------------------------------------------------------
-- | The files and folders under a prefix, a page at a time (@cursor@,
-- @limit@, @prefix@, @with_delimiter@, @sortBy@): the answer has
-- @objects@, @folders@, @hasNext@ and @nextCursor@.
-- https://supabase.com/docs/reference/javascript/file-buckets-listv2
listFilesV2
  :: MisoString
  -- ^ Bucket identifier
  -> Value
  -- ^ Options
  -> (Value -> action)
  -- ^ Response
  -> (SupabaseError -> action)
  -- ^ Error case
  -> Effect parent props model action
listFilesV2 bucket opts =
  callSupabase [ Get "storage", method "from" [bucket], method "listV2" [opts] ]
-----------------------------------------------------------------------------
