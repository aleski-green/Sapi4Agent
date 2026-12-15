module Main (Config, ReadError(..), parseConfig, readQuery, serve, main) where

import Data.Aeson (Value)
import Data.Text (Text)
import Numeric.Natural (Natural)

-- pure code.

newtype Cursor = Cursor Natural
newtype Revision = Revision Text
newtype ByteLimit = ByteLimit Int
newtype PageSize = PageSize Int
newtype Port = Port Int
data Config = Config { root :: FilePath, html :: FilePath, port :: Port, maxBytes :: ByteLimit, pageSize :: PageSize, agentPort :: Maybe Port }
data ReadError = BadRequest | Forbidden | NotFound | MethodNotAllowed | CursorAhead | CorruptLog | TooLarge | Recovering | Unavailable | Internal deriving (Eq, Show)
data Query = Html | Snapshot | Pulse | Slots | Brain | Revisions | Diffs Cursor | Diff Revision Revision
type ResponseBody = Value
data Reply = HtmlReply Text | JsonReply ResponseBody | Receipt Int ResponseBody
data Constants = Constants { trackedFiles :: [FilePath], gitTimeoutMicros :: Int }
constants :: Constants
parseConfig :: [String] -> Either ReadError Config
parseQuery :: Text -> [(Text, Maybe Text)] -> Either ReadError Query
statusCode :: ReadError -> Int

-- io.

readQuery :: Config -> Query -> IO (Either ReadError Reply)
serve :: Config -> IO ()
main :: IO ()
