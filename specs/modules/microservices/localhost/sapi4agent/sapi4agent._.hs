{-# LANGUAGE DeriveGeneric #-}
-- Step 4 declarations for the sapi4agent.hs service.
module Main where

import Control.Concurrent (MVar, ThreadId)
import qualified Control.Exception as E
import Data.Aeson
import qualified Data.Aeson.Key as K
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as L
import Data.String (IsString)
import Data.Text (Text)
import GHC.Generics (Generic)
import Network.HTTP.Types
import qualified Network.Wai as W
import qualified Network.Wai.Handler.Warp as Warp

type J = Value
type Fields = [(K.Key,J)]
data Route = Auto Text | Start Text | Resume Text Text deriving (Eq,Show)
data Call = Call { call_id, request, state, worker :: Text, origin :: Text, parent :: J,
  progress, pending :: [Text], result, session :: Maybe Text } deriving (Generic,Show,Eq)
instance ToJSON Call
instance FromJSON Call
data Store = Store { calls :: [Call], memory, sessions :: J } deriving (Generic,Eq)
instance ToJSON Store
instance FromJSON Store
type Command = (FilePath,[String])
data Runtime = RT { folder, scratch :: FilePath,
  cache :: MVar (Maybe (FilePath,B.ByteString),Maybe Command), store :: MVar Store,
  threads :: MVar [(Text,ThreadId)], wake :: MVar () }
data Failure = Failure Status Text deriving Show
instance E.Exception Failure

-- pure code.
obj :: Fields -> J
field :: J -> K.Key -> J
str :: J -> Text
items :: J -> [J]
change :: K.Key -> J -> J -> J
jsonText :: J -> Text
roles :: [Text]
background :: (Eq a, IsString a) => a -> Bool
done :: (Eq a, IsString a) => a -> Bool
safeId :: Text -> Bool
key :: Text -> Key
routeWorker :: Route -> Text
parseRoute :: Value -> Maybe Route
emptyStore :: Store
getCall :: Text -> Store -> Maybe Call
replace :: Call -> Store -> Store
snapshot :: Call -> J
ref :: Text -> Text -> J
sample :: Call
defaults :: J
has :: Foldable t => Text -> t Text -> Bool
wordsOf :: Text -> [Text]
tokens :: Text -> [Text]
matches :: Text -> Value -> Bool
idleNotice :: Text -> Bool
chooseWorker :: IsString a => Text -> a
revisionTag :: J -> Text
records :: J -> Key -> [J]
revise :: [J] -> Value -> J
merge :: Value -> Value -> J
methods :: [Text]
defaultBrain :: Text -> J -> J
example :: J
isObj :: Value -> Bool
isArray :: Value -> Bool
isText :: Value -> Bool
shape :: (Eq a, IsString a) => a -> Value -> Bool
suffix :: [Char]
packet :: (KeyValue e a, ToJSON v1, ToJSON v2) => v1 -> v2 -> [a]
metadataMark :: Text
protocol :: (Eq a, IsString a) => a -> Text
decodeMsg :: Text -> J
appOpenPath :: (Semigroup a, IsString a) => a -> a
nonempty :: Text -> Maybe Text
respond :: ToJSON a => Status -> [Header] -> a -> W.Response
renderPrompts :: J -> Text
contract :: J

-- io.
jsonIO :: FromJSON a => L.ByteString -> IO a
optionalFile :: FromJSON b => FilePath -> b -> IO b
atomic :: FilePath -> L.ByteString -> IO ()
fresh :: IO Text
millis :: IO Integer
invoke :: (FilePath, [String]) -> Text -> J -> IO Value
verify :: (FilePath, [String]) -> IO ()
compile :: [Char] -> FilePath -> IO String
asCommand :: [Char] -> FilePath -> IO (String, [a])
withScratch :: (FilePath -> IO b) -> IO b
brain :: Runtime -> Text -> Fields -> IO J
replay :: [Char] -> IO ()
loadStore :: [Char] -> IO Store
persist :: FilePath -> Store -> Store -> IO ()
transaction :: Runtime -> (Store -> IO (Store, b)) -> IO b
signal :: Runtime -> IO ()
route :: Runtime -> Store -> Call -> IO (Text, Route, J)
llmharness :: Runtime -> Text -> Maybe Text -> Text -> (Text -> Text -> IO ()) -> IO Text
reject :: Status -> Text -> IO a
requireCall :: Store -> Text -> IO Call
notify :: Runtime -> Text -> Text -> Text -> Text -> IO ()
decodeWorker :: Text -> IO J
appSource :: Runtime -> Value -> IO J
turn :: ToJSON v => Runtime -> Call -> Route -> v -> IO J
track :: [Char] -> String -> IO ()
stage :: KeyValue e a => Runtime -> Value -> IO ([a], IO [Value])
remember :: (ToJSON v1, ToJSON v2, ToJSON v3) => Runtime -> v1 -> Call -> v2 -> v3 -> IO J
finish :: Runtime -> Call -> Either E.SomeException J -> IO ()
launch :: ToJSON v => Runtime -> (Call, Route, v) -> IO ()
pump :: Runtime -> IO b
admit :: Runtime -> Text -> Text -> Text -> IO (Maybe Call)
dispatch :: Runtime -> Call -> IO W.Response
api :: Runtime -> W.Request -> IO W.Response
connectSettings :: [Char] -> IO [((Text, Text), Value)]
readSettings :: FilePath -> IO [((Text, Text), Value)]
loadRoles :: Runtime -> FilePath -> J -> IO J
managedPrompts :: Runtime -> IO J
rolePrompts :: Runtime -> IO J
serve :: FilePath -> Maybe Warp.Port -> IO ()
main :: IO ()
