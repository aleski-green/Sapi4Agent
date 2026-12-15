{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
-- Deterministic filesystem integration tests. No server, worker CLI or LLM is started.
module MutationLogTests where

import qualified Main as S
import Control.Concurrent.Async (mapConcurrently_)
import qualified Control.Exception as E
import Control.Monad
import Data.Aeson
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as L
import qualified Data.Text.Encoding as TE
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import System.Process
import System.Timeout

assert :: Bool -> String -> IO ()
assert yes message = unless yes (fail message)

ok :: IO (Either S.MutationError ()) -> IO ()
ok action = action >>= either (fail . show) pure

bytes :: FilePath -> IO L.ByteString
bytes path = L.fromStrict <$> B.readFile path

history :: FilePath -> IO [S.MutationRecord]
history root = B.readFile (root </> "diffs.jsonl") >>= mapM (either (fail . show) pure . S.decodeRecord . L.fromStrict) . BC.lines

pending :: FilePath -> Integer -> S.MutationRecord -> Maybe L.ByteString -> IO ()
pending root offset record payload = do
  value <- either fail pure (eitherDecode (S.encodeRecord record) :: Either String Value)
  L.writeFile (root </> ".diffs.pending.json") (encode (object
    ["offset" .= offset, "record" .= value, "targetBytes" .= fmap (TE.decodeUtf8 . L.toStrict) payload]))

runCase :: String -> (FilePath -> IO ()) -> IO Bool
runCase name action = do
  result <- E.try (S.withScratch $ \root -> do
    completed <- timeout 20000000 (action root)
    assert (completed == Just ()) "test timed out")
  case result of
    Left (err :: E.SomeException) -> putStrLn ("FAIL " ++ name ++ ": " ++ show err) >> pure False
    Right () -> putStrLn ("PASS " ++ name) >> pure True

cases :: [(String, FilePath -> IO ())]
cases =
  [ ("add/null/replace/delete and semantic no-op bytes", \root -> do
      let cfg = S.mutationConfig root; file = root </> "ontology.json"
      ok (S.commitFile cfg "ontology.json" "null")
      ok (S.commitFile cfg "ontology.json" "  null\n")
      actual <- bytes file
      assert (actual == "null") "no-op rewrote original bytes"
      ok (S.commitFile cfg "ontology.json" "{\"a\":1}")
      ok (S.deleteFile cfg "ontology.json")
      ok (S.deleteFile cfg "ontology.json")
      entries <- history root
      assert (map S.mutationSequenceNumber entries == [1,2,3]) "wrong sequence"
      assert (map (S.mutationPresent . S.mutationBefore) entries == [False,True,True]) "absence/null conflated"
      assert (map S.mutationReplacement entries == [Just Null,Just (object ["a" .= (1::Int)]),Nothing]) "wrong values"
      exists <- doesFileExist file
      assert (not exists) "delete left target")
  , ("all five stores are recorded; source writes stay untracked", \root -> do
      forM_ (S.mutationTrackedFiles S.mutationConstants) $ \name -> S.writeMutable (root </> name) "{}"
      S.atomic (root </> "brain.hs") "module Brain where"
      createDirectory (root </> "sapps")
      S.atomic (root </> "sapps" </> "state.json") "{}"
      nestedLog <- doesFileExist (root </> "sapps" </> "diffs.jsonl")
      entries <- history root
      assert (map S.mutationFileName entries == S.mutationTrackedFiles S.mutationConstants && not nestedLog) "missing store or source logged")
  , ("invalid/oversized/forbidden writes preserve target and history", \root -> do
      let cfg = S.MutationConfig root (S.MutationByteLimit 64)
      ok (S.commitFile cfg "state.json" "{}")
      old <- bytes (root </> "diffs.jsonl")
      forM_ [("state.json","{bad",S.InvalidJson), ("state.json",L.replicate 65 32,S.TooLarge),
             ("../escape.json","{}",S.Forbidden)] $ \(name,payload,err) -> do
        result <- S.commitFile cfg name payload
        assert (result == Left err) "wrong rejection"
      now <- bytes (root </> "diffs.jsonl")
      target <- bytes (root </> "state.json")
      assert (now == old && target == "{}") "rejection modified data")
  , ("recovery at prepared/replaced/partial/complete append phases", \root ->
      forM_ [0..3::Int] $ \phase -> do
        let dir = root </> show phase; cfg = S.mutationConfig dir
            r = S.MutationRecord 1 "1" 0 "state.json" (S.MutationPriorValue False Null) (Just (Bool True))
        createDirectory dir
        pending dir 0 r (Just "true")
        when (phase >= 1) (L.writeFile (dir </> "state.json") "true")
        when (phase >= 2) (L.writeFile (dir </> "diffs.jsonl") (if phase == 2 then L.take 17 (S.mutationLine r) else S.mutationLine r))
        ok (S.recover cfg)
        ok (S.recover cfg)
        actual <- bytes (dir </> "state.json")
        entries <- history dir
        remains <- doesFileExist (dir </> ".diffs.pending.json")
        assert (actual == "true" && entries == [r] && not remains) "recovery duplicated or lost data")
  , ("recovery uses existing log offset and preserves its prefix", \root -> do
      let cfg = S.mutationConfig root
      ok (S.commitFile cfg "state.json" "null")
      prefix <- bytes (root </> "diffs.jsonl")
      let r = S.MutationRecord 2 "2" 0 "state.json" (S.MutationPriorValue True Null) (Just (Bool False))
      pending root (fromIntegral (L.length prefix)) r (Just "false")
      L.appendFile (root </> "diffs.jsonl") (L.take 9 (S.mutationLine r))
      ok (S.recover cfg)
      actual <- bytes (root </> "diffs.jsonl")
      assert (actual == prefix <> S.mutationLine r) "prefix damaged")
  , ("delete recovery after file removal", \root -> do
      let cfg = S.mutationConfig root
      ok (S.commitFile cfg "state.json" "null")
      prefix <- bytes (root </> "diffs.jsonl")
      let r = S.MutationRecord 2 "2" 0 "state.json" (S.MutationPriorValue True Null) Nothing
      pending root (fromIntegral (L.length prefix)) r Nothing
      removeFile (root </> "state.json")
      ok (S.recover cfg)
      ok (S.recover cfg)
      entries <- history root
      assert (length entries == 2 && last entries == r) "delete recovery failed")
  , ("loadStore recovers the journal before reading state", \root -> do
      let sessions = object ["fixture" .= ("restored"::String)]
          value = object ["calls" .= ([]::[Value]), "sessions" .= sessions]
          r = S.MutationRecord 1 "1" 0 "state.json" (S.MutationPriorValue False Null) (Just value)
      pending root 0 r (Just (encode value))
      loaded <- S.loadStore root
      entries <- history root
      assert (S.sessions loaded == sessions && entries == [r]) "state read before recovery")
  , ("conflicting tail fails closed", \root -> do
      let cfg = S.mutationConfig root
          r = S.MutationRecord 1 "1" 0 "state.json" (S.MutationPriorValue False Null) (Just (Bool True))
      pending root 0 r (Just "true")
      L.writeFile (root </> "diffs.jsonl") "unrelated\n"
      journal <- bytes (root </> ".diffs.pending.json")
      result <- S.recover cfg
      after <- bytes (root </> ".diffs.pending.json")
      logBytes <- bytes (root </> "diffs.jsonl")
      target <- doesFileExist (root </> "state.json")
      assert (result == Left S.CorruptLog && journal == after && logBytes == "unrelated\n" && not target) "corruption changed data")
  , ("journal payload must match its record", \root -> do
      let cfg = S.mutationConfig root
          r = S.MutationRecord 1 "1" 0 "state.json" (S.MutationPriorValue False Null) (Just (Bool True))
      pending root 0 r (Just "false")
      result <- S.recover cfg
      target <- doesFileExist (root </> "state.json")
      assert (result == Left S.CorruptJournal && not target) "mismatched payload accepted")
  , ("invalid complete logs and orphan partial tails fail closed", \root ->
      forM_ ["garbage\n", "{"] $ \bad -> do
        L.writeFile (root </> "diffs.jsonl") bad
        result <- S.commitFile (S.mutationConfig root) "state.json" "{}"
        actual <- bytes (root </> "diffs.jsonl")
        assert (result == Left S.CorruptLog && actual == bad) "bad history overwritten")
  , ("symlink target/log/journal/lock rejected", \root ->
      forM_ ["state.json","diffs.jsonl",".diffs.pending.json",".diffs.lock"] $ \name -> do
        let dir = root </> ("case-" ++ name); outside = root </> ("outside-" ++ name)
        createDirectory dir
        B.writeFile outside "null"
        createFileLink outside (dir </> name)
        result <- S.commitFile (S.mutationConfig dir) "state.json" "{}"
        actual <- B.readFile outside
        assert (result == Left S.Forbidden && actual == "null") "symlink followed")
  , ("thread writers serialize", \root -> do
      mapConcurrently_ (\n -> ok (S.commitFile (S.mutationConfig root) "events.json" (encode n))) [1..24::Int]
      entries <- history root
      assert (map S.mutationSequenceNumber entries == [1..24]) "concurrent records lost"
      forM_ (zip entries (drop 1 entries)) $ \(a,b) ->
        assert (Just (S.mutationValue (S.mutationBefore b)) == S.mutationReplacement a) "stale before value")
  , ("process writers serialize", \root -> do
      exe <- getExecutablePath
      mapConcurrently_ (\n -> do
        (code,_,err) <- readProcessWithExitCode exe ["--write",root,show n] ""
        assert (code == ExitSuccess) err) [1..8::Int]
      entries <- history root
      assert (map S.mutationSequenceNumber entries == [1..8]) "process writes lost")
  , ("existing persist and rollback paths emit compensating history", \root -> do
      S.persist root S.emptyStore S.emptyStore
      entries <- history root
      assert (map S.mutationFileName entries == ["state.json"]) "persist bypassed logging"
      L.writeFile (root </> ".pending.json") (encode (object
        ["phase" .= ("prepared"::String), "undo" .= object ["state.json" .= Null], "episodeOffset" .= Null]))
      S.replay root
      after <- history root
      target <- doesFileExist (root </> "state.json")
      assert (length after == 2 && S.mutationReplacement (last after) == Nothing && not target) "rollback deletion bypassed logging")
  , ("failed second store restores the first store through existing rollback", \root -> do
      S.persist root S.emptyStore S.emptyStore
      S.writeMutable (root </> "ontology.json") "{}"
      createDirectory (root </> "anticipatory.json")
      let entry = object ["id" .= ("fixture"::String), "revision" .= (1::Int),
                         "parent" .= object ["parent_id" .= ("self"::String), "parent_type" .= ("sapi"::String)],
                         "value" .= object []]
          proposed = S.emptyStore { S.memory = S.change "preferences" (toJSON [entry])
            (S.change "anticipatory" (toJSON [entry]) (S.memory S.emptyStore)) }
      result <- E.try (S.persist root S.emptyStore proposed) :: IO (Either E.IOException ())
      assert (either (const True) (const False) result) "blocked replacement unexpectedly succeeded"
      restored <- bytes (root </> "ontology.json")
      entries <- history root
      journal <- doesFileExist (root </> ".pending.json")
      diffJournal <- doesFileExist (root </> ".diffs.pending.json")
      assert (restored == "{}" && length entries == 4 && not journal && not diffJournal) "failed write prevented compensation")
  , ("bounded scanner handles multiple chunks and oversized lines", \root -> do
      let cfg = S.mutationConfig root
      ok (S.commitFile cfg "state.json" (encode (replicate 70000 'x')))
      ok (S.commitFile cfg "state.json" "null")
      entries <- history root
      assert (length entries == 2) "chunk boundary broke history"
      L.writeFile (root </> "diffs.jsonl") (L.replicate 5000 120)
      result <- S.recover (S.MutationConfig root (S.MutationByteLimit 64))
      assert (result == Left S.CorruptLog) "unbounded line accepted")
  ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--write",root,value] -> ok (S.commitFile (S.mutationConfig root) "state.json" (encode value))
    [] -> do
      results <- mapM (uncurry runCase) cases
      putStrLn (show (length (filter id results)) ++ "/" ++ show (length results) ++ " passed; no LLM calls")
      unless (and results) exitFailure
    _ -> die "usage: MutationLogTests"
