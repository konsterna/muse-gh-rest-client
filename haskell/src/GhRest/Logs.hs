{-# LANGUAGE OverloadedStrings #-}

-- | Pure core for Actions log downloads: ZIP extraction, payload
-- classification, jobs-response parsing, and failed-step selection.
--
-- A run's logs come as a ZIP whose entries are one combined file
-- per job at the root (@0_\<job name\>.txt@) plus one file per step
-- under a per-job directory (@\<job name\>\/\<step number\>_\<step
-- name\>.txt@, and a @system.txt@). A single job's logs come as one
-- plain-text file instead. The failed-only selection matches the
-- ZIP's step files against the steps the jobs API reports as
-- @failure@ or @timed_out@ — the same information
-- @gh run view --log-failed@ filters by.
module GhRest.Logs
  ( LogEntry (..),
    LogPayload (..),
    JobStep (..),
    JobSteps (..),
    extractZipEntries,
    classifyPayload,
    parseRunJobs,
    parseJob,
    failedSteps,
    parseStepEntryName,
    selectPrintableEntries,
    selectFailedEntries,
    selectJobFailedEntries,
    renderEntries,
  )
where

import qualified Codec.Archive.Zip as Zip
import Control.Applicative ((<|>))
import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isDigit)
import Data.Maybe (isJust, mapMaybe)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Vector as V

import GhRest.Error (ClientError (..))

-- ---------------------------------------------------------------------------
-- Log payloads

data LogEntry = LogEntry
  { leName :: Text,
    leContent :: ByteString
  }
  deriving (Eq, Show)

data LogPayload
  = ZipPayload [LogEntry]
  | TextPayload ByteString
  deriving (Eq, Show)

-- | Extract every file of a ZIP archive, in archive order.
extractZipEntries :: ByteString -> Either ClientError [LogEntry]
extractZipEntries raw = case Zip.toArchiveOrFail (BL.fromStrict raw) of
  Left err ->
    Left (ParseProblem ("log payload was not a valid zip archive: " <> T.pack err))
  Right archive ->
    Right
      [ LogEntry
          (T.pack (Zip.eRelativePath entry))
          (BL.toStrict (Zip.fromEntry entry))
        | entry <- Zip.zEntries archive
      ]

-- | A payload starting with the ZIP local-file magic is an
-- archive; anything else is a plain-text log.
classifyPayload :: ByteString -> Either ClientError LogPayload
classifyPayload raw
  | "PK\ETX\EOT" `BS.isPrefixOf` raw = ZipPayload <$> extractZipEntries raw
  | otherwise = Right (TextPayload raw)

-- | The entries worth printing for a whole run: the per-step files
-- (and @system.txt@) under each job directory. The root-level
-- combined per-job files duplicate them and are dropped. But some
-- archives arrive degraded — only the combined files and
-- @system.txt@, no per-step files at all (observed live for
-- stroke run 52769364464) — and then everything in the archive is
-- printed, combined files included.
selectPrintableEntries :: [LogEntry] -> [LogEntry]
selectPrintableEntries entries
  | any (isJust . parseStepEntryName . leName) entries =
      filter
        (\entry -> "/" `T.isInfixOf` leName entry && not ("/" `T.isSuffixOf` leName entry))
        entries
  | otherwise = entries

-- | Frame each entry with a header line, in order, ensuring every
-- file's text ends with a newline.
renderEntries :: [LogEntry] -> ByteString
renderEntries entries = BS.concat (map renderEntry entries)
  where
    renderEntry entry =
      BS.concat
        [ "===== ",
          TE.encodeUtf8 (leName entry),
          " =====\n",
          leContent entry,
          if BS.null (leContent entry) || BS.last (leContent entry) == 10
            then ""
            else "\n"
        ]

-- ---------------------------------------------------------------------------
-- Jobs responses

data JobStep = JobStep
  { stepNumber :: Int,
    stepName :: Text,
    stepConclusion :: Maybe Text,
    stepStartedAt :: Maybe Text,
    stepCompletedAt :: Maybe Text
  }
  deriving (Eq, Show)

data JobSteps = JobSteps
  { jobName :: Text,
    jobRunId :: Int,
    jobSteps :: [JobStep]
  }
  deriving (Eq, Show)

-- | Parse the @jobs@ array of a run-jobs response.
parseRunJobs :: Value -> Either ClientError [JobSteps]
parseRunJobs value = case value of
  Object o -> case KM.lookup (Key.fromText "jobs") o of
    Just (Array jobs) -> traverse parseJob (V.toList jobs)
    _ -> Left (ParseProblem "run jobs response had no \"jobs\" array")
  _ -> Left (ParseProblem "run jobs response was not a JSON object")

-- | Parse one job object (also the single-job response shape).
parseJob :: Value -> Either ClientError JobSteps
parseJob value = case value of
  Object o -> do
    name <- requiredString o "name"
    runId <- requiredInt o "run_id"
    steps <- case KM.lookup (Key.fromText "steps") o of
      Nothing -> Right []
      Just (Array rawSteps) -> traverse parseStep (V.toList rawSteps)
      Just _ -> Left (ParseProblem "job \"steps\" was not an array")
    Right (JobSteps name runId steps)
  _ -> Left (ParseProblem "job was not a JSON object")

parseStep :: Value -> Either ClientError JobStep
parseStep value = case value of
  Object o -> do
    number <- requiredInt o "number"
    name <- requiredString o "name"
    Right
      ( JobStep
          number
          name
          (optionalStringField o "conclusion")
          (optionalStringField o "started_at")
          (optionalStringField o "completed_at")
      )
  _ -> Left (ParseProblem "job step was not a JSON object")

optionalStringField :: KM.KeyMap Value -> Text -> Maybe Text
optionalStringField o key = case KM.lookup (Key.fromText key) o of
  Just (String text) -> Just text
  _ -> Nothing

requiredString :: KM.KeyMap Value -> Text -> Either ClientError Text
requiredString o key = case KM.lookup (Key.fromText key) o of
  Just (String text) -> Right text
  _ -> Left (ParseProblem ("response is missing string field \"" <> key <> "\""))

requiredInt :: KM.KeyMap Value -> Text -> Either ClientError Int
requiredInt o key = case KM.lookup (Key.fromText key) o of
  Just (Number n) -> case toBoundedInteger n of
    Just i -> Right i
    Nothing -> Left (ParseProblem ("response field \"" <> key <> "\" was out of range"))
  _ -> Left (ParseProblem ("response is missing numeric field \"" <> key <> "\""))

-- | The @(job name, step number)@ pairs whose steps failed
-- (@failure@ or @timed_out@ conclusions).
failedSteps :: JobSteps -> [(Text, Int)]
failedSteps job =
  [ (jobName job, stepNumber step)
    | step <- jobSteps job,
      stepConclusion step == Just "failure" || stepConclusion step == Just "timed_out"
  ]

-- ---------------------------------------------------------------------------
-- Step-entry selection

-- | Parse a step-file entry name, @\<job\>\/\<number\>_\<step\>.txt@,
-- into its job name and step number. Combined files, @system.txt@,
-- and anything else do not parse.
parseStepEntryName :: Text -> Maybe (Text, Int)
parseStepEntryName name = case T.break (== '/') name of
  (job, rest)
    | not (T.null job),
      Just afterSlash <- T.stripPrefix "/" rest,
      T.isSuffixOf ".txt" afterSlash ->
        case T.break (== '_') afterSlash of
          (digits, remainder)
            | not (T.null digits),
              T.length digits <= 9,
              T.all isDigit digits,
              Just _ <- T.stripPrefix "_" remainder ->
                case reads (T.unpack digits) of
                  [(n, "")] -> Just (job, n)
                  _ -> Nothing
          _ -> Nothing
  _ -> Nothing

-- | The step files belonging to failed steps of any of the jobs.
-- A failed step with no per-step file in the archive (degraded
-- archives carry only the combined per-job files) is sliced out of
-- its job's combined file by the step's start/end timestamps: log
-- lines are timestamp-prefixed, and a line belongs to the step
-- whose window its timestamp — or the latest timestamp before it,
-- for untimestamped continuation lines — falls into.
selectFailedEntries :: [JobSteps] -> [LogEntry] -> [LogEntry]
selectFailedEntries jobs entries = perStep ++ sliced
  where
    failed = concatMap failedSteps jobs
    perStep =
      [ entry
        | entry <- entries,
          Just key <- [parseStepEntryName (leName entry)],
          key `elem` failed
      ]
    covered = mapMaybe (parseStepEntryName . leName) perStep
    uncovered =
      [ (job, step)
        | job <- jobs,
          step <- jobSteps job,
          (jobName job, stepNumber step) `elem` failed,
          (jobName job, stepNumber step) `notElem` covered
      ]
    sliced = mapMaybe sliceOne uncovered
    sliceOne (job, step) = do
      combined <- combinedEntryFor (jobName job) entries
      text <- sliceStepLog step (TE.decodeUtf8With lenientDecode (leContent combined))
      pure
        ( LogEntry
            ( jobName job
                <> "/"
                <> T.pack (show (stepNumber step))
                <> "_"
                <> stepName step
                <> ".txt"
            )
            (TE.encodeUtf8 text)
        )

-- | The root-level combined log file for one job:
-- @\<job index\>_\<job name\>.txt@.
combinedEntryFor :: Text -> [LogEntry] -> Maybe LogEntry
combinedEntryFor name entries = case filter matches entries of
  (entry : _) -> Just entry
  [] -> Nothing
  where
    matches entry =
      let entryName = leName entry
       in not ("/" `T.isInfixOf` entryName) && case T.break (== '_') entryName of
            (index, rest)
              | not (T.null index),
                T.all isDigit index,
                Just fileName <- T.stripPrefix "_" rest ->
                  fileName == name <> ".txt"
            _ -> False

-- | The lines of a combined log belonging to one step, by
-- timestamp window (second granularity, inclusive at both ends).
-- 'Nothing' when the step has no recorded window or no line falls
-- into it.
sliceStepLog :: JobStep -> Text -> Maybe Text
sliceStepLog step text = case (stepStartedAt step, stepCompletedAt step) of
  (Just started, Just completed) ->
    let start = T.take 19 started
        end = T.take 19 completed
        go _ [] = []
        go current (line : rest) =
          let stamp = lineTimestamp line <|> current
              inside = case stamp of
                Just t -> t >= start && t <= end
                Nothing -> False
           in [line | inside] ++ go stamp rest
     in case go Nothing (T.lines text) of
          [] -> Nothing
          ls -> Just (T.intercalate "\n" ls <> "\n")
  _ -> Nothing

-- | The @YYYY-MM-DDTHH:MM:SS@ prefix of a timestamped log line.
lineTimestamp :: Text -> Maybe Text
lineTimestamp line =
  let prefix = T.take 20 line
   in if T.length prefix == 20
        && T.index prefix 4 == '-'
        && T.index prefix 7 == '-'
        && T.index prefix 10 == 'T'
        && T.index prefix 13 == ':'
        && T.index prefix 16 == ':'
        && (T.index prefix 19 == '.' || T.index prefix 19 == 'Z')
        then Just (T.take 19 line)
        else Nothing

-- | The step files belonging to one job's failed steps.
selectJobFailedEntries :: JobSteps -> [LogEntry] -> [LogEntry]
selectJobFailedEntries job = selectFailedEntries [job]
