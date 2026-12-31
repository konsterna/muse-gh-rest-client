{-# LANGUAGE OverloadedStrings #-}

module LogsTests (logsTests) where

-- Test suite for the gh-rest-client (custom.gh-rest connector).
-- Written BEFORE the implementation (strict TDD): the first run must
-- fail because the GhRest.* modules do not exist yet.
--
-- No test touches the network or a real credential: pure-core tests
-- plus client orchestration over a scripted fake transport.

import Data.Aeson (Value (..))
import qualified Data.Text as T
import GhRest.Core (RequestSpec (..), jobLogsRequest, jobRequest, runJobsRequest, runLogsRequest)
import GhRest.Logs
  ( JobStep (..),
    JobSteps (..),
    LogEntry (..),
    LogPayload (..),
    classifyPayload,
    extractZipEntries,
    failedSteps,
    parseJob,
    parseRunJobs,
    parseStepEntryName,
    renderEntries,
    selectFailedEntries,
    selectJobFailedEntries,
    selectPrintableEntries,
  )
import TestSupport

logsTests :: [TestCase]
logsTests =
  [ -- Actions logs: endpoint requests
    withRepo (\r -> eq "run-logs url" "https://api.github.com/repos/konsterna/kvadrat/actions/runs/99/logs" (reqUrl (runLogsRequest r 99))) "run-logs url",
    withRepo (\r -> eq "job-logs url" "https://api.github.com/repos/konsterna/kvadrat/actions/jobs/55/logs" (reqUrl (jobLogsRequest r 55))) "job-logs url",
    withRepo (\r -> eq "run-jobs url" "https://api.github.com/repos/konsterna/kvadrat/actions/runs/99/jobs?per_page=100" (reqUrl (runJobsRequest r 99))) "run-jobs url",
    withRepo (\r -> eq "job url" "https://api.github.com/repos/konsterna/kvadrat/actions/jobs/55" (reqUrl (jobRequest r 55))) "job url",
    -- Actions logs: ZIP extraction and payload classification
    eq
      "zip entries extract in order"
      (Right (map (T.pack . fst) logsZipEntries))
      (entryNames extractedLogs),
    eq
      "zip entry content round-trips"
      (Right "build tests FAILED")
      (fmap (\es -> case filter ((== "Build/2_Run tests.txt") . leName) es of (e : _) -> leContent e; [] -> "") extractedLogs),
    isLeft "zip extraction rejects garbage" (extractZipEntries "this is not a zip"),
    eq "payload classifies zip" (Right True) (fmap isZipPayload (classifyPayload logsZipBytes)),
    eq "payload classifies text" (Right (TextPayload "plain log")) (classifyPayload "plain log"),
    -- Actions logs: jobs parsing and failed-step selection
    eq
      "run jobs parse"
      ( Right
          [ JobSteps
              "Build"
              99
              [ JobStep 1 "Set up job" (Just "success") (Just "2026-12-30T14:24:15Z") (Just "2026-12-30T14:24:16Z"),
                JobStep 2 "Run tests" (Just "failure") (Just "2026-12-30T14:25:00Z") (Just "2026-12-30T14:25:30Z"),
                JobStep 3 "Deploy" (Just "skipped") Nothing Nothing
              ],
            JobSteps
              "Lint"
              99
              [ JobStep 1 "Set up job" (Just "success") (Just "2026-12-30T14:24:15Z") (Just "2026-12-30T14:24:16Z"),
                JobStep 2 "Run lint" (Just "timed_out") (Just "2026-12-30T14:25:00Z") (Just "2026-12-30T14:25:05Z")
              ]
          ]
      )
      (parseRunJobs runJobsFixture),
    eq
      "single job parses"
      ( Right
          ( JobSteps
              "Build"
              99
              [ JobStep 1 "Set up job" (Just "success") (Just "2026-12-30T14:24:15Z") (Just "2026-12-30T14:24:16Z"),
                JobStep 2 "Run tests" (Just "failure") (Just "2026-12-30T14:25:00Z") (Just "2026-12-30T14:25:30Z"),
                JobStep 3 "Deploy" (Just "skipped") Nothing Nothing
              ]
          )
      )
      (parseJob jobFixture),
    isLeft "run jobs rejects non-object" (parseRunJobs (String "nope")),
    eq
      "failed steps collect failure and timed_out"
      (Right [("Build", 2), ("Lint", 2)])
      (fmap (concatMap failedSteps) (parseRunJobs runJobsFixture)),
    eq "step entry name parses" (Just ("Build", 23)) (parseStepEntryName "Build/23_Verify the thing.txt"),
    eq "step entry name rejects combined file" Nothing (parseStepEntryName "0_Build.txt"),
    eq "step entry name rejects system file" Nothing (parseStepEntryName "Build/system.txt"),
    eq "step entry name rejects non-numeric" Nothing (parseStepEntryName "Build/abc_x.txt"),
    eq
      "printable entries drop combined root files"
      ( Right
          [ "Build/1_Set up job.txt",
            "Build/2_Run tests.txt",
            "Build/3_Deploy.txt",
            "Build/system.txt",
            "Lint/1_Set up job.txt",
            "Lint/2_Run lint.txt"
          ]
      )
      (fmap (map leName . selectPrintableEntries) extractedLogs),
    eq
      "failed entries select failed steps only"
      (Right ["Build/2_Run tests.txt", "Lint/2_Run lint.txt"])
      ( do
          jobs <- parseRunJobs runJobsFixture
          map leName . selectFailedEntries jobs <$> extractedLogs
      ),
    eq
      "job failed entries scope to one job"
      (Right ["Build/2_Run tests.txt"])
      ( do
          job <- parseJob jobFixture
          map leName . selectJobFailedEntries job <$> extractedLogs
      ),
    eq
      "render entries frames each file"
      "===== Build/2_Run tests.txt =====\nbuild tests FAILED\n"
      (renderEntries [LogEntry "Build/2_Run tests.txt" "build tests FAILED"]),
    eq
      "printable entries keep everything in a degraded archive"
      ["0_Build.txt", "Build/system.txt"]
      ( map
          leName
          ( selectPrintableEntries
              [ LogEntry "0_Build.txt" "combined build",
                LogEntry "Build/system.txt" "build system"
              ]
          )
      ),
    eq
      "failed entries slice the combined file by step timestamps"
      ( Right
          [ LogEntry
              "Build/2_Run tests.txt"
              "2026-12-30T14:25:10.0000000Z test line one\ncontinuation line\n2026-12-30T14:25:20.0000000Z test FAILED here\n"
          ]
      )
      ( do
          jobs <- parseRunJobs runJobsFixture
          pure
            ( selectFailedEntries
                jobs
                [ LogEntry
                    "0_Build.txt"
                    "2026-12-30T14:24:50.0000000Z setup line\n2026-12-30T14:25:10.0000000Z test line one\ncontinuation line\n2026-12-30T14:25:20.0000000Z test FAILED here\n2026-12-30T14:26:00.0000000Z deploy line\n",
                  LogEntry "Build/system.txt" "build system"
                ]
            )
      )
  ]
