{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Network.HTTP.Env.OptParse.DurationSpec (spec) where

import Autodocodec (parseJSONViaCodec, toJSONViaCodec)
import qualified Data.Aeson as JSON
import Data.Aeson.Types (parseEither)
import Data.GenValidity.Time ()
import Data.Time (NominalDiffTime)
import Network.HTTP.Env.OptParse.Duration
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "formatDuration" $ do
    it "formats zero in seconds" $
      formatDuration (Duration 0) `shouldBe` "0s"
    it "formats seconds" $
      formatDuration (Duration 30) `shouldBe` "30s"
    it "formats a minute less a second in seconds" $
      formatDuration (Duration 59) `shouldBe` "59s"
    it "formats minutes" $
      formatDuration (Duration 120) `shouldBe` "2m"
    it "formats what no minute divides in seconds" $
      formatDuration (Duration 3599) `shouldBe` "3599s"
    it "formats a fraction of a second exactly" $
      formatDuration (Duration 0.1) `shouldBe` "0.1s"
    it "formats hours" $
      formatDuration (Duration 7200) `shouldBe` "2h"
    it "formats what no hour divides in the largest unit that does" $
      formatDuration (Duration 5400) `shouldBe` "90m"
    it "formats days" $
      formatDuration (Duration 172800) `shouldBe` "2d"
    it "formats weeks" $
      formatDuration (Duration 1209600) `shouldBe` "2w"
    it "formats months" $
      formatDuration (Duration 5184000) `shouldBe` "2M"
    it "formats each unit from the moment it is filled once" $
      map (formatDuration . Duration) [60, 3600, 86400, 604800, 2592000]
        `shouldBe` ["1m", "1h", "1d", "1w", "1M"]

  describe "renderDurationParseError" $
    it "renders each error" $
      map
        renderDurationParseError
        [ DurationParseErrorMustStartWithNumber,
          DurationParseErrorInvalidNumber,
          DurationParseErrorUnknownUnit "x"
        ]
        `shouldBe` [ "Duration must start with a number",
                     "Invalid number",
                     "Unknown duration unit: x. Valid units: s, m, h, d, w, M, seconds, minutes, hours, days, weeks, months"
                   ]

  describe "parseDuration" $ do
    it "parses plain numbers as seconds" $
      parseDuration "3600" `shouldBe` Right (Duration 3600)
    it "parses s suffix" $
      parseDuration "30s" `shouldBe` Right (Duration 30)
    it "parses m suffix" $
      parseDuration "5m" `shouldBe` Right (Duration 300)
    it "parses h suffix" $
      parseDuration "2h" `shouldBe` Right (Duration 7200)
    it "parses d suffix" $
      parseDuration "7d" `shouldBe` Right (Duration 604800)
    it "parses w suffix" $
      parseDuration "2w" `shouldBe` Right (Duration 1209600)
    it "parses M suffix" $
      parseDuration "3M" `shouldBe` Right (Duration 7776000)
    it "parses 'seconds' word" $
      parseDuration "30 seconds" `shouldBe` Right (Duration 30)
    it "parses 'minutes' word" $
      parseDuration "5 minutes" `shouldBe` Right (Duration 300)
    it "parses 'hours' word" $
      parseDuration "2 hours" `shouldBe` Right (Duration 7200)
    it "parses 'days' word" $
      parseDuration "7 days" `shouldBe` Right (Duration 604800)
    it "parses 'weeks' word" $
      parseDuration "2 weeks" `shouldBe` Right (Duration 1209600)
    it "parses 'months' word" $
      parseDuration "3 months" `shouldBe` Right (Duration 7776000)
    it "parses words case-insensitively" $
      parseDuration "2 Hours" `shouldBe` Right (Duration 7200)
    it "parses with spaces" $
      parseDuration "90 d" `shouldBe` Right (Duration 7776000)
    it "parses decimals" $
      parseDuration "1.5h" `shouldBe` Right (Duration 5400)
    it "fails on input without a number" $
      parseDuration "days" `shouldBe` Left DurationParseErrorMustStartWithNumber
    it "fails on a number that does not read" $
      parseDuration "1.2.3s" `shouldBe` Left DurationParseErrorInvalidNumber
    it "fails on invalid unit" $
      parseDuration "10x" `shouldBe` Left (DurationParseErrorUnknownUnit "x")

  describe "roundtrip" $ do
    it "format-parse-format re-renders identically" $
      forAllValid $ \(seconds :: NominalDiffTime) -> do
        let rendered = formatDuration (Duration (abs seconds))
        fmap formatDuration (parseDuration rendered) `shouldBe` Right rendered

    let unitBoundaryTest duration =
          it (unwords ["roundtrips the exact unit boundary", show duration]) $
            parseDuration (formatDuration duration) `shouldBe` Right duration
    unitBoundaryTest (Duration 0)
    unitBoundaryTest (Duration 60)
    unitBoundaryTest (Duration 3600)
    unitBoundaryTest (Duration 86400)
    unitBoundaryTest (Duration 604800)
    unitBoundaryTest (Duration 2592000)

  describe "codec" $ do
    it "decodes what it encodes" $
      forAllValid $ \(seconds :: NominalDiffTime) ->
        let duration = Duration (abs seconds)
         in parseEither (parseJSONViaCodec @Duration) (toJSONViaCodec duration) `shouldBe` Right duration
    it "decodes a duration with a unit" $
      parseEither (parseJSONViaCodec @Duration) (JSON.String "5m") `shouldBe` Right (Duration 300)
    it "decodes a whole number of seconds" $
      parseEither (parseJSONViaCodec @Duration) (JSON.Number 90) `shouldBe` Right (Duration 90)
    it "refuses a string that is not a duration" $
      case parseEither (parseJSONViaCodec @Duration) (JSON.String "soon") of
        Left _ -> pure ()
        Right d -> expectationFailure (unwords ["parsed", show d])
    it "encodes as a duration with a unit" $
      toJSONViaCodec (Duration 7200) `shouldBe` JSON.String "2h"
