{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -fno-warn-missing-signatures #-}

module Main (main) where

import qualified Data.ByteString.Lazy.Char8 as BL
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.Time
import Data.Time.Zones
import Data.Time.Zones.Internal.PosixTz
import Data.Time.Zones.Read (parseOlson)
import Data.Time.Zones.Types
import Test.Tasty.TH
import Test.Tasty.HUnit

case_utcTZ_is_utc = timeZoneForPOSIX utcTZ 0 @?= utc

case_utcTZ_zero_diff = diffForPOSIX utcTZ 0 @?= 0

case_DB_utc_is_utc = do
  tz <- loadTZFromDB "UTC"
  tz @?= utcTZ

mkLocal y m d hh mm ss
  = LocalTime (fromGregorian y m d) (TimeOfDay hh mm ss)

mkUTC y m d hh mm ss
  = UTCTime (fromGregorian y m d) (timeOfDayToTime $ TimeOfDay hh mm ss)

case_Budapest_LocalToUTC = do
  tz <- loadTZFromDB "Europe/Budapest"
  let zWinter = TimeZone 60 False "CET"
      zSummer = TimeZone 120 True "CEST"
  -- Handle std times:
  localTimeToUTCFull tz (mkLocal 1970 01 01  01 00 00) @?=
    LTUUnique (mkUTC 1970 01 01  00 00 00) zWinter
  localTimeToUTCFull tz (mkLocal 2014 03 23  00 15 15.15) @?=
    LTUUnique (mkUTC 2014 03 22  23 15 15.15) zWinter

  -- Handle time in winter->summer transition:
  localTimeToUTCFull tz (mkLocal 2014 03 30  02 15 15) @?=
    LTUNone (mkUTC 2014 03 30  01 15 15) zWinter
  -- That utc time is acually in dst already:
  localTimeToUTCFull tz (mkLocal 2014 03 30  03 15 15) @?=
    LTUUnique (mkUTC 2014 03 30  01 15 15) zSummer

  -- Handle dst times:
  localTimeToUTCFull tz (mkLocal 2014 04 05  06 07 08.987654321999) @?=
    LTUUnique (mkUTC 2014 04 05  04 07 08.987654321999) zSummer

  -- Handle time in summer->winter transition:
  localTimeToUTCFull tz (mkLocal 2013 10 27  02 15 15) @?=
    LTUAmbiguous (mkUTC 2013 10 27  00 15 15) (mkUTC 2013 10 27  01 15 15)
      zSummer zWinter

-- Local->UTC, test for time zones that stop having DST.
-- Bug reported in #8
case_Moscow_LocalToUTC = do
  tz <- loadTZFromDB "Europe/Moscow"
  let zMoscow = TimeZone 180 False "MSK"
  localTimeToUTCFull tz (mkLocal 2015 11 23  00 00 00) @?=
    LTUUnique (mkUTC 2015 11 22  21 00 00) zMoscow

case_UTC_diffForAbbr = do
  tz <- loadTZFromDB "UTC"
  diffForAbbr tz "UTC" @?= Just 0
  diffForAbbr tz "XYZ" @?= Nothing

case_Paris_diffForAbbr = do
  tz <- loadTZFromDB "Europe/Paris"
  diffForAbbr tz "CET" @?= Just 3600
  diffForAbbr tz "CEST" @?= Just 7200
  diffForAbbr tz "WET" @?= Just 0
  diffForAbbr tz "LMT" @?= Just 561
  diffForAbbr tz "XYZ" @?= Nothing

case_Berlin_hasTzRule = do
  tz <- loadTZFromDB "Europe/Berlin"
  _tzPosixTz tz @?= Just ptz
  where
    h = 3600
    ptz = PosixTz
      { _posixTzStd = PosixZone "CET" (-h)
      , _posixTzDst = Just ( PosixZone "CEST" (-2*h)
                           , TzRule TzRuleM  3 5 0 (2*h)
                           , TzRule TzRuleM 10 5 0 (3*h)
                           )
      }

case_LosAngeles_tzrule = do
  tz <- loadTZFromDB "America/Los_Angeles"

  -- pst -> pdt
  pst @?= timeZoneForUTCTime tz (mkUTC 2077 3 14  9 59 59)
  pdt @?= timeZoneForUTCTime tz (mkUTC 2077 3 14 10  0  0)

  -- pdt -> pst
  pdt @?= timeZoneForUTCTime tz (mkUTC 2077 11 7  8 59 59)
  pst @?= timeZoneForUTCTime tz (mkUTC 2077 11 7  9  0  0)
  where
    pst = TimeZone (-8*60) False "PST"
    pdt = TimeZone (-7*60) True "PDT"

case_Sydney_tzrule = do
  tz <- loadTZFromDB "Australia/Sydney"

  -- aedt -> aest
  aedt @?= timeZoneForUTCTime tz (mkUTC 2077 4 3 15 59 59)
  aest @?= timeZoneForUTCTime tz (mkUTC 2077 4 3 16  0  0)

  -- aest -> aedt
  aest @?= timeZoneForUTCTime tz (mkUTC 2077 10 2 15 59 59)
  aedt @?= timeZoneForUTCTime tz (mkUTC 2077 10 2 16  0  0)
  where
    aest = TimeZone (10*60) False "AEST"
    aedt = TimeZone (11*60) True "AEDT"

-- produced IDT due to bug in monthToSecs
-- rule: IST-2IDT,M3.4.4/26,M10.5.0
case_ptz_regression_1 = do
  tz <- loadSystemTZ "Asia/Jerusalem"
  timeZoneForPOSIX tz 252399456000 @?= TimeZone 120 False "IST" -- 9968-03-22 00:00:00 UTC

-- | A file with no transitions, and one type: UTC+1, standard time, "ABC"
tzif version footer = block <> block <> "\n" <> footer <> "\n"
  where
    block = mconcat
      [ "TZif", BL.singleton version, BL.replicate 15 '\0'
      , BL.replicate 16 '\0', "\0\0\0\1", "\0\0\0\4"
      , "\0\0\x0e\x10", "\0", "\0"
      , "ABC\0"
      ]

case_empty_footer = do
  let tz = parseOlson $ tzif '2' ""
  _tzPosixTz tz @?= Nothing
  timeZoneForPOSIX tz 0 @?= TimeZone 60 False "ABC"

case_versions_2_to_4 =
  for_ ['2', '3', '4'] $ \v ->
    timeZoneForPOSIX (parseOlson $ tzif v "ABC-1") 0 @?= TimeZone 60 False "ABC"

case_parsePosixTz_zero_hours = do
  stdOffset "AAA0:30" @?= Right 1800
  stdOffset "AAA+0:30" @?= Right 1800
  stdOffset "AAA-0:30" @?= Right (-1800)
  startTime "AAA3BBB,M3.2.0/0:30,M11.1.0" @?= Right (Just 1800)
  startTime "AAA3BBB,M3.2.0/-0:30,M11.1.0" @?= Right (Just (-1800))
  where
    stdOffset = fmap (_pzOffset . _posixTzStd) . parsePosixTz
    startTime = fmap (fmap (\(_, start, _) -> _tzrTime start) . _posixTzDst) . parsePosixTz

case_renderPosixTz_pads_minutes_and_seconds =
  for_ ["AAA1:05", "AAA1:00:05", "<+0545>-5:45", "AAA3BBB,M3.2.0/0:05,J60/-1:02:03"] $ \s ->
    renderPosixTz <$> parsePosixTz s @?= Right s

case_parsePosixTz_rejects_invalid =
  for_ bad $ \s -> assertBool (show s) $ isLeft $ parsePosixTz s
  where
    bad = [ "", "AAA", "3", "<AAA3", "AAA25", "AAA3:60", "AAA3 ", "AAA3BBB"
          , "AAA3BBB,M3.2.0", "AAA3BBB,M13.2.0,M11.1.0", "AAA3BBB,M3.6.0,M11.1.0"
          , "AAA3BBB,M3.2.7,M11.1.0", "AAA3BBB,J0,J60", "AAA3BBB,366,60"
          , "AAA3BBB,M3.2.0/168,M11.1.0", "AAA18446744073709551617"
          ]

main :: IO ()
main = $defaultMainGenerator
