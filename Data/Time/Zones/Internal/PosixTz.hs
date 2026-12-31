{-# LANGUAGE OverloadedStrings #-}

-- | Parsing and rendering of POSIX-TZ style rules
module Data.Time.Zones.Internal.PosixTz (
  parsePosixTz,
  renderPosixTz,
  ) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as B8
import Data.Char (isAlphaNum, isAscii, isAsciiLower, isAsciiUpper, isDigit)
import Text.ParserCombinators.ReadP

import Data.Time.Zones.Types

-- | Default time for DST rules
--
-- "The time fields specify when, in the local time currently in effect, the change to the other time occurs.
--  If omitted, the default is 02:00:00."
defaultDstRuleTime :: Int
defaultDstRuleTime = 7200

-- | Parse POSIX-TZ
--
-- >>> parsePosixTz "CET-1CEST,M3.5.0,M10.5.0"
-- Right (PosixTz {_posixTzStd = PosixZone {_pzName = "CET", _pzOffset = -3600}, _posixTzDst = Just (PosixZone {_pzName = "CEST", _pzOffset = -7200},TzRule {_tzrType = TzRuleM, _tzrMon = 3, _tzrNum = 5, _tzrDay = 0, _tzrTime = 7200},TzRule {_tzrType = TzRuleM, _tzrMon = 10, _tzrNum = 5, _tzrDay = 0, _tzrTime = 7200})})
parsePosixTz :: ByteString -> Either String PosixTz
parsePosixTz s =
  case readP_to_S (posixTz <* eof) (B8.unpack s) of
    [(tz, "")] -> Right tz
    _ -> Left $ "invalid POSIX-TZ string: " ++ show s

posixTz :: ReadP PosixTz
posixTz = do
  std <- zone
  stdoff <- offset
  mdst <- optionally Nothing (Just <$> dstspec stdoff)
  pure $ PosixTz (PosixZone std stdoff) mdst

-- | Unlike 'option', this does not also try the default when @p@ succeeds.
-- Otherwise the @30@ in @1:30@ could be minutes or seconds.
optionally :: a -> ReadP a -> ReadP a
optionally x p = p <++ pure x

-- | Zone name. The angle brackets, if present, are part of the result.
zone :: ReadP ByteString
zone = B8.pack <$> (quoted +++ munch1 isAsciiLetter)
  where
    quoted = do
      s <- between (char '<') (char '>') (munch1 isQuotedChar)
      pure $ "<" ++ s ++ ">"
    isAsciiLetter c = isAsciiUpper c || isAsciiLower c
    isQuotedChar c = isAscii c && isAlphaNum c || c == '+' || c == '-'

-- | Zone offset
offset :: ReadP Int
offset = hms 24

-- | @[+-]hh[:mm[:ss]]@ in seconds
hms :: Int -> ReadP Int
hms maxHours = do
  sign <- optionally id $ (negate <$ char '-') +++ (id <$ char '+')
  h <- number 0 maxHours
  m <- optionally 0 $ char ':' *> number 0 59
  s <- optionally 0 $ char ':' *> number 0 59
  pure $ sign (3600*h + 60*m + s)

number :: Int -> Int -> ReadP Int
number lo hi = do
  n <- read <$> munch1 isDigit :: ReadP Integer
  guard $ n >= fromIntegral lo && n <= fromIntegral hi
  pure $ fromIntegral n

-- | DST spec
dstspec
  :: Int -- std offset, needed to calculate default dst offset, if not explicitly given
  -> ReadP (PosixZone, TzRule, TzRule)
dstspec stdoff = do
  dst <- zone
  -- If no offset follows dst, summer time is assumed to be one hour ahead of standard time.
  dstoff <- optionally (stdoff - 3600) offset
  start <- char ',' *> tzrule
  end <- char ',' *> tzrule
  pure (PosixZone dst dstoff, start, end)

-- | TZ rule
tzrule :: ReadP TzRule
tzrule = do
  r <- jnrule +++ nrule +++ mrule
  -- As an extension to POSIX, the hours can be in the range [-167, 167].
  t <- optionally defaultDstRuleTime $ char '/' *> hms 167
  pure $ r t

-- | Jn
jnrule :: ReadP (Int -> TzRule)
jnrule = TzRule TzRuleJ 0 0 <$> (char 'J' *> number 1 365)

-- | n
nrule :: ReadP (Int -> TzRule)
nrule = TzRule TzRuleN 0 0 <$> number 0 365

-- | M.m.n.d
mrule :: ReadP (Int -> TzRule)
mrule = TzRule TzRuleM
  <$> (char 'M' *> number 1 12)
  <*> (char '.' *> number 1 5)
  <*> (char '.' *> number 0 6)

-- | Render 'PosixTz'
--
-- >>> renderPosixTz utcPosixTz
-- "UTC0"
--
-- Europe/Berlin CET-1CEST,M3.5.0,M10.5.0/3
-- >>> renderPosixTz (PosixTz (PosixZone "CET" (-3600)) (Just (PosixZone "CEST" (-2*3600), TzRule TzRuleM 3 0 5 7200, TzRule TzRuleM 10 0 5 (3*3600))))
-- "CET-1CEST,M3.0.5,M10.0.5/3"
--
-- >>> renderPosixTz (PosixTz (PosixZone "EST" (5*3600)) (Just (PosixZone "EDT" (4*3600), TzRule TzRuleM 3 2 0 (2*3600), TzRule TzRuleM 11 1 0 (2*3600))))
-- "EST5EDT,M3.2.0,M11.1.0"
--
-- Australia/Lord_Howe <+1030>-10:30<+11>-11,M10.1.0,M4.1.0
-- >>> renderPosixTz (PosixTz (PosixZone "<+1030>" (-10*3600 - 1800)) (Just (PosixZone "<+11>" (-11*3600), TzRule TzRuleM 10 1 0 (2*3600), TzRule TzRuleM 4 1 0 (2*3600))))
-- "<+1030>-10:30<+11>-11,M10.1.0,M4.1.0"
renderPosixTz :: PosixTz -> ByteString
renderPosixTz (PosixTz (PosixZone std stdoff) mdst) =
  mconcat
    [ std
    , renderOffset stdoff
    , maybe "" renderDst mdst
    ]
  where
    renderOffset x | x >= 0 = renderHms x
    renderOffset x = "-" <> renderHms (-x)

    renderTime x | x >= 0 = renderHms x
    renderTime x = "-" <> renderHms (-x)

    renderHms x =
      let (h, m, s) = tohms x
      in mconcat
        [ bshow h
        , if m /= 0 || s /= 0
          then ":" <> twoDigits m
          else ""
        , if s /= 0
          then ":" <> twoDigits s
          else ""
        ]

    twoDigits x = (if x < 10 then "0" else "") <> bshow x

    tohms x =
      let (h, r) = x `divMod` 3600
          (m, s) = r `divMod` 60
      in (h, m, s)

    renderDst (PosixZone dst dstoff, start, end) =
      mconcat
        [ dst
        , if dstoff /= (stdoff - 3600)
          then renderOffset dstoff
          else ""
        , ","
        , renderTzRule start
        , ","
        , renderTzRule end
        ]

    renderTzRule (TzRule ty m n d t) =
      mconcat
        [ case ty of
            TzRuleJ -> "J" <> bshow d
            TzRuleN -> bshow d
            TzRuleM -> "M" <> bshow m <> "." <> bshow n <> "." <> bshow d
        , if t /= defaultDstRuleTime then "/" <> renderTime t else ""
        ]

    bshow :: (Show a) => a -> ByteString
    bshow = B8.pack . show
{-# INLINE renderPosixTz #-}
