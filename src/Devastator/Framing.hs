{-# LANGUAGE OverloadedStrings #-}

-- | Local framing for devastator tapes.
--
-- A tape is one framed post per line, and 'uncons' peels a parsed, stamped
-- line at a time. Pure integration tapes carry no real clock, so they stamp
-- every post at 'epoch'.
--
-- This module is the devastator's own stamp vocabulary: the post is
-- 'Circuit.Post.Post' addressed by 'Data.Text.Text' and carrying a body @b@,
-- and the occurrence token is the @(UTCTime, PostId)@ pair a tape row stores.
-- Row encoding is 'Circuit.Parser.Framing''s strict JSONL codec; the body
-- codecs stay beside the bodies themselves ('Devastator.Tape').
module Devastator.Framing
  ( Jsonl (..),
    uncons,
    epoch,
    Stamped,
    postAt,
    stamp,
    stamped,
  )
where

import Circuit.Parser.Framing qualified as Framing
import Circuit.Post (Post, PostId)
import Circuit.Shared (stamp, stamped)
import Circuit.Shared qualified as Shared
import Circuit.Stream (These (..))
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Data.Time.Clock (secondsToDiffTime)

-- | JSON Lines image of a tape: one framed post per line.
newtype Jsonl = Jsonl {unJsonl :: [Text]}
  deriving (Eq, Show)

-- | A stamped tape post: a tape row's occurrence token and its post.
type Stamped b = Shared.Stamped (UTCTime, PostId) (Post Text b)

-- | A post stamped with its tape occurrence token.
postAt :: (UTCTime, PostId) -> Post Text b -> Stamped b
postAt = Shared.Stamped

-- | Peel the first parseable line, skipping any that do not frame.
uncons :: Jsonl -> These (Stamped Text) Jsonl
uncons (Jsonl []) = That (Jsonl [])
uncons (Jsonl (l : ls)) = case Framing.decodeRow l of
  Right sp
    | null ls -> This sp
    | otherwise -> These sp (Jsonl ls)
  Left _ -> uncons (Jsonl ls)

-- | Fixed stamp time for pure integration tapes.
epoch :: UTCTime
epoch = UTCTime (fromGregorian 1970 1 1) (secondsToDiffTime 0)
