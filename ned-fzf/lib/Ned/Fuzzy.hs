-- |
-- Module      : Ned.Fuzzy
-- Description : fzf fuzzy matching bindings
-- License     : MIT
--
-- Bindings to the bundled C fzf matcher. Build a 'Candidates' arena once,
-- 'compile' each query, and run 'matchCandidates' against a reusable 'Slab'.
--
-- Thread safety: use one 'Slab' per thread; 'compile' is not thread-safe
-- (the C parser uses @strtok@).
module Ned.Fuzzy
  ( -- * Scratch space
    Slab
  , newSlab

    -- * Queries
  , Query (..)
  , defaultQuery
  , CaseMode (..)
  , Pattern
  , compile

    -- * Single candidate
  , score
  , matchPositions

    -- * Candidate arena
  , Candidates
  , candidates
  , candidatesCount
  , candidateText
  , candidateTexts
  , Matches (..)
  , noMatches
  , matchCandidates
  ) where

import Data.Bits ((.&.))
import Data.Bool (bool)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe qualified as BU
import Data.List (scanl', sort)
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Data.Vector.Storable qualified as S
import Data.Vector.Storable.Mutable qualified as SM
import Data.Vector.Unboxed qualified as U
import Data.Word (Word32, Word8)
import Foreign.C.Types (CBool (..))
import Foreign.ForeignPtr (ForeignPtr, newForeignPtr, withForeignPtr)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peekElemOff)
import Ned.Fuzzy.Raw

-- | Reusable mutable scratch buffer for matching (~100 KB).
newtype Slab = Slab (ForeignPtr FzfSlab)

newSlab :: IO Slab
newSlab = do
  p <- fzf_make_default_slab
  if p == nullPtr
    then ioError (userError "Ned.Fuzzy.newSlab: out of memory")
    else Slab <$> newForeignPtr p_fzf_free_slab p

data Query = Query
  { queryText :: !Text     -- ^ Extended fzf query syntax; empty matches all with score 1.
  , queryCase :: !CaseMode
  , queryNormalize :: !Bool -- ^ Fold Latin diacritics before matching.
  , queryFuzzy :: !Bool     -- ^ 'False' forces exact substring matching.
  }
  deriving (Eq, Show)

defaultQuery :: Text -> Query
defaultQuery txt = Query txt CaseSmart False True

newtype Pattern = Pattern (ForeignPtr FzfPattern)

compile :: Query -> IO Pattern
compile q =
  B.useAsCString (TE.encodeUtf8 (queryText q)) $ \cs -> do
    p <- fzf_parse_pattern (caseModeCode (queryCase q)) (cbool (queryNormalize q)) cs (cbool (queryFuzzy q))
    if p == nullPtr
      then ioError (userError "Ned.Fuzzy.compile: out of memory")
      else Pattern <$> newForeignPtr p_fzf_free_pattern p

cbool :: Bool -> CBool
cbool = bool 0 1

-- | Match score for a single candidate (0 means no match; higher is better).
score :: Slab -> Pattern -> Text -> IO Int
score slab pat txt =
  B.useAsCString (TE.encodeUtf8 txt) $ \cs ->
    withPair slab pat $ \pp sp -> fromIntegral <$> fzf_get_score cs pp sp

-- | Sorted, unique character offsets matched by @pat@ in @txt@.
matchPositions :: Slab -> Pattern -> Text -> IO (U.Vector Int)
matchPositions slab pat txt = do
  let bytes = TE.encodeUtf8 txt
  toCharOffsets bytes <$> withPositions slab pat bytes

withPair :: Slab -> Pattern -> (Ptr FzfPattern -> Ptr FzfSlab -> IO a) -> IO a
withPair (Slab slabFp) (Pattern patFp) act =
  withForeignPtr patFp $ \pp -> withForeignPtr slabFp $ \sp -> act pp sp

withPositions :: Slab -> Pattern -> ByteString -> IO (U.Vector Int)
withPositions slab pat bytes =
  B.useAsCString bytes $ \cs ->
    withPair slab pat $ \pp sp -> do
      posPtr <- fzf_get_positions cs pp sp
      offsets <-
        if posPtr == nullPtr
          then pure []
          else do
            offs <- readOffsets posPtr
            fzf_free_positions posPtr
            pure offs
      pure (U.fromList (fmap NE.head (NE.group (sort offsets))))
  where
    readOffsets pos = do
      dataPtr <- ned_fzf_positions_data pos
      n <- fromIntegral <$> ned_fzf_positions_size pos
      if dataPtr == nullPtr
        then pure []
        else mapM (fmap fromIntegral . peekElemOff dataPtr) [0 .. n - 1]

-- | Convert UTF-8 byte offsets to Unicode character offsets.
toCharOffsets :: ByteString -> U.Vector Int -> U.Vector Int
toCharOffsets bytes offsets
  | U.null offsets || B.all (< 0x80) bytes = offsets
  | otherwise = U.map charAt offsets
  where
    table :: U.Vector Int
    table =
      U.scanl' (\acc b -> if isContinuation b then acc else acc + 1) 0 $
        U.generate (B.length bytes) (BU.unsafeIndex bytes)
    charAt i
      | i < 0 = 0
      | i < U.length table = U.unsafeIndex table i
      | otherwise = U.last table

isContinuation :: Word8 -> Bool
isContinuation b = b .&. 0xC0 == 0x80

-- | Contiguous NUL-separated UTF-8 arena for single-FFI-call bulk matching.
data Candidates = Candidates
  { candTexts :: !(V.Vector Text)
  , candArena :: !ByteString
  , candOffsets :: !(S.Vector Word32) -- ^ Start offset of each candidate plus final sentinel.
  }

candidates :: V.Vector Text -> Candidates
candidates texts =
  Candidates
    { candTexts = texts
    , candArena = arena
    , candOffsets = S.fromListN (V.length texts + 1) offsets
    }
  where
    encoded = map TE.encodeUtf8 (V.toList texts)
    arena = BL.toStrict (BB.toLazyByteString (foldMap (\b -> BB.byteString b <> BB.word8 0) encoded))
    offsets = scanl' (\off b -> off + fromIntegral (B.length b) + 1) 0 encoded

candidatesCount :: Candidates -> Int
candidatesCount = V.length . candTexts

candidateText :: Candidates -> Int -> Text
candidateText cands i = candTexts cands V.! i

candidateTexts :: Candidates -> V.Vector Text
candidateTexts = candTexts

data Matches = Matches
  { matchedTotal :: !Int -- ^ Total matching candidates (uncapped by limit).
  , matchedIndices :: !(U.Vector Int)
  , matchedScores :: !(U.Vector Int)
  }
  deriving (Eq, Show)

noMatches :: Matches
noMatches = Matches 0 U.empty U.empty

-- | Score all candidates and return up to @limit@ best matches (tie-broken by shorter, then earlier).
matchCandidates :: Slab -> Pattern -> Candidates -> Int -> IO Matches
matchCandidates slab pat cands limit
  | n <= 0 || cap <= 0 = pure noMatches
  | otherwise = do
      idxBuf <- SM.new cap
      scoreBuf <- SM.new cap
      total <-
        BU.unsafeUseAsCString (candArena cands) $ \arena ->
          S.unsafeWith (candOffsets cands) $ \offs ->
            SM.unsafeWith idxBuf $ \outIdx ->
              SM.unsafeWith scoreBuf $ \outScore ->
                withPair slab pat $ \pp sp ->
                  ned_fzf_match_many pp sp arena offs (fromIntegral n) (fromIntegral cap) outIdx outScore
      idxs <- S.unsafeFreeze idxBuf
      scores <- S.unsafeFreeze scoreBuf
      let written = min cap (fromIntegral total)
      pure
        Matches
          { matchedTotal = fromIntegral total
          , matchedIndices = U.convert (S.map fromIntegral (S.take written idxs))
          , matchedScores = U.convert (S.map fromIntegral (S.take written scores))
          }
  where
    n = candidatesCount cands
    cap = max 0 (min n limit)
