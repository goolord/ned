-- | Low-level FFI bindings to the bundled C fzf matcher and bulk-scan shim.
-- Prefer "Ned.Fuzzy" for managed 'ForeignPtr' wrappers.
module Ned.Fuzzy.Raw
  ( FzfPattern
  , FzfSlab
  , FzfPosition
  , CaseMode (..)
  , caseModeCode
  , fzf_parse_pattern
  , fzf_free_pattern
  , p_fzf_free_pattern
  , fzf_make_default_slab
  , fzf_free_slab
  , p_fzf_free_slab
  , fzf_get_score
  , fzf_get_positions
  , fzf_free_positions
  , ned_fzf_positions_data
  , ned_fzf_positions_size
  , ned_fzf_match_many
  ) where

import Data.Int (Int32)
import Data.Word (Word32)
import Foreign.C.String (CString)
import Foreign.C.Types (CBool (..), CInt (..), CSize (..))
import Foreign.Ptr (FunPtr, Ptr)

data FzfPattern
data FzfSlab
data FzfPosition

data CaseMode
  = CaseSmart
  | CaseIgnore
  | CaseRespect
  deriving (Eq, Show, Enum, Bounded)

caseModeCode :: CaseMode -> CInt
caseModeCode = fromIntegral . fromEnum

foreign import ccall unsafe "fzf.h fzf_parse_pattern"
  fzf_parse_pattern :: CInt -> CBool -> CString -> CBool -> IO (Ptr FzfPattern)

foreign import ccall unsafe "fzf.h fzf_free_pattern"
  fzf_free_pattern :: Ptr FzfPattern -> IO ()

foreign import ccall unsafe "fzf.h &fzf_free_pattern"
  p_fzf_free_pattern :: FunPtr (Ptr FzfPattern -> IO ())

foreign import ccall unsafe "fzf.h fzf_make_default_slab"
  fzf_make_default_slab :: IO (Ptr FzfSlab)

foreign import ccall unsafe "fzf.h fzf_free_slab"
  fzf_free_slab :: Ptr FzfSlab -> IO ()

foreign import ccall unsafe "fzf.h &fzf_free_slab"
  p_fzf_free_slab :: FunPtr (Ptr FzfSlab -> IO ())

foreign import ccall unsafe "fzf.h fzf_get_score"
  fzf_get_score :: CString -> Ptr FzfPattern -> Ptr FzfSlab -> IO Int32

foreign import ccall unsafe "fzf.h fzf_get_positions"
  fzf_get_positions :: CString -> Ptr FzfPattern -> Ptr FzfSlab -> IO (Ptr FzfPosition)

foreign import ccall unsafe "fzf.h fzf_free_positions"
  fzf_free_positions :: Ptr FzfPosition -> IO ()

foreign import ccall unsafe "ned_fzf.h ned_fzf_positions_data"
  ned_fzf_positions_data :: Ptr FzfPosition -> IO (Ptr Word32)

foreign import ccall unsafe "ned_fzf.h ned_fzf_positions_size"
  ned_fzf_positions_size :: Ptr FzfPosition -> IO CSize

-- | Marked @safe@ because scanning a large arena can take milliseconds.
foreign import ccall safe "ned_fzf.h ned_fzf_match_many"
  ned_fzf_match_many ::
    Ptr FzfPattern ->
    Ptr FzfSlab ->
    CString ->
    Ptr Word32 ->
    CSize ->
    CSize ->
    Ptr Word32 ->
    Ptr Int32 ->
    IO CSize
