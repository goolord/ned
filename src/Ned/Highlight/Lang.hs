-- | Language definitions and lexer output types.
module Ned.Highlight.Lang
  ( TokenKind (..)
  , Span (..)
  , LexState (..)
  , Lang (..)
  , MultiString (..)
  , quoted
  ) where

import Data.Set (Set)
import Data.Text (Text)

data TokenKind
  = TokPlain
  | TokKeyword
  | TokType
  | TokFunction
  | TokModule
  | TokString
  | TokNumber
  | TokComment
  | TokPunct
  deriving (Eq, Show, Enum, Bounded)

data Span = Span {spanLength :: !Int, spanKind :: !TokenKind}
  deriving (Eq, Show)

-- | Cross-line lexer state carried from one line to the next.
data LexState
  = LexNormal
  | LexBlock !Int  -- ^ Inside a block comment at nesting depth >= 1.
  | LexString !Text -- ^ Inside a multi-line string awaiting this closing delimiter.
  | LexGap !Char   -- ^ Inside a Haskell-style backslash string gap.
  deriving (Eq, Show)

data MultiString = MultiString
  { multiOpen :: !Text
  , multiClose :: !Text
  , multiEscapes :: ![Text]
  }
  deriving (Eq, Show)

quoted :: Text -> MultiString
quoted d = MultiString d d []

data Lang = Lang
  { langName :: !Text
  , langLineComments :: ![Text]
  , langBlockComment :: !(Maybe (Text, Text))
  , langNestedComments :: !Bool
  , langStrings :: ![Char]
  , langMultiStrings :: ![MultiString]
  , langStringGaps :: !Bool      -- ^ Haskell-style trailing-backslash string gaps.
  , langInterpolation :: !Bool   -- ^ @${...}@ expression interpolation inside strings (Dhall, Nix).
  , langCharLiterals :: !Bool    -- ^ Single-quoted char literals (allowing bare @'@ elsewhere).
  , langKeywords :: !(Set Text)
  , langTypes :: !(Set Text)
  , langBuiltins :: !(Set Text)  -- ^ Built-in functions (including slash-qualified Dhall builtins).
  , langCapitalTypes :: !Bool    -- ^ Highlight capitalized identifiers as types.
  , langCalls :: !Bool           -- ^ Highlight identifiers before @(@ as functions.
  , langApplication :: !Bool     -- ^ Highlight function application heads and top-level bindings (Haskell).
  , langQualifiers :: !Bool      -- ^ Highlight capitalized @Mod.@ prefixes and module/import headers.
  , langIdentExtra :: ![Char]    -- ^ Extra identifier characters beyond alphanumeric and @_@.
  , langDirectives :: !Bool      -- ^ Highlight @#word@ preprocessor directives.
  , langHeadings :: !Bool        -- ^ Highlight lines starting with @#@ (Markdown).
  , langDhall :: !Bool           -- ^ Dhall syntax: imports, backtick labels, signed numbers, and @∀@.
  }
