-- | Line-by-line lexical syntax highlighting.
module Ned.Highlight
  ( TokenKind (..)
  , Span (..)
  , lexLine
  , lexState
  , Lang (..)
  , MultiString (..)
  , quoted
  , LexState (..)
  , plainText
  , languageFor
  , languageNamed
  , knownLanguageNames
  ) where

import Ned.Highlight.Lang
import Ned.Highlight.Languages
import Ned.Highlight.Lex
