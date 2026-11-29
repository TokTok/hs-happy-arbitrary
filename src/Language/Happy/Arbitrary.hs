{-# LANGUAGE NamedFieldPuns    #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Random trees and token lists for a Happy grammar.
module Language.Happy.Arbitrary
    ( Config (..)
    , defConfig
    , Generator
    , fromGrammar
    , genTokens
    , genTree
    ) where

import           Data.Text              (Text)
import           Language.Happy.Ast     (Node, Sym (..))
import           Language.Happy.GenTree (GenTree, flatten)
import           Language.Happy.Grammar (extractTokens, fromAst)
import           Language.Happy.Lexer   (Lexeme)
import           Language.Happy.Sized   (Generator, genSized, generator)
import qualified Test.QuickCheck.Gen    as Gen
import           Test.QuickCheck.Gen    (Gen)

-- | How to make a token from the code of its @%token@ pattern.
newtype Config token = Config
    { parseToken :: Text -> token
    }

defConfig :: (Text -> token) -> Config token
defConfig parseToken = Config{parseToken}

-- | Prepare a Happy grammar for generating trees from its start rule.
fromGrammar :: Config token -> Text -> Node (Lexeme Text) -> Generator token
fromGrammar cfg start g = generator (fromAst start g) (extractTokens (parseToken cfg) g) (Sym start [])

-- | Generate a tree and return its tokens.
genTokens :: Generator token -> Gen [token]
genTokens g = flatten <$> genTree g

-- | Generate a tree with QuickCheck's size as the number of tokens (or as close
-- as the grammar allows).
genTree :: Generator token -> Gen (GenTree token)
genTree = Gen.sized . genSized
