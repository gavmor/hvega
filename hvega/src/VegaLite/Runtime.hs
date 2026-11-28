{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

-- | Hand-written runtime for the generated @VegaLite.Schema.*@ modules:
-- the shared combinators the generated @ToJSON@ instances are built on.
-- 'Nullable' keeps an explicit JSON @null@ distinct from an omitted key
-- (@Maybe@); 'OrExpr'/'OrSignal' fold Vega expression and signal
-- references into the same slot as a literal value.
-- 'Default' is defined here (rather than importing @data-default@) so
-- the generated schema adds no new package dependency to hvega.
module VegaLite.Runtime where

import Data.Aeson (ToJSON (..), Value (Null), object, (.=))
import Data.Text (Text)

-- | A minimal default class for generated records whose fields are all
-- optional. Records with required fields get no 'Default' instance:
-- there is no honest default for a required @mark@ or @data@.
class Default a where
  def :: a

-- | An explicit JSON @null@, as opposed to an omitted key.
data Nullable a = JsonNull | NotNull a deriving (Show, Eq)

instance ToJSON a => ToJSON (Nullable a) where
  toJSON JsonNull = Null
  toJSON (NotNull a) = toJSON a

-- | A Vega expression reference, @{"expr": ...}@.
data ExprRef = ExprRef {expr :: Text} deriving (Show, Eq)

instance ToJSON ExprRef where
  toJSON (ExprRef e) = object ["expr" .= e]

-- | Either a literal value or a Vega expression.
data OrExpr a = Lit a | Expr Text deriving (Show, Eq)

instance ToJSON a => ToJSON (OrExpr a) where
  toJSON (Lit a) = toJSON a
  toJSON (Expr e) = toJSON (ExprRef e)

-- | A Vega signal reference, @{"signal": ...}@.
data SignalRef = SignalRef {signal :: Text} deriving (Show, Eq)

instance ToJSON SignalRef where
  toJSON (SignalRef s) = object ["signal" .= s]

-- | Either a literal value or a Vega signal.
data OrSignal a = LitS a | Signal Text deriving (Show, Eq)

instance ToJSON a => ToJSON (OrSignal a) where
  toJSON (LitS a) = toJSON a
  toJSON (Signal s) = toJSON (SignalRef s)
