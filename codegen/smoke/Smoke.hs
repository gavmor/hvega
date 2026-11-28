{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

-- | Smoke test for the generated VegaLite.Schema modules: builds three
-- specs (stacked units-per-quarter bars, a progress bar, seat
-- availability heatmap), encodes them with the generated ToJSON
-- instances, and writes the JSON for vl.compile / ajv validation.
module Main where

import Data.Aeson (Value (..), encode)
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import VegaLite.Runtime (Default (..), Nullable (..), OrExpr (..), OrSignal (..))
import VegaLite.Schema

row :: [(Text, Value)] -> Map.Map Text Value
row = Map.fromList

unitSpec :: AnyMark -> TopLevelUnitSpec_data -> Maybe FacetedCompositeEncoding_Field -> TopLevelSpec
unitSpec m d enc = unitSpecP m d enc Nothing

unitSpecP :: AnyMark -> TopLevelUnitSpec_data -> Maybe FacetedCompositeEncoding_Field -> Maybe [TopLevelParameter] -> TopLevelSpec
unitSpecP m d enc ps =
  TopLevelSpecTopLevelUnitSpec
    TopLevelUnitSpec
      { mark = m
      , encoding = enc
      , projection = Nothing
      , params = ps
      , title = Nothing
      , name = Nothing
      , description = Nothing
      , data_ = d
      , transform = Nothing
      , resolve = Nothing
      , align = Nothing
      , center = Nothing
      , spacing = Nothing
      , bounds = Nothing
      , view = Nothing
      , width = Nothing
      , height = Nothing
      , background = Nothing
      , padding = Nothing
      , autosize = Nothing
      , schema = Just "https://vega.github.io/schema/vega-lite/v6.json"
      , config = Nothing
      , datasets = Nothing
      , usermeta = Nothing
      }

inlineRows :: [Map.Map Text Value] -> TopLevelUnitSpec_data
inlineRows rows =
  TopLevelUnitSpec_dataInlineData
    InlineData {values = InlineDatasetList_4 rows, format = Nothing, name = Nothing}

posField :: Text -> PositionFieldDef_Field_type -> PositionFieldDef_Field
posField f t = def {field = Just (EncodingSortField_fieldText f), type_ = Just t}

-- | A field def with an aggregation.
aggField :: Text -> PositionFieldDef_Field_type -> PositionFieldDef_Field_aggregate -> PositionFieldDef_Field
aggField f t a = (posField f t) {aggregate = Just a}

quarterRows :: [Map.Map Text Value]
quarterRows =
  [ row [("quarter", String "Q1"), ("units", Number 120), ("category", String "Widgets")]
  , row [("quarter", String "Q1"), ("units", Number 80), ("category", String "Gadgets")]
  , row [("quarter", String "Q2"), ("units", Number 150), ("category", String "Widgets")]
  , row [("quarter", String "Q2"), ("units", Number 95), ("category", String "Gadgets")]
  , row [("quarter", String "Q3"), ("units", Number 110), ("category", String "Widgets")]
  , row [("quarter", String "Q3"), ("units", Number 130), ("category", String "Gadgets")]
  , row [("quarter", String "Q4"), ("units", Number 170), ("category", String "Widgets")]
  , row [("quarter", String "Q4"), ("units", Number 105), ("category", String "Gadgets")]
  ]

stacked :: TopLevelSpec
stacked =
  unitSpec
    AnyMarkBar
    (inlineRows quarterRows)
    (Just ((def :: FacetedCompositeEncoding_Field)
      { x = Just (FacetedCompositeEncoding_Field_xPositionFieldDef_Field (posField "quarter" PositionFieldDef_Field_typeOrdinal))
      , y = Just (FacetedCompositeEncoding_Field_xPositionFieldDef_Field
          (aggField "units" PositionFieldDef_Field_typeQuantitative PositionFieldDef_Field_aggregateSum))
      , color = Just (FacetedCompositeEncoding_Field_colorFieldOrDatumDefWithCondition_MarkPropFieldDef_Field_StandardType_string_Gradient_null
          ((def :: FieldOrDatumDefWithCondition_MarkPropFieldDef_Field_StandardType_string_Gradient_null)
            { field = Just (EncodingSortField_fieldText "category")
            , type_ = Just PositionFieldDef_Field_typeNominal
            }))
      }))

progress :: TopLevelSpec
progress =
  unitSpec
    AnyMarkBar
    (inlineRows
      [ row [("task", String "Build"), ("done", Number 72)]
      , row [("task", String "Test"), ("done", Number 45)]
      , row [("task", String "Ship"), ("done", Number 18)]
      ])
    (Just ((def :: FacetedCompositeEncoding_Field)
      { x = Just (FacetedCompositeEncoding_Field_xPositionFieldDef_Field (posField "done" PositionFieldDef_Field_typeQuantitative))
      , y = Just (FacetedCompositeEncoding_Field_xPositionFieldDef_Field (posField "task" PositionFieldDef_Field_typeNominal))
      }))

seats :: TopLevelSpec
seats =
  unitSpec
    AnyMarkRect
    (inlineRows
      [ row [("row", String "A"), ("seat", Number 1), ("available", Bool True)]
      , row [("row", String "A"), ("seat", Number 2), ("available", Bool False)]
      , row [("row", String "A"), ("seat", Number 3), ("available", Bool True)]
      , row [("row", String "B"), ("seat", Number 1), ("available", Bool False)]
      , row [("row", String "B"), ("seat", Number 2), ("available", Bool True)]
      , row [("row", String "B"), ("seat", Number 3), ("available", Bool True)]
      ])
    (Just ((def :: FacetedCompositeEncoding_Field)
      { x = Just (FacetedCompositeEncoding_Field_xPositionFieldDef_Field (posField "seat" PositionFieldDef_Field_typeOrdinal))
      , y = Just (FacetedCompositeEncoding_Field_xPositionFieldDef_Field (posField "row" PositionFieldDef_Field_typeOrdinal))
      , color = Just (FacetedCompositeEncoding_Field_colorFieldOrDatumDefWithCondition_MarkPropFieldDef_Field_StandardType_string_Gradient_null
          ((def :: FieldOrDatumDefWithCondition_MarkPropFieldDef_Field_StandardType_string_Gradient_null)
            { field = Just (EncodingSortField_fieldText "available")
            , type_ = Just PositionFieldDef_Field_typeNominal
            }))
      }))

priceRows :: [Map.Map Text Value]
priceRows =
  [ row [("date", String "2026-11-02"), ("price", Number 41.2), ("symbol", String "ACME")]
  , row [("date", String "2026-11-03"), ("price", Number 43.8), ("symbol", String "ACME")]
  , row [("date", String "2026-11-04"), ("price", Number 42.1), ("symbol", String "ACME")]
  , row [("date", String "2026-11-05"), ("price", Number 46.5), ("symbol", String "ACME")]
  , row [("date", String "2026-11-06"), ("price", Number 45.0), ("symbol", String "ACME")]
  , row [("date", String "2026-11-02"), ("price", Number 88.4), ("symbol", String "GLOBEX")]
  , row [("date", String "2026-11-03"), ("price", Number 86.1), ("symbol", String "GLOBEX")]
  , row [("date", String "2026-11-04"), ("price", Number 90.3), ("symbol", String "GLOBEX")]
  , row [("date", String "2026-11-05"), ("price", Number 89.7), ("symbol", String "GLOBEX")]
  , row [("date", String "2026-11-06"), ("price", Number 93.2), ("symbol", String "GLOBEX")]
  ]

prices :: TopLevelSpec
prices =
  unitSpec
    AnyMarkLine
    (inlineRows priceRows)
    (Just ((def :: FacetedCompositeEncoding_Field)
      { x = Just (FacetedCompositeEncoding_Field_xPositionFieldDef_Field (posField "date" PositionFieldDef_Field_typeTemporal))
      , y = Just (FacetedCompositeEncoding_Field_xPositionFieldDef_Field (posField "price" PositionFieldDef_Field_typeQuantitative))
      , color = Just (FacetedCompositeEncoding_Field_colorFieldOrDatumDefWithCondition_MarkPropFieldDef_Field_StandardType_string_Gradient_null
          ((def :: FieldOrDatumDefWithCondition_MarkPropFieldDef_Field_StandardType_string_Gradient_null)
            { field = Just (EncodingSortField_fieldText "symbol")
            , type_ = Just PositionFieldDef_Field_typeNominal
            }))
      }))

cars :: TopLevelSpec
cars =
  unitSpec
    AnyMarkPoint
    (inlineRows
      [ row [("horsepower", Number 130), ("mpg", Number 18), ("origin", String "USA")]
      , row [("horsepower", Number 165), ("mpg", Number 15), ("origin", String "USA")]
      , row [("horsepower", Number 150), ("mpg", Number 18), ("origin", String "USA")]
      , row [("horsepower", Number 140), ("mpg", Number 16), ("origin", String "USA")]
      , row [("horsepower", Number 95), ("mpg", Number 24), ("origin", String "Europe")]
      , row [("horsepower", Number 113), ("mpg", Number 22), ("origin", String "Europe")]
      , row [("horsepower", Number 88), ("mpg", Number 27), ("origin", String "Europe")]
      , row [("horsepower", Number 97), ("mpg", Number 26), ("origin", String "Japan")]
      , row [("horsepower", Number 78), ("mpg", Number 30), ("origin", String "Japan")]
      , row [("horsepower", Number 110), ("mpg", Number 28), ("origin", String "Japan")]
      ])
    (Just ((def :: FacetedCompositeEncoding_Field)
      { x = Just (FacetedCompositeEncoding_Field_xPositionFieldDef_Field (posField "horsepower" PositionFieldDef_Field_typeQuantitative))
      , y = Just (FacetedCompositeEncoding_Field_xPositionFieldDef_Field (posField "mpg" PositionFieldDef_Field_typeQuantitative))
      , color = Just (FacetedCompositeEncoding_Field_colorFieldOrDatumDefWithCondition_MarkPropFieldDef_Field_StandardType_string_Gradient_null
          ((def :: FieldOrDatumDefWithCondition_MarkPropFieldDef_Field_StandardType_string_Gradient_null)
            { field = Just (EncodingSortField_fieldText "origin")
            , type_ = Just PositionFieldDef_Field_typeNominal
            }))
      }))

-- v6 params: an interval selection ("brush") + conditional color.
-- Drag a rectangle on the live chart: points inside keep their origin
-- colour, points outside go grey.
brush :: TopLevelSpec
brush =
  unitSpecP
    AnyMarkPoint
    (inlineRows
      [ row [("horsepower", Number 130), ("mpg", Number 18), ("origin", String "USA")]
      , row [("horsepower", Number 165), ("mpg", Number 15), ("origin", String "USA")]
      , row [("horsepower", Number 150), ("mpg", Number 18), ("origin", String "USA")]
      , row [("horsepower", Number 140), ("mpg", Number 16), ("origin", String "USA")]
      , row [("horsepower", Number 95), ("mpg", Number 24), ("origin", String "Europe")]
      , row [("horsepower", Number 113), ("mpg", Number 22), ("origin", String "Europe")]
      , row [("horsepower", Number 88), ("mpg", Number 27), ("origin", String "Europe")]
      , row [("horsepower", Number 97), ("mpg", Number 26), ("origin", String "Japan")]
      , row [("horsepower", Number 78), ("mpg", Number 30), ("origin", String "Japan")]
      , row [("horsepower", Number 110), ("mpg", Number 28), ("origin", String "Japan")]
      ])
    (Just ((def :: FacetedCompositeEncoding_Field)
      { x = Just (FacetedCompositeEncoding_Field_xPositionFieldDef_Field (posField "horsepower" PositionFieldDef_Field_typeQuantitative))
      , y = Just (FacetedCompositeEncoding_Field_xPositionFieldDef_Field (posField "mpg" PositionFieldDef_Field_typeQuantitative))
      , color = Just (FacetedCompositeEncoding_Field_colorValueDefWithCondition_MarkPropFieldOrDatumDef_Field_StandardType_string_Gradient_null
          ((def :: ValueDefWithCondition_MarkPropFieldOrDatumDef_Field_StandardType_string_Gradient_null)
            { value = Just (NotNull (LitS (Lit (MarkConfig_fillText "grey"))))
            , condition = Just (ValueDefWithCondition_MarkPropFieldOrDatumDef_Field_StandardType_5ValueDefWithCondition_MarkPropFieldOrDatumDef_Field_StandardType_3
                (ValueDefWithCondition_MarkPropFieldOrDatumDef_Field_StandardType_3
                  { param = "brush"
                  , empty = Nothing
                  , sort = Nothing
                  , field = Just (EncodingSortField_fieldText "origin")
                  , tooltip = Nothing
                  , timeUnit = Nothing
                  , aggregate = Nothing
                  , bin = Nothing
                  , bandPosition = Nothing
                  , title = Nothing
                  , type_ = Just PositionFieldDef_Field_typeNominal
                  , scale = Nothing
                  , legend = Nothing
                  }))
            }))
      }))
    (Just [TopLevelParameterTopLevelSelectionParameter
      (TopLevelSelectionParameter
        { name = "brush"
        , select = TopLevelSelectionParameter_selectInterval
        , value = Nothing
        , bind = Nothing
        , views = Nothing
        })])

-- v6 aggregate op: exponential smoothing (object form). The TS types
-- carry ExponentialDef and the JSON schema agrees: its `Aggregate`
-- definition is an anyOf that includes ExponentialDef / ExponentialBDef
-- (the plain-string "exponential" lives in AggregateOp, used by
-- transforms). Verified: the emitted spec passes ajv and vl.compile.
ema :: TopLevelSpec
ema =
  unitSpec
    AnyMarkLine
    (inlineRows priceRows)
    (Just ((def :: FacetedCompositeEncoding_Field)
      { x = Just (FacetedCompositeEncoding_Field_xPositionFieldDef_Field (posField "date" PositionFieldDef_Field_typeTemporal))
      , y = Just (FacetedCompositeEncoding_Field_xPositionFieldDef_Field
          (aggField "price" PositionFieldDef_Field_typeQuantitative
            (PositionFieldDef_Field_aggregateExponentialDef (ExponentialDef {exponential = 0.3}))))
      , color = Just (FacetedCompositeEncoding_Field_colorFieldOrDatumDefWithCondition_MarkPropFieldDef_Field_StandardType_string_Gradient_null
          ((def :: FieldOrDatumDefWithCondition_MarkPropFieldDef_Field_StandardType_string_Gradient_null)
            { field = Just (EncodingSortField_fieldText "symbol")
            , type_ = Just PositionFieldDef_Field_typeNominal
            }))
      }))

-- Layered spec: bars + line over the same quarterly totals, each layer
-- a UnitSpec_Field with its own encoding.
layered :: TopLevelSpec
layered = TopLevelSpecTopLevelLayerSpec TopLevelLayerSpec
  { layer =
      [ LayerSpec_layer_ElemUnitSpec_Field (layerUnit AnyMarkBar)
      , LayerSpec_layer_ElemUnitSpec_Field (layerUnit AnyMarkLine)
      ]
  , encoding = Nothing
  , projection = Nothing
  , title = Nothing
  , name = Nothing
  , description = Nothing
  , data_ = Just (NotNull (UnitSpecWithFrame_Field_dataInlineData (InlineData {values = InlineDatasetList_4 quarterRows, format = Nothing, name = Nothing})))
  , transform = Nothing
  , view = Nothing
  , width = Nothing
  , height = Nothing
  , resolve = Nothing
  , background = Nothing
  , padding = Nothing
  , autosize = Nothing
  , params = Nothing
  , schema = Just "https://vega.github.io/schema/vega-lite/v6.json"
  , config = Nothing
  , datasets = Nothing
  , usermeta = Nothing
  }
  where
    layerUnit m = UnitSpec_Field
      { mark = m
      , encoding = Just ((def :: CompositeEncoding_Field)
          { x = Just (FacetedCompositeEncoding_Field_xPositionFieldDef_Field (posField "quarter" PositionFieldDef_Field_typeOrdinal))
          , y = Just (FacetedCompositeEncoding_Field_xPositionFieldDef_Field
              (aggField "units" PositionFieldDef_Field_typeQuantitative PositionFieldDef_Field_aggregateSum))
          })
      , projection = Nothing
      , params = Nothing
      , title = Nothing
      , name = Nothing
      , description = Nothing
      , data_ = Nothing
      , transform = Nothing
      }

main :: IO ()
main = do
  BL.writeFile "out/stacked.json" (encode stacked)
  BL.writeFile "out/progress.json" (encode progress)
  BL.writeFile "out/seats.json" (encode seats)
  BL.writeFile "out/prices.json" (encode prices)
  BL.writeFile "out/cars.json" (encode cars)
  BL.writeFile "out/brush.json" (encode brush)
  BL.writeFile "out/ema.json" (encode ema)
  BL.writeFile "out/layered.json" (encode layered)
  putStrLn "wrote out/stacked.json, out/progress.json, out/seats.json, out/prices.json, out/cars.json, out/brush.json, out/ema.json, out/layered.json"
