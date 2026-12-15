{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Typst.Module.Standard
  ( standardModule,
    symModule,
    loadFileText,
    getPath,
    applyPureFunction,
    elementDefaults,
    strokeConstructor
  )
where

import Control.Applicative ((<|>))
import Control.Monad (mplus, unless, when)
import Control.Monad.Reader (lift, ReaderT)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.Csv as Csv
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as M
import qualified Data.Map.Ordered as OM
import Data.Ratio ((%))
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import qualified Yamlet
import Text.Parsec (getPosition, getState, updateState, runParserT)
import Text.Read (readMaybe)
import qualified Text.XML.Fast.Compact as XML
import Text.XML.Fast.Types (Attribute (..), XmlError (..))
import qualified Toml
import Typst.Module.Calc (calcModule)
import Typst.Module.Math (mathModule)
import Typst.Symbols (typstSymbols, typstEmojis)
import Typst.Types
import Typst.Util
import System.FilePath.Posix ((</>), normalise)
import Data.Time (UTCTime(..))
import Data.Time.Calendar (fromGregorianValid)
import Data.Time.Clock (secondsToDiffTime)

standardModule :: M.Map Identifier Val
standardModule =
  M.fromList $
    [ ("math", VModule "math" mathModule),
      ("sym", VModule "sym" symModule),
      ("emoji", VModule "emoji" emojiModule),
      ("calc", VModule "calc" calcModule),
      ("html", VModule "html" htmlModule)
      -- sys module is added in initialEvalState
    ]
      ++ types
      ++ colors
      ++ directions
      ++ alignments
      ++ textual
      ++ layout
      ++ visualize
      ++ meta
      ++ foundations
      ++ construct
      ++ time
      ++ dataLoading

-- | Default values for the settable fields of certain elements.
-- In typst, these fields are materialized when an element is
-- passed to a show rule, so e.g. @it.marker@ works in
-- @#show list: it => ..@ even if no explicit marker was given.
elementDefaults :: M.Map Identifier (M.Map Identifier Val)
elementDefaults =
  M.fromList
    [ ( "list",
        M.fromList
          [ ("tight", VBoolean True),
            ("marker", VArray
              [ VContent [Txt "\x2022"],   -- •
                VContent [Txt "\x2023"],   -- ‣
                VContent [Txt "\x2013"] ]), -- –
            ("indent", VLength (LExact 0 LPt)),
            ("body-indent", VLength (LExact 0.5 LEm)),
            ("spacing", VAuto)
          ]
      ),
      ( "enum",
        M.fromList
          [ ("tight", VBoolean True),
            ("numbering", VString "1."),
            ("start", VAuto),
            ("full", VBoolean False),
            ("reversed", VBoolean False),
            ("indent", VLength (LExact 0 LPt)),
            ("body-indent", VLength (LExact 0.5 LEm)),
            ("spacing", VAuto),
            ("number-align", VAlignment (Just HorizEnd) (Just VertTop))
          ]
      ),
      ( "terms",
        M.fromList
          [ ("tight", VBoolean True),
            ("separator", VContent
              [ Elt "h" Nothing
                  [ ("amount", VLength (LExact 0.6 LEm)),
                    ("weak", VBoolean True) ] ]),
            ("indent", VLength (LExact 0 LPt)),
            ("hanging-indent", VLength (LExact 2 LEm)),
            ("spacing", VAuto)
          ]
      )
    ]

symModule :: M.Map Identifier Val
symModule = M.map VSymbol $ makeSymbolMap typstSymbols

emojiModule :: M.Map Identifier Val
emojiModule = M.map VSymbol $ makeSymbolMap typstEmojis

htmlModule :: M.Map Identifier Val
htmlModule =
  M.fromList $
    [ makeElement
        (Just "html")
        "elem"
        [ ("tag", One TString),
          ("body", One (TContent :|: TNone))
        ],
      makeElement (Just "html") "frame" [("body", One TContent)]
    ]
      ++ map mkTag htmlTags
      ++ map mkVoidTag htmlVoidTags
  where
    mkTag tag =
      makeElement (Just "html") tag [("body", One (TContent :|: TNone))]
    mkVoidTag tag = makeElement (Just "html") tag []

-- | Typed HTML elements (https://typst.app/docs/reference/html/typed/),
-- excluding void elements.
htmlTags :: [Identifier]
htmlTags =
  [ "a", "abbr", "address", "article", "aside", "audio", "b", "bdi",
    "bdo", "blockquote", "body", "button", "canvas", "caption", "cite",
    "code", "colgroup", "data", "datalist", "dd", "del", "details",
    "dfn", "dialog", "div", "dl", "dt", "em", "fieldset", "figcaption",
    "figure", "footer", "form", "h1", "h2", "h3", "h4", "h5", "h6",
    "head", "header", "hgroup", "html", "i", "iframe", "ins", "kbd",
    "label", "legend", "li", "main", "map", "mark", "menu", "meter",
    "nav", "noscript", "object", "ol", "optgroup", "option", "output",
    "p", "picture", "pre", "progress", "q", "rp", "rt", "ruby", "s",
    "samp", "script", "search", "section", "select", "slot", "small",
    "span", "strong", "style", "sub", "summary", "sup", "table",
    "tbody", "td", "template", "textarea", "tfoot", "th", "thead",
    "time", "title", "tr", "u", "ul", "var", "video"
  ]

-- | Void HTML elements, which take no body.
htmlVoidTags :: [Identifier]
htmlVoidTags =
  [ "area", "base", "br", "col", "embed", "hr", "img", "input", "link",
    "meta", "source", "track", "wbr"
  ]

textual :: [(Identifier, Val)]
textual =
  [ makeElement
      Nothing
      "text"
      [ ("color", One TColor),
        ("size", One TLength),
        ("body", One (TContent :|: TString :|: TSymbol))
      ],
    makeElement Nothing "emph" [("body", One TContent)],
    makeElement Nothing "linebreak" [],
    makeElement Nothing "strong" [("body", One TContent)],
    makeElement Nothing "sub" [("body", One TContent)],
    makeElement Nothing "super" [("body", One TContent)],
    makeElement Nothing "strike" [("body", One TContent)],
    makeElement Nothing "smallcaps" [("body", One TContent)],
    makeElement Nothing "underline" [("body", One TContent)],
    makeElement Nothing "overline" [("body", One TContent)],
    makeElement Nothing "highlight" [("body", One TContent)],
    makeElement Nothing "raw" [("text", One TString)],
    makeElement Nothing "smartquote" [],
    makeElement Nothing "lower" [("text", One (TString :|: TContent))],
    ( "lower",
      makeFunction $ do
        val <- nthArg 1
        case val of
          VString t -> pure $ VString $ T.toLower t
          VContent cs -> do
            pos <- lift getPosition
            pure $ VContent . Seq.singleton $ Elt "lower" (Just pos) [("text", VContent cs)]
          _ -> fail "argument must be string or content"
    ),
    ( "upper",
      makeFunction $ do
        val <- nthArg 1
        case val of
          VString t -> pure $ VString $ T.toUpper t
          VContent cs -> do
            pos <- lift getPosition
            pure $ VContent . Seq.singleton $ Elt "upper" (Just pos) [("text", VContent cs)]
          _ -> fail "argument must be string or content"
    )
  ]

layout :: [(Identifier, Val)]
layout =
  [ makeElement
      Nothing
      "align"
      [ ("alignment", One TAlignment),
        ("body", One TContent)
      ],
    makeElement Nothing "skew" [("body", One TContent)],
    makeElement Nothing "block" [("body", One TContent)],
    makeElement Nothing "box" [("body", One TContent)],
    makeElement Nothing "colbreak" [],
    makeElement Nothing "columns" [("count", One TInteger), ("body", One TContent)],
    makeElement Nothing "h" [("amount", One (TLength :|: TRatio :|: TFraction))],
    makeElement Nothing "v" [("amount", One (TLength :|: TRatio :|: TFraction))],
    makeElement Nothing "hide" [("body", One TContent)],
    makeElementWithScope
      Nothing
      "enum"
      [("children", Many TContent)]
      [ makeElement
          (Just "enum")
          "item"
          [ ("number", One (TInteger :|: TNone)),
            ("body", One TContent)
          ]
      ],
    makeElementWithScope
      Nothing
      "list"
      [("children", Many TContent)]
      [makeElement (Just "list") "item" [("body", One TContent)]],
    -- for "measure" see below
    makeElement Nothing "move" [("body", One TContent)],
    -- the fact that pad can take a positional param for a length (= rest) is undocumented!
    makeElement Nothing "pad" [("rest", One (TLength :|: TRatio :|: TNone)), ("body", One TContent)],
    makeElement Nothing "page" [("body", One TContent)],
    makeElement Nothing "pagebreak" [],
    makeElement Nothing "par" [("body", One TContent)],
    makeElement Nothing "parbreak" [],
    makeElement Nothing "place" [("alignment", One (TAlignment :|: TNone)), ("body", One TContent)],
    makeElement Nothing "repeat" [("body", One TContent)],
    makeElement Nothing "rotate" [("angle", One TAngle), ("body", One TContent)],
    -- the fact that scale can take a positional factor is undocumented!
    makeElement Nothing "scale" [("factor", One (TRatio :|: TNone)), ("body", One TContent)],
    makeElement
      Nothing
      "stack"
      [("children", Many (TLength :|: TRatio :|: TFraction :|: TContent))],
    makeElementWithScope Nothing
      "table"
      [("children", Many TContent)]
      [ makeElement (Just "table") "cell" [ ("body", One TContent) ]
      , makeElement (Just "table") "hline" []
      , makeElement (Just "table") "vline" []
      , makeElement (Just "table") "header" [ ("children", Many TContent) ]
      , makeElement (Just "table") "footer" [ ("children", Many TContent) ]
      ],
    makeElementWithScope Nothing
      "grid"
      [("children", Many TContent)]
      [ makeElement (Just "grid") "cell" [ ("body", One TContent) ]
      , makeElement (Just "grid") "hline" []
      , makeElement (Just "grid") "vline" []
      , makeElement (Just "grid") "header" [ ("children", Many TContent) ]
      , makeElement (Just "grid") "footer" [ ("children", Many TContent) ]
      ],
    makeElementWithScope
      Nothing
      "terms"
      [("children", Many TTermItem)]
      [ makeElement
          (Just "terms")
          "item"
          [ ("term", One TContent),
            ("description", One TContent)
          ]
      ],
    ( "measure",
      makeFunction $ do
        -- content <- nthArg 1
        -- styles <- nthArg 2
        pure $
          VDict $
            OM.fromList
              [ ("width", VLength (LExact 1.0 LEm)),
                ("height", VLength (LExact 1.0 LEm))
              ]
    )
    -- these are fake widths so we don't crash...
  ]

visualize :: [(Identifier, Val)]
visualize =
  [ makeElement Nothing "circle" [("body", One (TContent :|: TNone))],
    makeElementWithScope
      Nothing
      "curve"
      [("components", Many TContent)]
      [ makeElement (Just "curve") "move" [("start", One TArray)],
        makeElement (Just "curve") "line" [("end", One TArray)],
        makeElement
          (Just "curve")
          "quad"
          [ ("control", One (TArray :|: TAuto :|: TNone)),
            ("end", One TArray)
          ],
        makeElement
          (Just "curve")
          "cubic"
          [ ("control-start", One (TArray :|: TAuto :|: TNone)),
            ("control-end", One (TArray :|: TNone)),
            ("end", One TArray)
          ],
        makeElement (Just "curve") "close" []
      ],
    makeElement Nothing "ellipse" [("body", One (TContent :|: TNone))],
    makeElement Nothing "image" [("source", One (TString :|: TBytes))],
    makeElement Nothing "line" [],
    makeElement Nothing "polygon" [("vertices", Many TArray)],
    makeElement Nothing "rect" [("body", One (TContent :|: TNone))],
    makeElement Nothing "square" [("body", One (TContent :|: TNone))]
  ]

meta :: [(Identifier, Val)]
meta =
  [ makeElement Nothing "bibliography" [("sources", One (TString :|: TArray :|: TBytes))],
    makeElement Nothing "cite" [("key", One TLabel)],
    makeElement Nothing "document" [("body", One TContent)],
    makeElement Nothing "title" [("body", One TContent)],
    makeElementWithScope
      Nothing
      "figure"
      [("body", One TContent)]
      [makeElement (Just "figure") "caption" [("body", One TContent)]],
    makeElement Nothing "heading" [("body", One TContent)],
    makeElement Nothing "divider" [],
    makeElement Nothing "quote" [("body", One TContent)],
    makeElement Nothing "layout" [("func", One TFunction)],
    makeElement
      Nothing
      "link"
      [ ("dest", One (TString :|: TLabel :|: TDict :|: TLocation)),
        ("body", One TContent)
      ],
    makeElement Nothing "locate" [("func", One TFunction)],
    makeElement
      Nothing
      "numbering"
      [ ("numbering", One (TString :|: TFunction)),
        ("numbers", Many TInteger)
      ],
    makeElementWithScope Nothing "outline"
      []
      [makeElement (Just "outline") "entry"
        [("level", One TInteger),
         ("element", One TContent),
         ("body", One TContent),
         ("fill", One (TContent :|: TNone)),
         ("page", One TContent)]],
    makeElement
      Nothing
      "query"
      [ ("target", One (TLabel :|: TFunction)),
        ("location", One TLocation)
      ],
    makeElement Nothing "metadata" [ ("value", One TAny) ],
    makeElement Nothing "ref" [("target", One TLabel)],
    makeElement Nothing "state" [("key", One TString), ("init", One TAny)],
    makeElementWithScope
      Nothing
      "footnote"
      [("body", One TContent)]
      [makeElement (Just "footnote") "entry" [("note", One TContent)]],
    ("style", makeFunction $ do
        Function f <- nthArg 1
        case applyPureFunction (Function f) [VStyles] of
          Success x -> pure x
          Failure e -> fail e)
  ]

types :: [(Identifier, Val)]
types =
  [ ("array", VType TArray)
  , ("bool", VType TBoolean)
  , ("content", VType TContent)
  , ("dictionary", VType TDict)
  , ("int", VType TInteger)
  , ("float", VType TFloat)
  , ("regex", VType TRegex)
  , ("length", VType TLength)
  , ("alignment", VType TAlignment)
  , ("color", VType TColor)
  -- The stroke type is bound to VType, like other types; stroke(...)
  -- works because VType values are callable via getConstructor.
  , ("stroke", VType TStroke)
  , ("symbol", VType TSymbol)
  , ("str", VType TString)
  , ("label", VType TLabel)
  , ("version", VType TVersion)
  , ("bytes", VType TBytes)
  , ("path", VType TPath)
  ]

colors :: [(Identifier, Val)]
colors =
  [ ("red", VColor $ RGB (0xff % 0xff) (0x41 % 0xff) (0x36 % 0xff) 1),
    ("blue", VColor $ RGB (0x00 % 0xff) (0x74 % 0xff) (0xd9 % 0xff) 1),
    ("black", VColor $ RGB (0x00 % 0xff) (0x00 % 0xff) (0x00 % 0xff) 1),
    ("gray", VColor $ RGB (0xaa % 0xff) (0xaa % 0xff) (0xaa % 0xff) 1),
    ("silver", VColor $ RGB (0xdd % 0xff) (0xdd % 0xff) (0xdd % 0xff) 1),
    ("white", VColor $ RGB (0xff % 0xff) (0xff % 0xff) (0xff % 0xff) 1),
    ("navy", VColor $ RGB (0x00 % 0xff) (0x1f % 0xff) (0x3f % 0xff) 1),
    ("aqua", VColor $ RGB (0x7f % 0xff) (0xdb % 0xff) (0xff % 0xff) 1),
    ("teal", VColor $ RGB (0x39 % 0xff) (0xcc % 0xff) (0xcc % 0xff) 1),
    ("eastern", VColor $ RGB (0x23 % 0xff) (0x9d % 0xff) (0xad % 0xff) 1),
    ("purple", VColor $ RGB (0xb1 % 0xff) (0x0d % 0xff) (0xc9 % 0xff) 1),
    ("fuchsia", VColor $ RGB (0xf0 % 0xff) (0x12 % 0xff) (0xbe % 0xff) 1),
    ("maroon", VColor $ RGB (0x85 % 0xff) (0x14 % 0xff) (0x4b % 0xff) 1),
    ("yellow", VColor $ RGB (0xff % 0xff) (0xdc % 0xff) (0x00 % 0xff) 1),
    ("orange", VColor $ RGB (0xff % 0xff) (0x85 % 0xff) (0x1b % 0xff) 1),
    ("olive", VColor $ RGB (0x3d % 0xff) (0x99 % 0xff) (0x70 % 0xff) 1),
    ("green", VColor $ RGB (0x2e % 0xff) (0xcc % 0xff) (0x40 % 0xff) 1),
    ("lime", VColor $ RGB (0x01 % 0xff) (0xff % 0xff) (0x70 % 0xff) 1)
  ]

directions :: [(Identifier, Val)]
directions =
  [ ("ltr", VDirection Ltr),
    ("rtl", VDirection Rtl),
    ("ttb", VDirection Ttb),
    ("btt", VDirection Btt)
  ]

alignments :: [(Identifier, Val)]
alignments =
  [ ("start", VAlignment (Just HorizStart) Nothing),
    ("end", VAlignment (Just HorizEnd) Nothing),
    ("left", VAlignment (Just HorizLeft) Nothing),
    ("center", VAlignment (Just HorizCenter) Nothing),
    ("right", VAlignment (Just HorizRight) Nothing),
    ("top", VAlignment Nothing (Just VertTop)),
    ("horizon", VAlignment Nothing (Just VertHorizon)),
    ("bottom", VAlignment Nothing (Just VertBottom))
  ]

foundations :: [(Identifier, Val)]
foundations =
  [ ( "assert",
      makeFunctionWithScope
        ( do
            (cond :: Bool) <- nthArg 1
            unless cond $ do
              (msg :: String) <- namedArg "message" "Assertion failed"
              fail msg
            pure VNone
        )
        [ ( "eq",
            makeFunction $ do
              (v1 :: Val) <- nthArg 1
              (v2 :: Val) <- nthArg 2
              unless (comp v1 v2 == Just EQ) $ fail "Assertion failed"
              pure VNone
          ),
          ( "ne",
            makeFunction $ do
              (v1 :: Val) <- nthArg 1
              (v2 :: Val) <- nthArg 2
              unless (comp v1 v2 /= Just EQ) $ fail "Assertion failed"
              pure VNone
          )
        ]
    ),
    ("panic", makeFunction $ allArgs >>= fail . T.unpack .
                 (("panicked with: " <>) . T.unlines . map repr)),
    ("repr", makeFunction $ nthArg 1 >>= pure . VString . repr),
    ( "type",
      makeFunction $ do
        (x :: Val) <- nthArg 1
        pure $ VType $ valType x
    )
  ]

construct :: [(Identifier, Val)]
construct =
  [ ( "cmyk",
      makeFunction $
        VColor <$> (CMYK <$> nthArg 1 <*> nthArg 2 <*> nthArg 3 <*> nthArg 4)
    ),
    ( "counter",
      makeFunction $ do
        (counter :: Counter) <- nthArg 1
        let initializeIfMissing Nothing = Just 0
            initializeIfMissing (Just x) = Just x
        lift $ updateState $ \st ->
          st {evalCounters = M.alter initializeIfMissing counter $ evalCounters st}
        pure $ VCounter counter
    ),
    ("luma", makeFunction $ VColor <$> (Luma <$> nthArg 1)),
    ( "range",
      makeFunction $ do
        first <- nthArg 1
        mbsecond <- nthArg 2
        step <- namedArg "step" 1
        inclusive <- namedArg "inclusive" False
        -- with a zero step, enumFromThenTo never ends
        when (step == (0 :: Integer)) $ fail "range: step must not be zero"
        pure $
          VArray $
            V.fromList $
              map VInteger $
                case (first, mbsecond) of
                  (end, Nothing) ->
                    enumFromThenTo 0 step (if inclusive then end else end - 1)
                  (start, Just end) ->
                    enumFromThenTo
                      start
                      (start + step)
                      ( if inclusive
                          then end
                          else
                            if start < end
                              then end - 1
                              else end + 1
                      )
    ),
    ( "rgb",
      makeFunction $
        VColor
          <$> ( ( RGB
                    <$> (nthArg 1 >>= toRatio)
                    <*> (nthArg 2 >>= toRatio)
                    <*> (nthArg 3 >>= toRatio)
                    <*> ((nthArg 4 >>= toRatio) `mplus` pure 1.0)
                )
                  <|> (nthArg 1 >>= hexToRGB)
              )
    ),
    ( "lorem",
      makeFunction $ do
        (num :: Int) <- nthArg 1
        pure $ VString $ T.unwords $ take num loremWords
    )
  ]

-- | The stroke() constructor, also used by getConstructor for TStroke.
strokeConstructor :: Val
strokeConstructor =
  makeFunction $ do
    base <-
      nthArg 1 >>= \case
        VNone -> pure emptyStroke
        VStroke s -> pure s
        VColor c -> pure emptyStroke { paint = Just c }
        VLength l -> pure emptyStroke { thickness = Just l }
        VDict m -> strokeFromDict m
        _ -> fail "expected stroke, color, length, or dictionary"
    -- getNamed (not namedArg) so an explicit `none` is distinguishable
    -- from an absent argument; like `auto`, it resets the field.
    -- (typst errors on `none` here, and rejects combining a base with
    -- named arguments.)
    --
    -- This can't be reduced to `mergeStrokes base <$> strokeFromDict
    -- named`: mergeStrokes falls back to the base field when a named
    -- argument is explicitly none or auto, so a reset would silently
    -- become an inherit.
    mbPaint <- getNamed "paint"
    mbThickness <- getNamed "thickness"
    mbCap <- getNamed "cap"
    mbJoin <- getNamed "join"
    mbMiterLimit <- getNamed "miter-limit"
    -- A named argument overrides the base field; auto or none resets it.
    let override get f mb = case mb of
          Nothing -> pure (get base)
          Just VAuto -> pure Nothing
          Just VNone -> pure Nothing
          Just v -> Just <$> f v
    paintValue <- override paint asColor mbPaint
    thicknessValue <- override thickness asLength mbThickness
    capValue <- override cap asLineCap mbCap
    joinValue <- override join asLineJoin mbJoin
    miterLimitValue <- override miterLimit asMiterLimit mbMiterLimit
    pure $
      VStroke $
        emptyStroke
          { paint = paintValue,
            thickness = thicknessValue,
            cap = capValue,
            join = joinValue,
            miterLimit = miterLimitValue
          }

loremWords :: [Text]
loremWords =
  cycle $
    T.words $
      "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do\
      \ eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut\
      \ enim ad minim veniam, quis nostrud exercitation ullamco laboris\
      \ nisi ut aliquip ex ea commodo consequat.  Duis aute irure dolor in\
      \ reprehenderit in voluptate velit esse cillum dolore eu fugiat\
      \ nulla pariatur. Excepteur sint occaecat cupidatat non proident,\
      \ sunt in culpa qui officia deserunt mollit anim id est laborum."

toRatio :: MonadFail m => Val -> m Rational
toRatio (VRatio r) = pure r
toRatio (VInteger i) = pure $ i % 255
toRatio _ = fail "cannot convert to rational"

hexToRGB :: MonadFail m => Val -> m Color
hexToRGB (VString s) = do
  let s' = T.dropWhile (== '#') s
  parts <-
    map (fmap (% 255) . readMaybe . T.unpack . ("0x" <>))
      <$> case T.length s' of
        3 -> pure $ T.chunksOf 1 s'
        4 -> pure $ T.chunksOf 1 s'
        6 -> pure $ T.chunksOf 2 s'
        8 -> pure $ T.chunksOf 2 s'
        _ -> fail "hex string must be 3, 4, 6, or 8 digits"
  case parts of
    [Just r, Just g, Just b] -> pure $ RGB r g b 1.0
    [Just r, Just g, Just b, Just o] -> pure $ RGB r g b o
    _ -> fail "could not read string as hex color"
hexToRGB _ = fail "expected string"

loadResolvedLazyBytes :: Monad m => FilePath -> MP m BL.ByteString
loadResolvedLazyBytes path = do
  operations <- evalOperations <$> getState
  lift $ BL.fromStrict <$> loadBytes operations path

loadFileText :: Monad m => FilePath -> MP m T.Text
loadFileText fp = getPath fp >>= loadResolvedText

loadResolvedText :: Monad m => FilePath -> MP m T.Text
loadResolvedText path = do
  operations <- evalOperations <$> getState
  lift $ TE.decodeUtf8 <$> loadBytes operations path

-- | Resolve a string or path value to a 'FilePath'. Paths are
-- already resolved; strings are resolved relative to the current file.
resolvePathVal :: Monad m => Val -> MP m FilePath
resolvePathVal (VPath fp) = pure fp
resolvePathVal (VString fp) = getPath (T.unpack fp)
resolvePathVal v = fail $ "expected string or path, got " <> show (valType v)

-- a leading / = relative to package root
getPath :: Monad m => FilePath -> MP m FilePath
getPath ('/':fp') = do
  root <- evalPackageRoot <$> getState
  pure $ root </> fp'
getPath fp = do
  pkgroot <- evalPackageRoot <$> getState
  localdir <- evalLocalDir <$> getState
  pure $ normalise $ pkgroot </> localdir </> fp

getUTCTime :: Monad m => MP m UTCTime
getUTCTime = getState >>= lift . currentUTCTime . evalOperations

time :: [(Identifier, Val)]
time =
  [ ( "datetime", makeFunctionWithScope
      (do
         mbyear <- namedArg "year" Nothing
         mbmonth <- namedArg "month" Nothing
         mbday <- namedArg "day" Nothing
         let mbdate = case (mbyear, mbmonth, mbday) of
                        (Just yr, Just mo, Just da) -> fromGregorianValid yr mo da
                        _ -> Nothing
         mbhour <- namedArg "hour" Nothing
         mbminute <- namedArg "minute" Nothing
         mbsecond <- namedArg "second" Nothing
         let mbtime = case (mbhour, mbminute, mbsecond) of
                        (Just hr, Just mi, Just se) ->
                          Just $ secondsToDiffTime $ (hr * 60 * 60) + (mi * 60) + se
                        _ -> Nothing
         pure $ VDateTime mbdate mbtime)
      [ ("today", makeFunction $ do
            utcTime <- lift getUTCTime
            pure $ VDateTime (Just (utctDay utcTime)) (Just (utctDayTime utcTime)) ) ]
     )
  ]

dataLoading :: [(Identifier, Val)]
dataLoading =
  [ ( "csv",
      makeFunction $ do
        arg <- nthArg 1
        bs <- lift $ resolvePathVal arg >>= loadResolvedLazyBytes
        case Csv.decode Csv.NoHeader bs of
          Left e -> fail e
          Right (v :: V.Vector (V.Vector String)) ->
            pure $ VArray $ V.map (VArray . V.map (VString . T.pack)) v
    ),
    ( "json",
      makeFunction $ do
        bs <- getFileOrBytes
        case Aeson.eitherDecode bs of
          Left e -> fail e
          Right (v :: Val) -> pure v
    ),
    ( "yaml",
      makeFunction $ do
        bs <- getFileOrBytes
        case Yamlet.decode (BL.toStrict bs) of
          Left es -> fail $ unlines $ map (Yamlet.prettyError "yaml") $ NE.toList es
          Right (v :: Val) -> pure v
    ),
    ( "read",
      makeFunction $ do
        v <- nthArg 1
        fp <- lift $ resolvePathVal v
        enc <- namedArg "encoding" (VString "utf-8")
        case enc of
          VNone -> do bs <- lift $ loadResolvedLazyBytes fp
                      pure $ VBytes $ BL.toStrict bs
          _ -> do t <- lift $ loadResolvedText fp
                  pure $ VString t
    ),
    ( "toml",
      makeFunction $ do
        bs <- getFileOrBytes
        case Toml.decode (TE.decodeUtf8 $ BL.toStrict bs) of
          Toml.Failure e -> fail (unlines ("toml errors:" : e))
          Toml.Success _ v -> pure v
    ),
    ( "xml",
      makeFunction $ do
        bs <- getFileOrBytes
        case XML.parse (BL.toStrict bs) of
          Left e -> fail $ "failed to parse xml file: " <> errorMessage e
                      <> " in line " <> show (errorLine e)
          -- The result is built strictly: names, attribute values and text
          -- point into the input, and a lazy value left in the result would
          -- keep the whole document in memory. Decoding to Text copies.
          Right doc -> pure $! VArray $! V.singleton $! eltToDict (XML.root doc)
            where
              -- Names without their namespace prefix, as in typst.
              localName n = TE.decodeUtf8 $ case B.elemIndex 58 n of
                Just i -> B.drop (i + 1) n
                Nothing -> n
              isNamespaceDecl n = n == "xmlns" || "xmlns:" `B.isPrefixOf` n
              forceList xs = foldr seq () xs `seq` xs
              strictPair k v = k `seq` v `seq` (k, v)
              eltToDict elt =
                let !tag = VString $ localName (XML.name elt)
                    !attrs =
                      VDict $! OM.fromList $! forceList
                        [ strictPair (Identifier (localName k)) (VString (TE.decodeUtf8 v))
                        | Attribute k v <- XML.attributes elt,
                          not (isNamespaceDecl k)
                        ]
                    !children =
                      VArray $! V.fromList $! forceList (nodesToVals (XML.children elt))
                 in VDict $!
                      OM.fromList
                        [("tag", tag), ("attrs", attrs), ("children", children)]
              -- Adjacent text and CDATA become one string; comments and
              -- processing instructions are dropped.
              nodesToVals [] = []
              nodesToVals ns@(n : rest) = case XML.kind n of
                XML.ElementNode -> eltToDict n : nodesToVals rest
                k | isText k ->
                      let (ts, ns') = span (isText . XML.kind) ns
                       in VString (TE.decodeUtf8 (B.concat (map XML.text ts)))
                            : nodesToVals ns'
                _ -> nodesToVals rest
              isText k = k == XML.TextNode || k == XML.CDataNode
    )
  ]

applyPureFunction :: Function -> [Val] -> Attempt Val
applyPureFunction (Function f) vals =
  let args = Arguments vals OM.empty
   in case runParserT (f args) initialEvalState "" [] of
        Failure s -> Failure s
        Success (Left s) -> Failure $ show s
        Success (Right v) -> Success v

initialEvalState :: MonadFail m => EvalState m
initialEvalState =
  emptyEvalState { evalIdentifiers = [(BlockScope, mempty)]
                 , evalMathIdentifiers = [(BlockScope, mathModule <> symModule)]
                 , evalStandardIdentifiers = [(BlockScope, standardModule)]
                 }

getFileOrBytes :: Monad m => ReaderT Arguments (MP m) BL.ByteString
getFileOrBytes = do
  v <- nthArg 1
  case v of
    VBytes bs -> pure $ BL.fromStrict bs
    _ -> lift $ resolvePathVal v >>= loadResolvedLazyBytes

-- | Build a 'Stroke' from a dictionary such as
-- @(paint: red, thickness: 2pt)@.
strokeFromDict :: MonadFail m => OM.OMap Identifier Val -> m Stroke
strokeFromDict m = do
  let field k f = case OM.lookup k m of
        Nothing -> pure Nothing
        Just VAuto -> pure Nothing
        Just VNone -> pure Nothing
        Just v -> Just <$> f v
  paintValue <- field "paint" asColor
  thicknessValue <- field "thickness" asLength
  capValue <- field "cap" asLineCap
  joinValue <- field "join" asLineJoin
  miterLimitValue <- field "miter-limit" asMiterLimit
  -- Unknown keys (e.g. `dash` until it is supported) are ignored;
  -- typst rejects them.
  pure $
    emptyStroke
      { paint = paintValue,
        thickness = thicknessValue,
        cap = capValue,
        join = joinValue,
        miterLimit = miterLimitValue
      }

asColor :: MonadFail m => Val -> m Color
asColor (VColor c) = pure c
asColor _ = fail "paint must be a color"

asLength :: MonadFail m => Val -> m Length
asLength (VLength l) = pure l
asLength _ = fail "thickness must be a length"

-- typst only defines these for specific strings, but we accept any
-- string (a superset of what typst accepts).
asLineCap :: MonadFail m => Val -> m Text
asLineCap (VString s) = pure s
asLineCap _ = fail "cap must be a string"

asLineJoin :: MonadFail m => Val -> m Text
asLineJoin (VString s) = pure s
asLineJoin _ = fail "join must be a string"

asMiterLimit :: MonadFail m => Val -> m Double
asMiterLimit (VFloat x) = pure x
asMiterLimit (VInteger x) = pure (fromIntegral x)
asMiterLimit (VRatio x) = pure (fromRational x)
asMiterLimit _ = fail "miter-limit must be a number"
