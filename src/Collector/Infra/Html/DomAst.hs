{-# LANGUAGE DerivingStrategies #-}

module Collector.Infra.Html.DomAst
  ( HtmlNode (..)
  , PrunePolicy (..)
  , defaultPrunePolicy
  , aiModePrunePolicy
  , isVoidTag
  , stripRawTagBlocks
  , buildHtmlTree
  , hasClass
  , attrEq
  , firstNonEmptyText
  , findTopMost
  , findFirst
  , findAll
  , pruneNoise
  , shouldPruneElem
  ) where

import Data.Char (isSpace)
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Text.HTML.TagSoup (Tag (..))

data HtmlNode
  = HtmlElem Text [(Text, Text)] [HtmlNode]
  | HtmlText Text
  deriving stock (Eq, Show)

type OpenFrame = (Text, [(Text, Text)], [HtmlNode])

data PrunePolicy = PrunePolicy
  { ppDropA11y :: Bool
  , ppA11yClasses :: [Text]
  , ppNoiseClasses :: [Text]
  , ppNoiseAttrs :: [Text]
  , ppNoiseAttrPairs :: [(Text, Text)]
  , ppSuuidPrefixes :: [Text]
  , ppToolbarXids :: [Text]
  , ppUiRoles :: [Text]
  }
  deriving stock (Eq, Show)

defaultPrunePolicy :: PrunePolicy
defaultPrunePolicy =
  PrunePolicy
    { ppDropA11y = True
    , ppA11yClasses = []
    , ppNoiseClasses = []
    , ppNoiseAttrs = ["hidden", "data-ignore-copy", "data-skip-highlighting"]
    , ppNoiseAttrPairs = [("aria-hidden", "true")]
    , ppSuuidPrefixes = []
    , ppToolbarXids = []
    , ppUiRoles = ["button", "dialog", "alert", "status", "progressbar", "menu", "menuitem", "listbox"]
    }

aiModePrunePolicy :: Bool -> PrunePolicy
aiModePrunePolicy dropA11y =
  defaultPrunePolicy
    { ppDropA11y = dropA11y
    , ppA11yClasses = ["iMqumd"]
    , ppNoiseClasses =
        [ "Wg1cdb" -- inline citation pills
        , "NMq1me" -- citation chip anchor/button wrapper
        , "Ioqnib" -- corroboration sidebar list item
        , "hJYS7c" -- corroboration sidebar list
        , "RkJvxe" -- copy toast status
        , "UrecDd" -- thumbs up/down feedback bar
        , "YOTKvb" -- more-options menu
        , "KmyaV"  -- "N sites" footer pill
        , "tHaXU"  -- hover tooltip popups ("Copy", "Copied", "Share")
        ]
    , ppNoiseAttrs =
        [ "hidden"
        , "data-ignore-copy"
        , "data-skip-highlighting"
        , "data-crb-el"
        ]
    , ppNoiseAttrPairs =
        [ ("aria-hidden", "true")
        , ("data-container-id", "rhs-col")
        , ("data-subtree", "aimfl")
        ]
    , ppSuuidPrefixes = ["nCd0md|", "X1OVdc|", "wLmfXb|", "eXTog|"]
    , ppToolbarXids =
        [ "Gd7Hsc"
        , "YruvMc"
        , "x92FHb"
        , "a2jnbe"
        , "aim-aside-initial-corroboration-container"
        ]
    }

isVoidTag :: Text -> Bool
isVoidTag t =
  t
    `elem` [ "area"
           , "base"
           , "br"
           , "col"
           , "embed"
           , "hr"
           , "img"
           , "input"
           , "link"
           , "meta"
           , "param"
           , "source"
           , "track"
           , "wbr"
           ]

stripRawTagBlocks :: [Text] -> [Tag Text] -> [Tag Text]
stripRawTagBlocks rawNames = go Nothing (0 :: Int)
  where
    go _ _ [] = []
    go Nothing _ (t@(TagOpen name _) : rest) =
      let low = T.toLower name
       in if low `elem` rawNames
            then go (Just low) 1 rest
            else t : go Nothing 0 rest
    go Nothing _ (t : rest) = t : go Nothing 0 rest
    go (Just target) depth (TagOpen name _ : rest)
      | T.toLower name == target = go (Just target) (depth + 1) rest
      | otherwise = go (Just target) depth rest
    go (Just target) depth (TagClose name : rest)
      | T.toLower name == target =
          if depth <= 1
            then go Nothing 0 rest
            else go (Just target) (depth - 1) rest
      | otherwise = go (Just target) depth rest
    go active depth (_ : rest) = go active depth rest

buildHtmlTree :: [Tag Text] -> [HtmlNode]
buildHtmlTree = go [] [] . stripRawTagBlocks ["script", "style", "noscript", "svg"]
  where
    addChild :: HtmlNode -> [HtmlNode] -> [OpenFrame] -> ([HtmlNode], [OpenFrame])
    addChild node roots [] = (node : roots, [])
    addChild node roots ((n, a, kids) : rest) = (roots, (n, a, node : kids) : rest)

    popOne :: [HtmlNode] -> [OpenFrame] -> ([HtmlNode], [OpenFrame])
    popOne roots [] = (roots, [])
    popOne roots ((n, a, revKids) : rest) =
      addChild (HtmlElem n a (reverse revKids)) roots rest

    popUntil :: Text -> [HtmlNode] -> [OpenFrame] -> ([HtmlNode], [OpenFrame])
    popUntil _ roots [] = (roots, [])
    popUntil target roots stack@((n, _, _) : _)
      | n == target = popOne roots stack
      | otherwise =
          let (roots', stack') = popOne roots stack
           in popUntil target roots' stack'

    go :: [HtmlNode] -> [OpenFrame] -> [Tag Text] -> [HtmlNode]
    go roots [] [] = reverse roots
    go roots stack [] =
      let (roots', stack') = popOne roots stack
       in go roots' stack' []
    go roots stack (TagOpen rawName rawAttrs : ts) =
      let name = T.toLower rawName
          attrs = [(T.toLower k, v) | (k, v) <- rawAttrs]
       in if isVoidTag name
            then
              let (roots', stack') = addChild (HtmlElem name attrs []) roots stack
               in go roots' stack' ts
            else go roots ((name, attrs, []) : stack) ts
    go roots stack (TagClose rawName : ts) =
      let name = T.toLower rawName
       in if isVoidTag name || not (any (\(n, _, _) -> n == name) stack)
            then go roots stack ts
            else
              let (roots', stack') = popUntil name roots stack
               in go roots' stack' ts
    go roots stack (TagText txt : ts) =
      let (roots', stack') = addChild (HtmlText txt) roots stack
       in go roots' stack' ts
    go roots stack (TagComment txt : ts) =
      let (roots', stack') = addChild (HtmlElem "!--" [("data-comment", txt)] []) roots stack
       in go roots' stack' ts
    go roots stack (_ : ts) = go roots stack ts

hasClass :: Text -> [(Text, Text)] -> Bool
hasClass cls attrs =
  case lookup "class" attrs of
    Nothing -> False
    Just c -> cls `elem` T.words c

attrEq :: Text -> Text -> [(Text, Text)] -> Bool
attrEq k v attrs = lookup k attrs == Just v

firstNonEmptyText :: [Maybe Text] -> Maybe Text
firstNonEmptyText [] = Nothing
firstNonEmptyText (Just t : rest)
  | not (T.null (T.strip t)) = Just (T.strip t)
  | otherwise = firstNonEmptyText rest
firstNonEmptyText (Nothing : rest) = firstNonEmptyText rest

findTopMost :: (HtmlNode -> Bool) -> [HtmlNode] -> [HtmlNode]
findTopMost p = concatMap step
  where
    step node
      | p node = [node]
      | HtmlElem _ _ kids <- node = findTopMost p kids
      | otherwise = []

findFirst :: (HtmlNode -> Bool) -> [HtmlNode] -> Maybe HtmlNode
findFirst p nodes = listToMaybe (findAll p nodes)

findAll :: (HtmlNode -> Bool) -> [HtmlNode] -> [HtmlNode]
findAll p = concatMap step
  where
    step node =
      let here = [node | p node]
          below = case node of
            HtmlElem _ _ kids -> findAll p kids
            HtmlText _ -> []
       in here <> below

pruneNoise :: PrunePolicy -> HtmlNode -> Maybe HtmlNode
pruneNoise policy node =
  case node of
    HtmlText _ -> Just node
    HtmlElem tag attrs kids
      | shouldPruneElem policy tag attrs -> Nothing
      | otherwise -> Just (HtmlElem tag attrs (mapMaybe (pruneNoise policy) kids))

shouldPruneElem :: PrunePolicy -> Text -> [(Text, Text)] -> Bool
shouldPruneElem policy tag attrs =
  tag `elem` ["script", "style", "noscript", "svg", "button", "nav", "form", "input", "textarea", "!--"]
    || any (\k -> isJust (lookup k attrs)) policy.ppNoiseAttrs
    || any (\(k, v) -> attrEq k v attrs) policy.ppNoiseAttrPairs
    || hasHiddenStyle attrs
    || (policy.ppDropA11y && any (`hasClass` attrs) policy.ppA11yClasses)
    || any (`hasClass` attrs) policy.ppNoiseClasses
    || hasCitationSuuid attrs
    || hasToolbarXid attrs
    || hasUiRole attrs
  where
    hasHiddenStyle as =
      case lookup "style" as of
        Nothing -> False
        Just st ->
          let compact = T.filter (not . isSpace) (T.toLower st)
           in "display:none" `T.isInfixOf` compact
                || "visibility:hidden" `T.isInfixOf` compact

    hasCitationSuuid as =
      case lookup "data-suuid" as of
        Nothing -> False
        Just s -> any (`T.isPrefixOf` s) policy.ppSuuidPrefixes

    hasToolbarXid as =
      case lookup "data-xid" as of
        Nothing -> False
        Just x -> x `elem` policy.ppToolbarXids

    hasUiRole as =
      case lookup "role" as of
        Nothing -> False
        Just r -> r `elem` policy.ppUiRoles
