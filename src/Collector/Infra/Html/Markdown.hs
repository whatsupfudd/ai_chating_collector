module Collector.Infra.Html.Markdown
  ( htmlTagsToMarkdown
  , renderNodesToMarkdown
  , isHeadingNode
  , renderBlock
  , renderInlines
  , renderTable
  , renderCodeBlock
  , sanitizeChars
  , cleanInlineText
  , joinInlineChunks
  ) where

import Collector.Infra.Html.DomAst
  ( HtmlNode (..)
  , PrunePolicy
  , attrEq
  , buildHtmlTree
  , findAll
  , findFirst
  , firstNonEmptyText
  , hasClass
  , pruneNoise
  )
import Collector.Infra.Html.WireDecode (cleanGoogleHref)
import Data.Char (isSpace)
import Data.List (foldl')
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Text.HTML.TagSoup (Tag)
import Text.Read (readMaybe)

htmlTagsToMarkdown :: PrunePolicy -> [Tag Text] -> Text
htmlTagsToMarkdown policy tags =
  let nodes = mapMaybe (pruneNoise policy) (buildHtmlTree tags)
   in renderNodesToMarkdown nodes

renderNodesToMarkdown :: [HtmlNode] -> Text
renderNodesToMarkdown nodes =
  T.strip (T.intercalate "\n\n" (concatMap (renderBlock 0) nodes))

isHeadingNode :: HtmlNode -> Bool
isHeadingNode (HtmlElem tag attrs _) =
  tag `elem` ["h1", "h2", "h3", "h4", "h5", "h6"]
    || attrEq "role" "heading" attrs
    || hasClass "otQkpb" attrs
isHeadingNode _ = False

headingLevel :: Text -> [(Text, Text)] -> Int
headingLevel tag attrs =
  let rawLevel =
        case tag of
          "h1" -> Just 1
          "h2" -> Just 2
          "h3" -> Just 3
          "h4" -> Just 4
          "h5" -> Just 5
          "h6" -> Just 6
          _ -> lookup "aria-level" attrs >>= readMaybe . T.unpack
   in max 3 (min 6 (fromMaybe 3 rawLevel))

isBlockNode :: HtmlNode -> Bool
isBlockNode (HtmlText _) = False
isBlockNode n@(HtmlElem tag _ kids)
  | isHeadingNode n = True
  | tag
      `elem` [ "p"
             , "div"
             , "section"
             , "article"
             , "main"
             , "aside"
             , "header"
             , "footer"
             , "ul"
             , "ol"
             , "li"
             , "pre"
             , "table"
             , "blockquote"
             , "hr"
             , "details"
             , "figure"
             ] =
      True
  | otherwise = any isBlockNode kids

data ChildGroup
  = InlineGroup [HtmlNode]
  | BlockSingle HtmlNode

groupChildren :: [HtmlNode] -> [ChildGroup]
groupChildren = foldr step []
  where
    step node acc
      | isBlockNode node = BlockSingle node : acc
      | otherwise =
          case acc of
            (InlineGroup ns : rest) -> InlineGroup (node : ns) : rest
            _ -> InlineGroup [node] : acc

renderBlock :: Int -> HtmlNode -> [Text]
renderBlock _ (HtmlText txt) =
  let s = T.strip (cleanInlineText txt)
   in [s | not (T.null s)]
renderBlock depth node@(HtmlElem tag attrs kids)
  | Just tex <- extractBlockLatex tag attrs kids =
      ["$$\n" <> tex <> "\n$$"]
  | isHeadingNode node =
      let lvl = headingLevel tag attrs
          hashes = T.replicate lvl "#"
          title = renderInlines kids
       in [hashes <> " " <> title | not (T.null title)]
  | tag == "hr" = ["---"]
  | tag == "pre" = [renderCodeBlock attrs kids]
  | tag == "ul" =
      let ls = renderList depth False kids
       in [ls | not (T.null ls)]
  | tag == "ol" =
      let ls = renderList depth True kids
       in [ls | not (T.null ls)]
  | tag == "table" =
      let tbl = renderTable node
       in [tbl | not (T.null tbl)]
  | tag == "blockquote" =
      let inner = T.intercalate "\n\n" (renderMixedChildren depth kids)
          quoted = T.intercalate "\n" [if T.null l then ">" else "> " <> l | l <- T.lines inner]
       in [quoted | not (T.null (T.strip inner))]
  | otherwise =
      if any isBlockNode kids
        then renderMixedChildren depth kids
        else
          let para = renderInlines kids
           in [para | not (T.null para)]

renderMixedChildren :: Int -> [HtmlNode] -> [Text]
renderMixedChildren depth kids =
  concatMap renderGroup (groupChildren kids)
  where
    renderGroup (InlineGroup ns) =
      let txt = renderInlines ns
       in [txt | not (T.null txt)]
    renderGroup (BlockSingle b) = renderBlock depth b

extractLatexAnnotation :: [(Text, Text)] -> [HtmlNode] -> Maybe Text
extractLatexAnnotation attrs kids =
  firstNonEmptyText
    [ lookup "data-tex" attrs
    , lookup "data-latex" attrs
    , fmap extractRaw (findFirst isTexAnnotation kids)
    ]
  where
    isTexAnnotation (HtmlElem "annotation" a _) =
      maybe False ("tex" `T.isInfixOf`) (T.toLower <$> lookup "encoding" a)
    isTexAnnotation _ = False

    extractRaw (HtmlText t) = t
    extractRaw (HtmlElem _ _ ks) = T.concat (map extractRaw ks)

extractBlockLatex :: Text -> [(Text, Text)] -> [HtmlNode] -> Maybe Text
extractBlockLatex tag attrs kids
  | (tag == "math" && attrEq "display" "block" attrs) || hasClass "katex-display" attrs =
      extractLatexAnnotation attrs kids
  | otherwise = Nothing

renderCodeBlock :: [(Text, Text)] -> [HtmlNode] -> Text
renderCodeBlock attrs kids =
  let lang = fromMaybe "" (detectCodeLang attrs kids)
      rawCode = sanitizeChars (extractRawText kids)
      trimmedCode = T.dropWhile (== '\n') (T.dropWhileEnd isSpace rawCode)
      fence = if "```" `T.isInfixOf` trimmedCode then "````" else "```"
   in fence <> lang <> "\n" <> trimmedCode <> "\n" <> fence
  where
    extractRawText = T.concat . map nodeRaw
    nodeRaw (HtmlText t) = t
    nodeRaw (HtmlElem "br" _ _) = "\n"
    nodeRaw (HtmlElem _ _ ks) = extractRawText ks

    detectCodeLang as ks =
      langFromAttrs as
        `orMaybe` (findFirst isCodeElem ks >>= \(HtmlElem _ ca _) -> langFromAttrs ca)

    isCodeElem (HtmlElem "code" _ _) = True
    isCodeElem _ = False

    langFromAttrs as =
      lookup "data-lang" as
        `orMaybe` lookup "data-language" as
        `orMaybe` (lookup "class" as >>= extractLangClass . T.words)

    extractLangClass [] = Nothing
    extractLangClass (c : cs)
      | Just l <- T.stripPrefix "language-" c, not (T.null l) = Just l
      | Just l <- T.stripPrefix "lang-" c, not (T.null l) = Just l
      | otherwise = extractLangClass cs

    orMaybe (Just x) _ = Just x
    orMaybe Nothing y = y

renderList :: Int -> Bool -> [HtmlNode] -> Text
renderList depth isOrdered kids =
  let liNodes = collectListItems kids
      markers =
        if isOrdered
          then [T.pack (show i) <> ". " | i <- [1 :: Int ..]]
          else repeat "- "
      rendered = mapMaybe id (zipWith (renderListItem depth) markers liNodes)
   in T.intercalate "\n" rendered
  where
    collectListItems [] = []
    collectListItems (n@(HtmlElem "li" _ _) : rest) = n : collectListItems rest
    collectListItems (HtmlElem t _ inner : rest)
      | t `notElem` ["ul", "ol"] = collectListItems inner <> collectListItems rest
    collectListItems (_ : rest) = collectListItems rest

renderListItem :: Int -> Text -> HtmlNode -> Maybe Text
renderListItem depth marker (HtmlElem _ _ kids) =
  let baseIndent = T.replicate (depth * 2) " "
      contIndent = T.replicate ((depth + 1) * 2) " "
      groups = groupChildren kids
      renderedGroups = mapMaybe (renderItemGroup contIndent) groups
   in case renderedGroups of
        [] -> Nothing
        ((_, firstTxt) : rest) ->
          let firstLines = T.lines firstTxt
              headedFirst =
                case firstLines of
                  [] -> baseIndent <> T.stripEnd marker
                  (l : ls) ->
                    T.intercalate "\n" ((baseIndent <> marker <> l) : map (contIndent <>) ls)
              tailTxt =
                concatMap
                  (\(isSubList, txt) -> if isSubList then ["\n" <> txt] else ["\n\n" <> txt])
                  rest
           in Just (headedFirst <> T.concat tailTxt)
  where
    renderItemGroup _ (InlineGroup ns) =
      let t = renderInlines ns
       in if T.null t then Nothing else Just (False, t)
    renderItemGroup _ (BlockSingle b@(HtmlElem tag _ _))
      | tag `elem` ["ul", "ol"] =
          let sub = T.intercalate "\n" (renderBlock (depth + 1) b)
           in if T.null sub then Nothing else Just (True, sub)
    renderItemGroup contIndent (BlockSingle b) =
      let sub = T.intercalate "\n\n" (renderBlock (depth + 1) b)
          indented = T.intercalate "\n" [if T.null l then "" else contIndent <> l | l <- T.lines sub]
       in if T.null (T.strip sub) then Nothing else Just (False, indented)
renderListItem _ _ _ = Nothing

renderTable :: HtmlNode -> Text
renderTable tableNode =
  let trNodes = findAll isTr [tableNode]
      rows = filter (not . null) (map extractCells trNodes)
      colCount = foldl' max 0 (map length rows)
   in case rows of
        [] -> ""
        _ | colCount == 0 -> ""
        (hdr : bodyRows) ->
          let padRow r = take colCount (r <> repeat "")
              fmtRow r = "| " <> T.intercalate " | " (padRow r) <> " |"
              sepRow = "| " <> T.intercalate " | " (replicate colCount "---") <> " |"
           in T.intercalate "\n" (fmtRow hdr : sepRow : map fmtRow bodyRows)
  where
    isTr (HtmlElem "tr" _ _) = True
    isTr _ = False

    extractCells (HtmlElem _ _ kids) =
      [ escapeCell (renderInlines cellKids)
      | HtmlElem cellTag _ cellKids <- kids
      , cellTag `elem` ["th", "td"]
      ]
    extractCells _ = []

    escapeCell =
      T.replace "|" "\\|"
        . T.intercalate "<br>"
        . filter (not . T.null)
        . map T.strip
        . T.lines

renderInlines :: [HtmlNode] -> Text
renderInlines = T.strip . renderInlineNodes

renderInlineNodes :: [HtmlNode] -> Text
renderInlineNodes = joinInlineChunks . map renderOneInline
  where
    renderOneInline (HtmlText txt) = cleanInlineText txt
    renderOneInline (HtmlElem tag attrs kids)
      | tag == "br" = "\n"
      | tag == "math" || hasClass "katex" attrs
      , Just tex <- extractLatexAnnotation attrs kids =
          "$" <> T.strip tex <> "$"
      | tag `elem` ["strong", "b", "mark"] = wrapInlineMarker "**" (renderInlineNodes kids)
      | tag `elem` ["em", "i"] = wrapInlineMarker "*" (renderInlineNodes kids)
      | tag `elem` ["del", "s"] = wrapInlineMarker "~~" (renderInlineNodes kids)
      | tag == "code" = renderInlineCode (extractInlineCodeText kids)
      | tag == "a" = renderInlineLink attrs kids
      | otherwise = renderInlineNodes kids

    extractInlineCodeText = T.concat . map codeTxt
    codeTxt (HtmlText t) = t
    codeTxt (HtmlElem _ _ ks) = extractInlineCodeText ks

renderInlineLink :: [(Text, Text)] -> [HtmlNode] -> Text
renderInlineLink attrs kids =
  let rawInner = renderInlineNodes kids
      label = T.strip rawInner
      lead = if not (T.null rawInner) && isSpace (T.head rawInner) then " " else ""
      trail = if not (T.null rawInner) && isSpace (T.last rawInner) then " " else ""
      href = maybe "" cleanGoogleHref (lookup "href" attrs)
      badHref =
        T.null href
          || "javascript:" `T.isPrefixOf` T.toLower href
          || "#" `T.isPrefixOf` href
   in if T.null label
        then ""
        else
          if badHref
            then lead <> label <> trail
            else lead <> "[" <> label <> "](" <> href <> ")" <> trail

wrapInlineMarker :: Text -> Text -> Text
wrapInlineMarker marker raw =
  let core = T.strip raw
      lead = if not (T.null raw) && isSpace (T.head raw) then " " else ""
      trail = if not (T.null raw) && isSpace (T.last raw) then " " else ""
   in if T.null core
        then ""
        else lead <> marker <> core <> marker <> trail

renderInlineCode :: Text -> Text
renderInlineCode raw =
  let cleaned = sanitizeChars raw
      core = T.strip cleaned
      lead = if not (T.null cleaned) && isSpace (T.head cleaned) then " " else ""
      trail = if not (T.null cleaned) && isSpace (T.last cleaned) then " " else ""
   in if T.null core
        then ""
        else
          let fence = if "`" `T.isInfixOf` core then "``" else "`"
              padded =
                if "`" `T.isPrefixOf` core || "`" `T.isSuffixOf` core
                  then " " <> core <> " "
                  else core
           in lead <> fence <> padded <> fence <> trail

sanitizeChars :: Text -> Text
sanitizeChars =
  T.replace "\x00a0" " "
    . T.filter (\c -> c /= '\x2060' && c /= '\x200b' && c /= '\r')

cleanInlineText :: Text -> Text
cleanInlineText raw =
  let s = sanitizeChars raw
   in if T.null s
        then ""
        else
          let parts = T.words s
              hasLead = isSpace (T.head s)
              hasTrail = isSpace (T.last s)
           in case parts of
                [] -> " "
                _ ->
                  (if hasLead then " " else "")
                    <> T.unwords parts
                    <> (if hasTrail then " " else "")

joinInlineChunks :: [Text] -> Text
joinInlineChunks = foldl' step ""
  where
    step acc chunk
      | T.null chunk = acc
      | T.null acc = chunk
      | T.last acc == '\n' = acc <> T.dropWhile (== ' ') chunk
      | T.head chunk == '\n' = T.dropWhileEnd (== ' ') acc <> chunk
      | T.last acc == ' ' && T.head chunk == ' ' = acc <> T.drop 1 chunk
      | otherwise = acc <> chunk
