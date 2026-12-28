module Collector.Vendors.Google.AiMode.Decoder
  ( deriveAiModeThreadId
  , decodeNdjsonBytes
  , serializeAiModeFramesNdjson
  , isHealthyFrame
  , isAiModeUrl
  , isIgnoredNoiseUrl
  , hasAiModeHtmlSignature
  , decodeFrameHtml
  , extractCapturedTurns
  , extractTurnRemoteTime
  , extractSidebarSources
  , renderSourcesMarkdown
  , capturedTurnsToMessages
  , decodeFramesToConversation
  , decodeNdjsonToConversations
  ) where

import Collector.Core.Hash (digestHex, encodeCanonicalJson, hashRawBytes)
import Collector.Core.Model
  ( BlockKind (..)
  , CanonicalBlock (..)
  , CanonicalConversation (..)
  , CanonicalMessage (..)
  , MessageRole (..)
  , mkMarkdownBlock
  )
import Collector.Core.Types (VendorId (..))
import Collector.Infra.Html.DomAst
  ( HtmlNode (..)
  , aiModePrunePolicy
  , attrEq
  , buildHtmlTree
  , findAll
  , findFirst
  , findTopMost
  , firstNonEmptyText
  , hasClass
  , pruneNoise
  )
import Collector.Infra.Html.Markdown
  ( isHeadingNode
  , renderInlines
  , renderNodesToMarkdown
  , sanitizeChars
  )
import Collector.Infra.Html.WireDecode
  ( cleanGoogleHref
  , decodeBase64Lenient
  , extractUrlQueryParam
  , prepareWireHtml
  , stripXssiPrefix
  )
import Collector.Vendors.Google.AiMode.Types
  ( AiModeCaptureFrame (..)
  , AiModeCapturedTurn (..)
  , AiModeSourceCard (..)
  )
import Data.Aeson (Result (..), Value (..), eitherDecodeStrict, fromJSON, object, toJSON, (.=))
import Data.Foldable (toList)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.List (find, foldl')
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Text.HTML.TagSoup (parseTags)

-- | Derive a deterministic, stable vendor_thread_id for a Google Search AI Mode
-- thread URL so repeated polls map to the exact same chat.conversation row.
deriveAiModeThreadId :: Text -> Text
deriveAiModeThreadId rawUrl =
  let trimmed = T.strip rawUrl
      keyMaterial =
        fromMaybe trimmed $
          firstNonEmptyText
            [ fmap ("mstk:" <>) (extractUrlQueryParam "mstk" trimmed)
            , fmap ("thread:" <>) (extractUrlQueryParam "thread_id" trimmed)
            , fmap ("q:" <>) (extractUrlQueryParam "q" trimmed)
            ]
      hexPrefix = T.take 16 (digestHex (hashRawBytes (TE.encodeUtf8 keyMaterial)))
   in "aimode-" <> hexPrefix

decodeNdjsonBytes :: BS.ByteString -> [AiModeCaptureFrame]
decodeNdjsonBytes raw =
  let rawLines = filter (not . BS.null) (BS.split 10 raw)
   in mapMaybe (either (const Nothing) Just . eitherDecodeStrict) rawLines

-- | Deterministically serialize AI Mode capture frames to .ndjson while omitting
-- volatile wall-clock capture timestamps so identical captures deduplicate in S3.
serializeAiModeFramesNdjson :: [AiModeCaptureFrame] -> BS.ByteString
serializeAiModeFramesNdjson frames =
  let canonicalLines =
        [ encodeCanonicalJson $
            object
              [ "base64Encoded" .= f.amfBase64Encoded
              , "body" .= f.amfBody
              , "error" .= f.amfError
              , "kind" .= f.amfKind
              , "mimeType" .= f.amfMimeType
              , "sessionId" .= f.amfSessionId
              , "status" .= f.amfStatus
              , "url" .= f.amfUrl
              ]
        | f <- frames
        ]
   in BL.toStrict (BL.intercalate "\n" canonicalLines <> "\n")

isHealthyFrame :: AiModeCaptureFrame -> Bool
isHealthyFrame frame =
  isNothing frame.amfError
    && maybe True (\s -> s >= 200 && s < 300) frame.amfStatus

isAiModeUrl :: Text -> Bool
isAiModeUrl u =
  let low = T.toLower u
   in "/async/folif" `T.isInfixOf` low
        || "/async/folwr" `T.isInfixOf` low
        || "udm=50" `T.isInfixOf` low

isIgnoredNoiseUrl :: Text -> Bool
isIgnoredNoiseUrl u =
  let low = T.toLower u
   in any
        (`T.isInfixOf` low)
        [ "/async/bgasy"
        , "/async/hpba"
        , "/async/ecr"
        , "/async/ud732d"
        , "/gen_204"
        , "/client_204"
        , "/complete/search"
        , "/log?"
        ]

hasAiModeHtmlSignature :: Text -> Bool
hasAiModeHtmlSignature html =
  any
    (`T.isInfixOf` html)
    [ "data-scope-id=\"turn\""
    , "data-scope-id='turn'"
    , "data-subtree=\"aimc\""
    , "data-subtree='aimc'"
    , "data-dvz-sf=\"aim\""
    , "Zkbeff"
    , "data-mstk="
    , "AI Mode reply for "
    ]

decodeFrameHtml :: AiModeCaptureFrame -> Maybe Text
decodeFrameHtml frame = do
  rawBody <- frame.amfBody
  let decodedText =
        if frame.amfBase64Encoded == Just True
          then TE.decodeUtf8With TEE.lenientDecode (decodeBase64Lenient rawBody)
          else rawBody
      xssiStripped = stripXssiPrefix decodedText
      prepared = prepareWireHtml xssiStripped
  if T.null (T.strip prepared)
    then Nothing
    else Just prepared

-- | Reconcile wire frames (/async/folif, /async/folwr, udm=50) and hydrated
-- DOM snapshots into an ordered list of extracted turns.
extractCapturedTurns :: [AiModeCaptureFrame] -> [AiModeCapturedTurn]
extractCapturedTurns frames =
  let wireFrames = [f | f <- frames, f.amfKind == "wire"]
      domFrames = [f | f <- frames, f.amfKind == "dom_snapshot"]
      wireCaptures = extractWireCaptures wireFrames
      domCaptures = map parseSnapshotCapturedTurns domFrames
   in mergeSnapshotTurns (wireCaptures <> domCaptures)

extractWireCaptures :: [AiModeCaptureFrame] -> [[AiModeCapturedTurn]]
extractWireCaptures = reverse . snd . foldl' step (Nothing, [])
  where
    step :: (Maybe Text, [[AiModeCapturedTurn]]) -> AiModeCaptureFrame -> (Maybe Text, [[AiModeCapturedTurn]])
    step (pendingQ, acc) frame
      | not (isHealthyFrame frame) = (pendingQ, acc)
      | isIgnoredNoiseUrl frameUrl = (pendingQ, acc)
      | otherwise =
          let urlQ = frame.amfUrl >>= extractUrlQueryParam "q"
              nextPendingQ =
                if isAiModeUrl frameUrl && isJust urlQ
                  then urlQ
                  else pendingQ
           in case decodeFrameHtml frame of
                Nothing -> (nextPendingQ, acc)
                Just html
                  | not (isAiModeUrl frameUrl || hasAiModeHtmlSignature html) ->
                      (nextPendingQ, acc)
                  | otherwise ->
                      let fallbackQ = firstNonEmptyText [urlQ, nextPendingQ]
                          turns = parseHtmlToCapturedTurns True frame.amfTs fallbackQ html
                       in if null turns
                            then (nextPendingQ, acc)
                            else (Nothing, turns : acc)
      where
        frameUrl = fromMaybe "" frame.amfUrl

parseSnapshotCapturedTurns :: AiModeCaptureFrame -> [AiModeCapturedTurn]
parseSnapshotCapturedTurns frame
  | not (isHealthyFrame frame) = []
  | otherwise =
      case decodeFrameHtml frame of
        Nothing -> []
        Just html
          | not (hasAiModeHtmlSignature html) -> []
          | otherwise ->
              let urlQ = frame.amfUrl >>= extractUrlQueryParam "q"
               in parseHtmlToCapturedTurns False frame.amfTs urlQ html

isTurnNode :: HtmlNode -> Bool
isTurnNode (HtmlElem _ attrs _) = attrEq "data-scope-id" "turn" attrs
isTurnNode _ = False

isAssistantSubtree :: HtmlNode -> Bool
isAssistantSubtree (HtmlElem _ attrs _) =
  hasClass "Zkbeff" attrs
    || case lookup "data-subtree" attrs of
      Just v -> v == "aimc" || ("aim" `T.isPrefixOf` v && v /= "aimfl")
      Nothing -> False
isAssistantSubtree _ = False

parseHtmlToCapturedTurns :: Bool -> Text -> Maybe Text -> Text -> [AiModeCapturedTurn]
parseHtmlToCapturedTurns isWire stamp fallbackPrompt html =
  let roots =
        if isWire
          then [n | n@(HtmlElem _ _ _) <- buildHtmlTree (parseTags html)]
          else buildHtmlTree (parseTags html)
      turnNodes = findTopMost isTurnNode roots
   in case turnNodes of
        (_ : _) ->
          let parsed = mapMaybe (parseTurnNode stamp) turnNodes
           in case parsed of
                [single]
                  | isNothing single.amctAssistantBody ->
                      let nonTurnRoots = filter (not . isTurnNode) roots
                          (streamedAns, streamedSources) = extractStreamedWireContent roots nonTurnRoots
                       in [ single
                              { amctUser = firstNonEmptyText [single.amctUser, extractReplyForPrompt roots, fallbackPrompt]
                              , amctAssistantBody = streamedAns
                              , amctSources = if null single.amctSources then streamedSources else single.amctSources
                              }
                          | isJust single.amctUser || isJust streamedAns
                          ]
                [single]
                  | isNothing single.amctUser ->
                      [single {amctUser = firstNonEmptyText [extractReplyForPrompt roots, fallbackPrompt]}]
                _ -> parsed
        [] ->
          let subtrees = findTopMost isAssistantSubtree roots
           in case subtrees of
                (_ : _) ->
                  let parsedSubs = map parseStandaloneSubtree subtrees
                   in case parsedSubs of
                        [(mId, mTime, mPrompt, Nothing, srcs)] ->
                          let (streamedAns, streamedSources) = extractStreamedWireContent roots roots
                              bestPrompt = firstNonEmptyText [mPrompt, extractReplyForPrompt roots, fallbackPrompt]
                              bestSources = if null srcs then streamedSources else srcs
                              bestTime = firstJust mTime (extractTurnRemoteTime roots)
                           in [ AiModeCapturedTurn mId stamp bestTime bestPrompt streamedAns bestSources
                              | isJust streamedAns || isJust bestPrompt
                              ]
                        [(mId, mTime, mPrompt, Just ans, srcs)] ->
                          let bestTime = firstJust mTime (extractTurnRemoteTime roots)
                           in [AiModeCapturedTurn mId stamp bestTime (firstNonEmptyText [mPrompt, fallbackPrompt]) (Just ans) srcs]
                        many ->
                          [ AiModeCapturedTurn mId stamp mTime mPrompt (Just ans) srcs
                          | (mId, mTime, mPrompt, Just ans, srcs) <- many
                          ]
                []
                  | isWire ->
                      let (mAns, srcs) = extractStreamedWireContent roots roots
                       in case mAns of
                            Just ans ->
                              let prompt = firstNonEmptyText [extractReplyForPrompt roots, fallbackPrompt]
                                  mTime = extractTurnRemoteTime roots
                               in [AiModeCapturedTurn Nothing stamp mTime prompt (Just ans) srcs]
                            Nothing -> []
                  | otherwise -> []

parseTurnNode :: Text -> HtmlNode -> Maybe AiModeCapturedTurn
parseTurnNode stamp turnElem@(HtmlElem _ attrs kids) =
  let turnId = lookup "jsuid" attrs
      nonAssistantKids = filter (not . isAssistantSubtree) kids
      remoteTime =
        firstJust
          (extractTurnRemoteTime nonAssistantKids)
          (extractTurnRemoteTime [turnElem])
      userMd =
        firstNonEmptyText
          [ extractUserPrompt nonAssistantKids
          , extractReplyForPrompt [turnElem]
          ]
      assistantNode = findFirst isAssistantSubtree kids
      (assistantMd, srcs) =
        case assistantNode of
          Nothing -> (Nothing, [])
          Just aNode -> extractAssistantContent aNode
   in if isJust userMd || isJust assistantMd
        then
          Just
            AiModeCapturedTurn
              { amctId = turnId
              , amctTimestamp = stamp
              , amctRemoteTime = remoteTime
              , amctUser = userMd
              , amctAssistantBody = assistantMd
              , amctSources = srcs
              }
        else Nothing
parseTurnNode _ _ = Nothing

parseStandaloneSubtree :: HtmlNode -> (Maybe Text, Maybe UTCTime, Maybe Text, Maybe Text, [AiModeSourceCard])
parseStandaloneSubtree node@(HtmlElem _ attrs _) =
  let (mBody, srcs) = extractAssistantContent node
   in (lookup "jsuid" attrs, extractTurnRemoteTime [node], extractReplyForPrompt [node], mBody, srcs)
parseStandaloneSubtree _ = (Nothing, Nothing, Nothing, Nothing, [])

-- | Extract the original message creation UTCTime from Google Wiz hydration
-- comments embedded in AI Mode turn DOMs, e.g.:
-- @<!--TgQPHd|||kB0Yic|[[&quot;...&quot;,...,1798367067659]]-->@
extractTurnRemoteTime :: [HtmlNode] -> Maybe UTCTime
extractTurnRemoteTime nodes =
  case mapMaybe commentToEpochMs (findAll isCommentNode nodes) of
    (ms : _) -> Just (posixSecondsToUTCTime (fromIntegral ms / 1000))
    [] -> Nothing
  where
    isCommentNode (HtmlElem "!--" _ _) = True
    isCommentNode _ = False

    commentToEpochMs :: HtmlNode -> Maybe Integer
    commentToEpochMs (HtmlElem "!--" attrs _) = do
      rawComment <- lookup "data-comment" attrs
      let c = T.strip rawComment
      if "TgQPHd" `T.isPrefixOf` c && "kB0Yic" `T.isInfixOf` c
        then do
          let (_, afterPipeBracket) = T.breakOn "|[" c
          jsonPart <- T.stripPrefix "|" afterPipeBracket
          let unescaped = decodeBasicHtmlEntities jsonPart
          val <- either (const Nothing) Just (eitherDecodeStrict (TE.encodeUtf8 unescaped) :: Either String Value)
          findEpochMsInValue val
        else Nothing
    commentToEpochMs _ = Nothing

    decodeBasicHtmlEntities :: Text -> Text
    decodeBasicHtmlEntities =
      T.replace "&amp;" "&"
        . T.replace "&lt;" "<"
        . T.replace "&gt;" ">"
        . T.replace "&#39;" "'"
        . T.replace "&apos;" "'"
        . T.replace "&quot;" "\""

    -- Plausible Unix millisecond epoch range: 2020-01-01 to 2100-01-01
    findEpochMsInValue :: Value -> Maybe Integer
    findEpochMsInValue val =
      case val of
        Number _ ->
          case (fromJSON val :: Result Integer) of
            Success n | n >= 1577836800000 && n <= 4102444800000 -> Just n
            _ -> Nothing
        Array arr ->
          case mapMaybe findEpochMsInValue (toList arr) of
            (hit : _) -> Just hit
            [] -> Nothing
        _ -> Nothing

extractUserPrompt :: [HtmlNode] -> Maybe Text
extractUserPrompt nodes =
  firstNonEmptyText
    [ fmap plainTextFromNode (findFirst (isElemWith (\_ a -> attrEq "jsname" "y5v2y" a)) nodes)
    , fmap plainTextFromNode (findFirst (isElemWith (\_ a -> attrEq "jsname" "eFVkfb" a)) nodes)
    , fmap (stripYouSaid . plainTextFromNode) (findFirst (isElemWith (\t a -> t == "h2" && hasClass "iMqumd" a)) nodes)
    , extractFromCopyAria nodes
    ]
  where
    isElemWith f (HtmlElem t a _) = f t a
    isElemWith _ _ = False

    stripYouSaid txt =
      let s = T.strip txt
       in case T.stripPrefix "you said:" (T.toLower s) of
            Just _ -> T.strip (T.drop (T.length ("You said:" :: Text)) s)
            Nothing -> s

    extractFromCopyAria ns =
      case findFirst (isElemWith (\t a -> t == "button" && maybe False ("Copy " `T.isPrefixOf`) (lookup "aria-label" a))) ns of
        Just (HtmlElem _ a _) -> T.strip <$> (lookup "aria-label" a >>= T.stripPrefix "Copy ")
        _ -> Nothing

extractReplyForPrompt :: [HtmlNode] -> Maybe Text
extractReplyForPrompt nodes =
  case findFirst isReplyHeading nodes of
    Just hNode ->
      let raw = T.strip (plainTextFromNode hNode)
          low = T.toLower raw
       in case T.stripPrefix "ai mode reply for " low of
            Just _ ->
              let prompt = T.strip (T.drop (T.length ("AI Mode reply for " :: Text)) raw)
               in if T.null prompt then Nothing else Just prompt
            Nothing -> Nothing
    Nothing -> Nothing
  where
    isReplyHeading (HtmlElem t a _) =
      t `elem` ["h2", "h3"] && hasClass "iMqumd" a
    isReplyHeading _ = False

plainTextFromNode :: HtmlNode -> Text
plainTextFromNode node =
  case pruneNoise (aiModePrunePolicy False) node of
    Nothing -> renderInlines [node]
    Just clean -> renderInlines [clean]

extractAssistantContent :: HtmlNode -> (Maybe Text, [AiModeSourceCard])
extractAssistantContent aimcNode =
  let mainCols =
        findTopMost
          (\n -> isElemAttr "data-container-id" "main-col" n || isElemAttr "jsname" "KFl8ub" n)
          [aimcNode]
      targetNodes = if null mainCols then [aimcNode] else mainCols
      prunedTargets = mapMaybe (pruneNoise (aiModePrunePolicy True)) targetNodes
      bodyMd = renderNodesToMarkdown prunedTargets
      sources = extractSidebarSources [aimcNode]
   in if T.null bodyMd then (Nothing, []) else (Just bodyMd, sources)
  where
    isElemAttr k v (HtmlElem _ a _) = attrEq k v a
    isElemAttr _ _ _ = False

extractStreamedWireContent :: [HtmlNode] -> [HtmlNode] -> (Maybe Text, [AiModeSourceCard])
extractStreamedWireContent allRoots candidateRoots =
  let prunedRoots = mapMaybe (pruneNoise (aiModePrunePolicy True)) candidateRoots
      semanticBlocks = findTopMost isAiContentBlock prunedRoots
      bodyMd = renderNodesToMarkdown semanticBlocks
      sources = extractSidebarSources allRoots
   in if T.null bodyMd then (Nothing, []) else (Just bodyMd, sources)
  where
    isAiContentBlock node@(HtmlElem tag attrs _) =
      attrEq "data-container-id" "main-col" attrs
        || attrEq "jsname" "KFl8ub" attrs
        || hasClass "n6owBd" attrs
        || hasClass "T286Pc" attrs
        || hasClass "otQkpb" attrs
        || isHeadingNode node
        || tag `elem` ["p", "ul", "ol", "pre", "table", "blockquote"]
    isAiContentBlock _ = False

extractSidebarSources :: [HtmlNode] -> [AiModeSourceCard]
extractSidebarSources searchRoots =
  let cards = findAll isSourceCard searchRoots
   in dedupByUrl (mapMaybe parseCard cards)
  where
    isSourceCard (HtmlElem _ a _) = attrEq "data-crb-el" "kXllB" a
    isSourceCard _ = False

    parseCard card =
      case findFirst isHttpLink [card] of
        Just (HtmlElem _ aAttrs _) -> do
          rawHref <- lookup "href" aAttrs
          let href = cleanGoogleHref rawHref
              ariaTitle = T.strip <$> lookup "aria-label" aAttrs
              domTitle = (\n -> renderInlines [n]) <$> findFirst isTitleDiv [card]
              title =
                case filter (not . T.null) (map (fromMaybe "") [ariaTitle, domTitle]) of
                  (t : _) -> sanitizeChars t
                  [] -> href
          pure AiModeSourceCard {amscTitle = title, amscUrl = href}
        _ -> Nothing

    isHttpLink (HtmlElem "a" a _) =
      case cleanGoogleHref <$> lookup "href" a of
        Just h -> "http://" `T.isPrefixOf` h || "https://" `T.isPrefixOf` h
        Nothing -> False
    isHttpLink _ = False

    isTitleDiv (HtmlElem _ a _) = hasClass "gpZmoc" a
    isTitleDiv _ = False

    dedupByUrl =
      reverse
        . foldl' (\acc item -> if any (\x -> x.amscUrl == item.amscUrl) acc then acc else item : acc) []

renderSourcesMarkdown :: [AiModeSourceCard] -> Text
renderSourcesMarkdown [] = ""
renderSourcesMarkdown items =
  T.intercalate "\n" $
    ["- [" <> escapeMdLinkLabel c.amscTitle <> "](" <> c.amscUrl <> ")" | c <- items]
  where
    escapeMdLinkLabel = T.replace "]" "\\]" . T.replace "[" "\\["

-- | Reconcile turns across incremental wire frames and hydrated DOM snapshots,
-- upgrading partial/streaming replies in-place while preserving repeated prompts
-- with genuinely different replies as distinct turns.
mergeSnapshotTurns :: [[AiModeCapturedTurn]] -> [AiModeCapturedTurn]
mergeSnapshotTurns = foldl' mergeOneFrame []
  where
    mergeOneFrame :: [AiModeCapturedTurn] -> [AiModeCapturedTurn] -> [AiModeCapturedTurn]
    mergeOneFrame existing snap = fst (foldl' step (existing, []) snap)

    step :: ([AiModeCapturedTurn], [Int]) -> AiModeCapturedTurn -> ([AiModeCapturedTurn], [Int])
    step (acc, matchedIdxs) cand =
      case findMatchIndex acc matchedIdxs cand of
        Nothing -> (acc <> [cand], matchedIdxs <> [length acc])
        Just idx ->
          let updated =
                zipWith
                  (\i old -> if i == idx then mergeTurnPair old cand else old)
                  [0 ..]
                  acc
           in (updated, matchedIdxs <> [idx])

    findMatchIndex :: [AiModeCapturedTurn] -> [Int] -> AiModeCapturedTurn -> Maybe Int
    findMatchIndex acc matchedIdxs cand =
      let unmatched = filter (\(i, _) -> i `notElem` matchedIdxs) (zip [0 ..] acc)
          byId =
            case cand.amctId of
              Just cid | isResponseScopedId cid ->
                fst <$> find (\(_, t) -> t.amctId == Just cid) unmatched
              _ -> Nothing
          byPromptAndCompatReply =
            case cand.amctUser of
              Just u | not (T.null (normalizeCompare u)) ->
                fst
                  <$> find
                    (\(_, t) -> sameNormalizedPrompt (Just u) t.amctUser && compatibleReplies t.amctAssistantBody cand.amctAssistantBody)
                    unmatched
              _ -> Nothing
          byReplyOverlap =
            case cand.amctAssistantBody of
              Just a | not (T.null (normalizeCompare a)) ->
                fst
                  <$> find
                    (\(_, t) -> (isNothing cand.amctUser || isNothing t.amctUser) && sameReplyContent t.amctAssistantBody (Just a))
                    unmatched
              _ -> Nothing
       in byId `firstJust` byPromptAndCompatReply `firstJust` byReplyOverlap

    isResponseScopedId cid = "_" `T.isInfixOf` cid && T.length cid >= 5

    normalizeCompare = T.toLower . T.unwords . T.words . sanitizeChars

    sameNormalizedPrompt (Just a) (Just b) = normalizeCompare a == normalizeCompare b
    sameNormalizedPrompt _ _ = False

    compatibleReplies Nothing _ = True
    compatibleReplies _ Nothing = True
    compatibleReplies ma mb = sameReplyContent ma mb

    sameReplyContent (Just a) (Just b) =
      let na = normalizeCompare a
          nb = normalizeCompare b
          prefixLen = min 80 (min (T.length na) (T.length nb))
       in not (T.null na)
            && not (T.null nb)
            && ( na == nb
                   || na `T.isPrefixOf` nb
                   || nb `T.isPrefixOf` na
                   || (prefixLen >= 30 && T.take prefixLen na == T.take prefixLen nb)
               )
    sameReplyContent _ _ = False



mergeTurnPair :: AiModeCapturedTurn -> AiModeCapturedTurn -> AiModeCapturedTurn
mergeTurnPair old new =
  let pickLonger (Just a) (Just b) = if T.length b >= T.length a then Just b else Just a
      pickLonger (Just a) Nothing = Just a
      pickLonger Nothing (Just b) = Just b
      pickLonger Nothing Nothing = Nothing
      bestAssistant = pickLonger old.amctAssistantBody new.amctAssistantBody
      bestSources =
        if length new.amctSources >= length old.amctSources
          then new.amctSources
          else old.amctSources
      stamp =
        if bestAssistant /= old.amctAssistantBody
          then new.amctTimestamp
          else old.amctTimestamp
   in AiModeCapturedTurn
        { amctId = if isJust new.amctId then new.amctId else old.amctId
        , amctTimestamp = stamp
        , amctRemoteTime = firstJust old.amctRemoteTime new.amctRemoteTime
        , amctUser = pickLonger old.amctUser new.amctUser
        , amctAssistantBody = bestAssistant
        , amctSources = bestSources
        }

firstJust :: Maybe a -> Maybe a -> Maybe a
firstJust (Just x) _ = Just x
firstJust Nothing y = y

-- | Project extracted AI Mode turns into Collector's unified non-alternating
-- ordered message sequence. Preserves trailing unanswered user prompts as well
-- as assistant turns with structured 'BlockSources' blocks.
capturedTurnsToMessages :: [AiModeCapturedTurn] -> [CanonicalMessage]
capturedTurnsToMessages turns =
  concat (zipWith projectTurn [0 :: Int ..] turns)
  where
    projectTurn :: Int -> AiModeCapturedTurn -> [CanonicalMessage]
    projectTurn turnIdx ct =
      let mbTs = ct.amctRemoteTime
          -- Google Wiz jsuid values are ephemeral per-render tokens; use deterministic turn index for stable cross-poll IDs.
          baseId = "turn-" <> T.pack (show turnIdx)
          userMsg =
            case ct.amctUser of
              Just u | not (T.null (T.strip u)) ->
                [ CanonicalMessage
                    { cmVendorMsgId = Just (baseId <> ":user")
                    , cmVendorParentId = Nothing
                    , cmRole = RoleUser
                    , cmAuthorName = Nothing
                    , cmRemoteCreatedAt = mbTs
                    , cmRemoteUpdatedAt = mbTs
                    , cmIsComplete = True
                    , cmBlocks = [mkMarkdownBlock (T.strip u)]
                    , cmVendorMeta = object ["turn_index" .= turnIdx]
                    }
                ]
              _ -> []
          assistantMsg =
            case ct.amctAssistantBody of
              Just a | not (T.null (T.strip a)) ->
                let mdBlock = mkMarkdownBlock (T.strip a)
                    srcBlocks =
                      if null ct.amctSources
                        then []
                        else
                          [ CanonicalBlock
                              { cbKind = BlockSources
                              , cbLanguage = Nothing
                              , cbTitle = Just "Sources"
                              , cbBodyText = renderSourcesMarkdown ct.amctSources
                              , cbStructuredPayload = toJSON ct.amctSources
                              }
                          ]
                 in [ CanonicalMessage
                        { cmVendorMsgId = Just (baseId <> ":assistant")
                        , cmVendorParentId =
                            case ct.amctUser of
                              Just u | not (T.null (T.strip u)) -> Just (baseId <> ":user")
                              _ -> Nothing
                        , cmRole = RoleAssistant
                        , cmAuthorName = Just "google-aimode"
                        , cmRemoteCreatedAt = mbTs
                        , cmRemoteUpdatedAt = mbTs
                        , cmIsComplete = True
                        , cmBlocks = mdBlock : srcBlocks
                        , cmVendorMeta =
                            object
                              [ "turn_index" .= turnIdx
                              , "source_count" .= length ct.amctSources
                              ]
                        }
                    ]
              _ -> []
       in userMsg <> assistantMsg

-- | Decode a single thread's AI Mode frames into a 'CanonicalConversation'.
decodeFramesToConversation ::
  Text -> -- vendor_thread_id
  Text -> -- source_url
  Text -> -- fallback title
  [AiModeCaptureFrame] ->
  Maybe CanonicalConversation
decodeFramesToConversation threadId sourceUrl fallbackTitle frames =
  let turns = extractCapturedTurns frames
      msgs = capturedTurnsToMessages turns
   in if null msgs
        then Nothing
        else
          let derivedTitle =
                fromMaybe
                  (if T.null (T.strip fallbackTitle) then threadId else T.strip fallbackTitle)
                  ( firstNonEmptyText
                      ( [Just (T.strip fallbackTitle) | not (T.null (T.strip fallbackTitle))]
                          <> [fmap (T.take 120 . T.strip) (amctUser t) | t <- turns]
                      )
                  )
              turnTimes = mapMaybe (.amctRemoteTime) turns
              mbFirstTs =
                case turnTimes of
                  [] -> Nothing
                  ts -> Just (minimum ts)
              mbLastTs =
                case turnTimes of
                  [] -> Nothing
                  ts -> Just (maximum ts)
              mbLeafId =
                case reverse msgs of
                  (m : _) -> m.cmVendorMsgId
                  [] -> Nothing
           in Just
                CanonicalConversation
                  { ccVendor = GoogleAiMode
                  , ccVendorThreadId = threadId
                  , ccSourceUrl = sourceUrl
                  , ccTitle = derivedTitle
                  , ccRemoteCreatedAt = mbFirstTs
                  , ccRemoteUpdatedAt = mbLastTs
                  , ccActiveLeafVendorId = mbLeafId
                  , ccMessages = msgs
                  , ccConversationMeta =
                      object
                        [ "frame_count" .= length frames
                        , "turn_count" .= length turns
                        ]
                  }

-- | Group a multi-session .ndjson file (such as an export from the Chrome
-- extension / single tool) by sessionId and decode each valid AI Mode session
-- into a 'CanonicalConversation'.
decodeNdjsonToConversations :: BS.ByteString -> [CanonicalConversation]
decodeNdjsonToConversations rawBytes =
  let frames = decodeNdjsonBytes rawBytes
      order =
        reverse
          ( foldl'
              (\seen f -> if f.amfSessionId `elem` seen then seen else f.amfSessionId : seen)
              []
              frames
          )
      grouped = [(sid, [f | f <- frames, f.amfSessionId == sid]) | sid <- order]
   in mapMaybe
        ( \(sid, sFrames) ->
            let srcUrl =
                  fromMaybe
                    "https://www.google.com/ai"
                    (firstNonEmptyText (map (.amfUrl) sFrames))
                tid =
                  if sid == "unassigned-session"
                    then deriveAiModeThreadId srcUrl
                    else sid
             in decodeFramesToConversation tid srcUrl "" sFrames
        )
        grouped
