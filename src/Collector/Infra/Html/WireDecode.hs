module Collector.Infra.Html.WireDecode
  ( stripXssiPrefix
  , prepareWireHtml
  , unescapeJsHtml
  , decodeBase64Lenient
  , extractUrlQueryParam
  , percentDecode
  , cleanGoogleHref
  ) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as BL
import Data.Char (chr, digitToInt, isHexDigit, ord)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB
import Data.Word (Word8)

stripXssiPrefix :: Text -> Text
stripXssiPrefix txt =
  let trimmed = T.stripStart txt
   in case T.stripPrefix ")]}'" trimmed of
        Just rest -> T.dropWhile (\c -> c == '\n' || c == '\r') rest
        Nothing -> txt

-- | Unescape JSON/JS-encoded HTML fragments (\u003c, \x3c, \") only when
-- literal unescaped AI Mode HTML markers are absent and escaped tags are present.
prepareWireHtml :: Text -> Text
prepareWireHtml raw
  | hasLiteralAiHtml raw = raw
  | hasEscapedHtml raw = unescapeJsHtml raw
  | otherwise = raw
  where
    hasLiteralAiHtml t =
      ("<div" `T.isInfixOf` t || "<span" `T.isInfixOf` t)
        && any
          (`T.isInfixOf` t)
          [ "data-scope-id=\"turn\""
          , "data-subtree=\"aimc\""
          , "class=\"Zkbeff\""
          , "Zkbeff"
          , "n6owBd"
          , "T286Pc"
          , "data-container-id=\"main-col\""
          ]

    hasEscapedHtml t =
      ( "\\u003c" `T.isInfixOf` t
          || "\\u003C" `T.isInfixOf` t
          || "\\x3c" `T.isInfixOf` t
          || "\\x3C" `T.isInfixOf` t
      )
        && any (`T.isInfixOf` t) ["aimc", "Zkbeff", "n6owBd", "T286Pc", "turn", "main-col"]

unescapeJsHtml :: Text -> Text
unescapeJsHtml = TL.toStrict . TB.toLazyText . go
  where
    go txt =
      let (prefix, rest) = T.breakOn "\\" txt
       in TB.fromText prefix
            <> case T.uncons rest of
              Nothing -> mempty
              Just (_, afterSlash) -> handleEscape afterSlash

    handleEscape s =
      case T.uncons s of
        Nothing -> TB.singleton '\\'
        Just (c, rest) ->
          case c of
            'n' -> TB.singleton '\n' <> go rest
            'r' -> TB.singleton '\r' <> go rest
            't' -> TB.singleton '\t' <> go rest
            '"' -> TB.singleton '"' <> go rest
            '\'' -> TB.singleton '\'' <> go rest
            '/' -> TB.singleton '/' <> go rest
            '\\' -> TB.singleton '\\' <> go rest
            'x'
              | Just (h2, afterHex) <- takeExactHex 2 rest ->
                  TB.singleton (chr h2) <> go afterHex
            'u'
              | Just (hi, afterHi) <- takeExactHex 4 rest ->
                  if hi >= 0xD800 && hi <= 0xDBFF
                    then case T.stripPrefix "\\u" afterHi of
                      Just afterLowPrefix
                        | Just (lo, afterLo) <- takeExactHex 4 afterLowPrefix
                        , lo >= 0xDC00 && lo <= 0xDFFF ->
                            let cp = 0x10000 + ((hi - 0xD800) `shiftL` 10) + (lo - 0xDC00)
                             in TB.singleton (chr cp) <> go afterLo
                      _ -> TB.singleton '\xFFFD' <> go afterHi
                    else
                      if hi >= 0xDC00 && hi <= 0xDFFF
                        then TB.singleton '\xFFFD' <> go afterHi
                        else TB.singleton (chr hi) <> go afterHi
            _ -> TB.singleton '\\' <> TB.singleton c <> go rest

    takeExactHex n t =
      let h = T.take n t
       in if T.length h == n && T.all isHexDigit h
            then Just (T.foldl' (\acc ch -> acc * 16 + digitToInt ch) 0 h, T.drop n t)
            else Nothing

-- | Pure RFC 4648 Base64 decoder (standard & URL-safe alphabets).
decodeBase64Lenient :: Text -> BS.ByteString
decodeBase64Lenient = BL.toStrict . BSB.toLazyByteString . go [] . T.unpack
  where
    b64Val :: Char -> Maybe Int
    b64Val c
      | c >= 'A' && c <= 'Z' = Just (ord c - ord 'A')
      | c >= 'a' && c <= 'z' = Just (ord c - ord 'a' + 26)
      | c >= '0' && c <= '9' = Just (ord c - ord '0' + 52)
      | c == '+' || c == '-' = Just 62
      | c == '/' || c == '_' = Just 63
      | otherwise = Nothing

    w8 :: Int -> BSB.Builder
    w8 = BSB.word8 . (fromIntegral :: Int -> Word8)

    emitQuad :: Int -> Int -> Int -> Int -> BSB.Builder
    emitQuad a b c d =
      w8 ((a `shiftL` 2) .|. (b `shiftR` 4))
        <> w8 (((b .&. 0x0F) `shiftL` 4) .|. (c `shiftR` 2))
        <> w8 (((c .&. 0x03) `shiftL` 6) .|. d)

    flushRem :: [Int] -> BSB.Builder
    flushRem [c, b, a] =
      w8 ((a `shiftL` 2) .|. (b `shiftR` 4))
        <> w8 (((b .&. 0x0F) `shiftL` 4) .|. (c `shiftR` 2))
    flushRem [b, a] =
      w8 ((a `shiftL` 2) .|. (b `shiftR` 4))
    flushRem _ = mempty

    go :: [Int] -> String -> BSB.Builder
    go buf [] = flushRem buf
    go buf ('=' : _) = flushRem buf
    go buf (ch : rest) =
      case b64Val ch of
        Nothing -> go buf rest
        Just v ->
          case buf of
            [c, b, a] -> emitQuad a b c v <> go [] rest
            _ -> go (v : buf) rest

-- | Extract and percent-decode a query parameter (such as "q" or "mstk") from a URL.
extractUrlQueryParam :: Text -> Text -> Maybe Text
extractUrlQueryParam paramName rawUrl =
  let noFrag = fst (T.breakOn "#" rawUrl)
      (_, afterQ) = T.breakOn "?" noFrag
      queryStr = T.drop 1 afterQ
      pairs = T.splitOn "&" queryStr
      matchPair p =
        let (k, eqVal) = T.breakOn "=" p
         in if k == paramName && not (T.null eqVal)
              then Just (percentDecode (T.drop 1 eqVal))
              else Nothing
   in case mapMaybe matchPair pairs of
        (val : _) | not (T.null (T.strip val)) -> Just (T.strip val)
        _ -> Nothing

percentDecode :: Text -> Text
percentDecode =
  TE.decodeUtf8With TEE.lenientDecode . BL.toStrict . BSB.toLazyByteString . go . T.unpack
  where
    go [] = mempty
    go ('+' : cs) = BSB.word8 32 <> go cs
    go ('%' : h1 : h2 : cs)
      | isHexDigit h1 && isHexDigit h2 =
          let byte = (fromIntegral (digitToInt h1 * 16 + digitToInt h2) :: Word8)
           in BSB.word8 byte <> go cs
    go (c : cs) = BSB.lazyByteString (BL.fromStrict (TE.encodeUtf8 (T.singleton c))) <> go cs

cleanGoogleHref :: Text -> Text
cleanGoogleHref raw =
  let h = T.strip raw
   in if "/url?" `T.isPrefixOf` h
        || "https://www.google.com/url?" `T.isPrefixOf` h
        || "https://google.com/url?" `T.isPrefixOf` h
        then
          fromMaybe h $
            case extractUrlQueryParam "q" h of
              Just v -> Just v
              Nothing -> extractUrlQueryParam "url" h
        else h
