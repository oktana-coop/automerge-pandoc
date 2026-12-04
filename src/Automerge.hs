{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE OverloadedStrings #-}

module Automerge (parseAutomergeSpans, parseAutomergeSpansText, Span (..), BlockMarker (..), CodeBlock (..), CodeBlockLanguage (..), RawBlockFormat (..), Heading (..), HeadingLevel (..), Image (..), NoteId (..), BlockSpan (..), BlockType (..), TextSpan (..), Mark (..), Link (..), PandocAttributes (..), emptyPandocAttributes, toJSONText, takeUntilNonEmbedBlockSpan, takeUntilNextSameBlockTypeSibling, isTopLevelBlock, isParent, isSiblingListItem) where

import Data.Aeson (FromJSON (parseJSON), Object, ToJSON (toJSON), Value (Bool, Null, String), eitherDecode, eitherDecodeStrictText, encode, object, withObject, withScientific, withText, (.!=), (.:), (.:?), (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Pair, Parser)
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BSL8
import Data.List (unsnoc)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8)
import Utils.JSON (parseNonEmpty, parseStringifiedObject, stringifyObject)

data PandocAttributes = PandocAttributes {identifier :: T.Text, classes :: [T.Text], keyValues :: [(T.Text, T.Text)]} deriving (Show, Eq)

emptyPandocAttributes :: PandocAttributes
emptyPandocAttributes = PandocAttributes T.empty [] []

-- An empty field is left out.
pandocAttributesPairs :: PandocAttributes -> [Pair]
pandocAttributesPairs pandocAttributes =
  ["id" .= identifier pandocAttributes | not (T.null (identifier pandocAttributes))]
    <> ["classes" .= classes pandocAttributes | not (null (classes pandocAttributes))]
    <> ["attributes" .= keyValues pandocAttributes | not (null (keyValues pandocAttributes))]

parsePandocAttributes :: Object -> Parser PandocAttributes
parsePandocAttributes v =
  PandocAttributes
    <$> v .:? "id" .!= T.empty
    <*> v .:? "classes" .!= []
    <*> v .:? "attributes" .!= []

instance FromJSON PandocAttributes where
  parseJSON = withObject "PandocAttributes" parsePandocAttributes

instance ToJSON PandocAttributes where
  toJSON = object . pandocAttributesPairs

-- TODO: Make title optional
data Link = Link {url :: T.Text, linkTitle :: T.Text, linkPandocAttributes :: PandocAttributes} deriving (Show, Eq)

instance FromJSON Link where
  parseJSON = withObject "Link" $ \v -> do
    linkUrl <- v .: "href" >>= parseNonEmpty "href"
    title <- v .: "title"
    pandocAttributes <- parsePandocAttributes v
    pure Link {url = linkUrl, linkTitle = title, linkPandocAttributes = pandocAttributes}

instance ToJSON Link where
  toJSON link = object (["href" .= url link, "title" .= linkTitle link] <> pandocAttributesPairs (linkPandocAttributes link))

data Mark
  = Strong
  | Emphasis
  | LinkMark Link
  | Code PandocAttributes
  deriving (Show, Eq)

newtype HeadingLevel = HeadingLevel Int deriving (Show, Eq)

instance FromJSON HeadingLevel where
  parseJSON = withScientific "HeadingLevel" $ \n -> do
    let level = floor n
    if level >= 1 && level <= 6
      then pure $ HeadingLevel level
      else fail "Invalid heading level"

data Heading = Heading HeadingLevel PandocAttributes deriving (Show, Eq)

newtype CodeBlockLanguage = CodeBlockLanguage T.Text deriving (Show, Eq)

instance FromJSON CodeBlockLanguage where
  parseJSON = withText "CodeBlockLanguage" $ \language -> pure $ CodeBlockLanguage language

-- The language is Pandoc's first class, so the Pandoc attributes hold the classes after it.
data CodeBlock = CodeBlock (Maybe CodeBlockLanguage) PandocAttributes deriving (Show, Eq)

newtype RawBlockFormat = RawBlockFormat T.Text deriving (Show, Eq)

instance FromJSON RawBlockFormat where
  parseJSON = withText "RawBlockFormat" $ \format -> RawBlockFormat <$> parseNonEmpty "format" format

data Image = Image { src :: T.Text, imageTitle :: Maybe T.Text, alt :: Maybe T.Text, imagePandocAttributes :: PandocAttributes } deriving (Show, Eq)

instance ToJSON Image where
  toJSON image = object (["src" .= src image, "title" .= imageTitle image, "alt" .= alt image] <> pandocAttributesPairs (imagePandocAttributes image))

instance FromJSON Image where
  parseJSON = withObject "Image" $ \v -> do
    imageSrc <- v .: "src" >>= parseNonEmpty "src"
    title <- v .:? "title"
    imageAlt <- v .:? "alt"
    pandocAttributes <- parsePandocAttributes v
    pure Image { src = imageSrc, imageTitle = title, alt = imageAlt, imagePandocAttributes = pandocAttributes }

newtype NoteId = NoteId T.Text deriving (Show, Eq)

instance FromJSON NoteId where
  parseJSON = withText "NoteId" $ \t -> do
    noteId <- parseNonEmpty "id" t
    pure $ NoteId noteId

data BlockType
  = ParagraphType
  | HeadingType
  | CodeBlockType
  | RawBlockType
  | BlockQuoteType
  | OrderedListItemType
  | UnorderedListItemType
  | ImageType
  | FigureType
  | CaptionType
  | ShortCaptionType
  | HorizontalRuleType
  | NoteRefType
  | NoteContentType
  | MetaType
  deriving (Show, Eq)

instance FromJSON BlockType where
  parseJSON :: Value -> Parser BlockType
  parseJSON = withText "BlockType" $ \t -> case t of
    "paragraph" -> pure ParagraphType
    "heading" -> pure HeadingType
    "code-block" -> pure CodeBlockType
    "__ext__raw_block" -> pure RawBlockType
    "blockquote" -> pure BlockQuoteType
    "ordered-list-item" -> pure OrderedListItemType
    "unordered-list-item" -> pure UnorderedListItemType
    "image" -> pure ImageType
    "__ext__figure" -> pure FigureType
    "__ext__caption" -> pure CaptionType
    "__ext__short_caption" -> pure ShortCaptionType
    "horizontal-rule" -> pure HorizontalRuleType
    "__ext__note_ref" -> pure NoteRefType
    "__ext__note_content" -> pure NoteContentType
    "__ext__meta" -> pure MetaType
    _ -> fail "Invalid block type"

instance ToJSON BlockType where
  toJSON :: BlockType -> Value
  toJSON bt = case bt of
    ParagraphType -> String "paragraph"
    HeadingType -> String "heading"
    CodeBlockType -> String "code-block"
    RawBlockType -> String "__ext__raw_block"
    BlockQuoteType -> String "blockquote"
    OrderedListItemType -> String "ordered-list-item"
    UnorderedListItemType -> String "unordered-list-item"
    ImageType -> String "image"
    FigureType -> String "__ext__figure"
    CaptionType -> String "__ext__caption"
    ShortCaptionType -> String "__ext__short_caption"
    HorizontalRuleType -> String "horizontal-rule"
    NoteRefType -> String "__ext__note_ref"
    NoteContentType -> String "__ext__note_content"
    MetaType -> String "__ext__meta"

data BlockMarker
  = ParagraphMarker
  | HeadingMarker Heading
  | CodeBlockMarker CodeBlock
  | RawBlockMarker RawBlockFormat
  | BlockQuoteMarker
  | OrderedListItemMarker
  | UnorderedListItemMarker
  | ImageMarker Image
  | FigureMarker PandocAttributes
  | CaptionMarker
  | ShortCaptionMarker
  | HorizontalRuleMarker
  | NoteRefMarker NoteId
  | NoteContentMarker NoteId
  | -- The document's metadata, as JSON.
    MetaMarker T.Text
  deriving (Show, Eq)

data TextSpan = AutomergeText {value :: T.Text, marks :: [Mark]} deriving (Show, Eq)

data BlockSpan = AutomergeBlock {blockMarker :: BlockMarker, parentTypes :: [BlockType], isEmbed :: Bool} deriving (Show, Eq)

blockType :: BlockSpan -> BlockType
blockType (AutomergeBlock (ParagraphMarker) _ _) = ParagraphType
blockType (AutomergeBlock (HeadingMarker _) _ _) = HeadingType
blockType (AutomergeBlock (CodeBlockMarker _) _ _) = CodeBlockType
blockType (AutomergeBlock (RawBlockMarker _) _ _) = RawBlockType
blockType (AutomergeBlock (BlockQuoteMarker) _ _) = BlockQuoteType
blockType (AutomergeBlock (OrderedListItemMarker) _ _) = OrderedListItemType
blockType (AutomergeBlock (UnorderedListItemMarker) _ _) = UnorderedListItemType
blockType (AutomergeBlock (ImageMarker _) _ _) = ImageType
blockType (AutomergeBlock (FigureMarker _) _ _) = FigureType
blockType (AutomergeBlock (CaptionMarker) _ _) = CaptionType
blockType (AutomergeBlock (ShortCaptionMarker) _ _) = ShortCaptionType
blockType (AutomergeBlock (HorizontalRuleMarker) _ _) = HorizontalRuleType
blockType (AutomergeBlock (NoteRefMarker _) _ _) = NoteRefType
blockType (AutomergeBlock (NoteContentMarker _) _ _) = NoteContentType
blockType (AutomergeBlock (MetaMarker _) _ _) = MetaType

data Span
  = BlockSpan BlockSpan
  | TextSpan TextSpan
  deriving (Show, Eq)

instance FromJSON Span where
  parseJSON = withObject "AutomergeSpan" $ \v -> do
    elementType <- (v .: "type" :: Parser String)
    case elementType of
      "block" -> parseBlock v
      "text" -> parseInline v
      _ -> fail "Unknown span type"

parseBlock :: Object -> Parser Span
parseBlock v = do
  blockData <- v .: "value"
  bt <- (blockData .: "type" :: Parser BlockType)
  parents <- (blockData .: "parents" :: Parser [BlockType])
  embed <- (blockData .: "isEmbed" :: Parser Bool)
  case bt of
    ParagraphType -> pure $ BlockSpan $ AutomergeBlock ParagraphMarker parents embed
    HeadingType -> do
      attrs <- blockData .: "attrs"
      level <- attrs .: "level"
      pandocAttributes <- parsePandocAttributes attrs
      pure $ BlockSpan $ AutomergeBlock (HeadingMarker $ Heading (HeadingLevel level) pandocAttributes) parents embed
    CodeBlockType -> do
      attrs <- blockData .: "attrs"
      maybeLanguage <- attrs .:? "language"
      pandocAttributes <- parsePandocAttributes attrs
      pure $ BlockSpan $ AutomergeBlock (CodeBlockMarker $ CodeBlock maybeLanguage pandocAttributes) parents embed
    RawBlockType -> do
      attrs <- blockData .: "attrs"
      format <- attrs .: "format"
      pure $ BlockSpan $ AutomergeBlock (RawBlockMarker format) parents embed
    BlockQuoteType -> pure $ BlockSpan $ AutomergeBlock BlockQuoteMarker parents embed
    OrderedListItemType -> pure $ BlockSpan $ AutomergeBlock OrderedListItemMarker parents embed
    UnorderedListItemType -> pure $ BlockSpan $ AutomergeBlock UnorderedListItemMarker parents embed
    ImageType -> do
      img <- blockData .: "attrs"
      pure $ BlockSpan $ AutomergeBlock (ImageMarker img) parents embed
    FigureType -> do
      attrs <- blockData .: "attrs"
      pandocAttributes <- parsePandocAttributes attrs
      pure $ BlockSpan $ AutomergeBlock (FigureMarker pandocAttributes) parents embed
    CaptionType -> pure $ BlockSpan $ AutomergeBlock CaptionMarker parents embed
    ShortCaptionType -> pure $ BlockSpan $ AutomergeBlock ShortCaptionMarker parents embed
    HorizontalRuleType -> pure $ BlockSpan $ AutomergeBlock HorizontalRuleMarker parents embed
    NoteRefType -> do
      attrs <- blockData .: "attrs"
      noteId <- attrs .: "id"
      pure $ BlockSpan $ AutomergeBlock (NoteRefMarker noteId) parents embed
    NoteContentType -> do
      attrs <- blockData .: "attrs"
      noteId <- attrs .: "id"
      pure $ BlockSpan $ AutomergeBlock (NoteContentMarker noteId) parents embed
    MetaType -> do
      attrs <- blockData .: "attrs"
      meta <- attrs .: "meta"
      pure $ BlockSpan $ AutomergeBlock (MetaMarker meta) parents embed

parseInline :: Object -> Parser Span
parseInline v = do
  parsedValue <- v .: "value"
  marksKeyMap <- v .:? "marks" .!= KM.empty
  parsedMarks <- parseMarks marksKeyMap
  pure $ TextSpan $ AutomergeText parsedValue parsedMarks

parseMarks :: KM.KeyMap Value -> Parser [Mark]
parseMarks = mapM parseMark . filterNonNull . KM.toList
  where
    filterNonNull = filter (\(_, v) -> v /= Null)

parseMark :: (K.Key, Value) -> Parser Mark
parseMark (k, String txt)
  | K.toText k == "link" = LinkMark <$> parseStringifiedObject txt
  | K.toText k == "code" = Code <$> parseStringifiedObject txt
parseMark (k, Bool True) = case K.toText k of
  "strong" -> pure Strong
  "em" -> pure Emphasis
  "code" -> pure $ Code emptyPandocAttributes
  _ -> fail $ "Unexpected mark with boolean value: " ++ T.unpack (K.toText k)
parseMark _ = fail "Invalid format in marks"

parseAutomergeSpans :: BL.ByteString -> Either String [Span]
parseAutomergeSpans = eitherDecode

parseAutomergeSpansText :: T.Text -> Either String [Span]
parseAutomergeSpansText = eitherDecodeStrictText

instance ToJSON Span where
  toJSON (BlockSpan (AutomergeBlock marker parents embed)) = case marker of
    ParagraphMarker ->
      object
        [ "type" .= T.pack "block",
          "value"
            .= object
              [ "isEmbed" .= embed,
                "parents" .= parents,
                "type" .= T.pack "paragraph",
                "attrs" .= toJSON (KM.empty :: KM.KeyMap T.Text)
              ]
        ]
    HeadingMarker (Heading (HeadingLevel level) pandocAttributes) ->
      object
        [ "type" .= T.pack "block",
          "value"
            .= object
              [ "isEmbed" .= embed,
                "parents" .= parents,
                "type" .= T.pack "heading",
                "attrs" .= object (["level" .= level] <> pandocAttributesPairs pandocAttributes)
              ]
        ]
    CodeBlockMarker (CodeBlock maybeCodeBlockLanguage pandocAttributes) ->
      object
        [ "type" .= T.pack "block",
          "value"
            .= object
              [ "isEmbed" .= embed,
                "parents" .= parents,
                "type" .= T.pack "code-block",
                "attrs" .= object (["language" .= language | Just (CodeBlockLanguage language) <- [maybeCodeBlockLanguage]] <> pandocAttributesPairs pandocAttributes)
              ]
        ]
    RawBlockMarker (RawBlockFormat format) ->
      object
        [ "type" .= T.pack "block",
          "value"
            .= object
              [ "isEmbed" .= embed,
                "parents" .= parents,
                "type" .= T.pack "__ext__raw_block",
                "attrs" .= object ["format" .= format]
              ]
        ]
    BlockQuoteMarker ->
      object
        [ "type" .= T.pack "block",
          "value"
            .= object
              [ "isEmbed" .= embed,
                "parents" .= parents,
                "type" .= T.pack "blockquote",
                "attrs" .= toJSON (KM.empty :: KM.KeyMap T.Text)
              ]
        ]
    OrderedListItemMarker ->
      object
        [ "type" .= T.pack "block",
          "value"
            .= object
              [ "isEmbed" .= embed,
                "parents" .= parents,
                "type" .= T.pack "ordered-list-item",
                "attrs" .= toJSON (KM.empty :: KM.KeyMap T.Text)
              ]
        ]
    UnorderedListItemMarker ->
      object
        [ "type" .= T.pack "block",
          "value"
            .= object
              [ "isEmbed" .= embed,
                "parents" .= parents,
                "type" .= T.pack "unordered-list-item",
                "attrs" .= toJSON (KM.empty :: KM.KeyMap T.Text)
              ]
        ]
    ImageMarker image ->
      object
        [ "type" .= T.pack "block",
          "value"
            .= object
              [ "isEmbed" .= embed,
                "parents" .= parents,
                "type" .= T.pack "image",
                "attrs" .= toJSON image
              ]
        ]
    FigureMarker pandocAttributes ->
      object
        [ "type" .= T.pack "block",
          "value"
            .= object
              [ "isEmbed" .= embed,
                "parents" .= parents,
                "type" .= T.pack "__ext__figure",
                "attrs" .= object (pandocAttributesPairs pandocAttributes)
              ]
        ]
    CaptionMarker ->
      object
        [ "type" .= T.pack "block",
          "value"
            .= object
              [ "isEmbed" .= embed,
                "parents" .= parents,
                "type" .= T.pack "__ext__caption",
                "attrs" .= (KM.empty :: KM.KeyMap T.Text)
              ]
        ]
    ShortCaptionMarker ->
      object
        [ "type" .= T.pack "block",
          "value"
            .= object
              [ "isEmbed" .= embed,
                "parents" .= parents,
                "type" .= T.pack "__ext__short_caption",
                "attrs" .= (KM.empty :: KM.KeyMap T.Text)
              ]
        ]
    HorizontalRuleMarker ->
      object
        [ "type" .= T.pack "block",
          "value"
            .= object
              [ "isEmbed" .= embed,
                "parents" .= parents,
                "type" .= T.pack "horizontal-rule",
                "attrs" .= toJSON (KM.empty :: KM.KeyMap T.Text)
              ]
        ]
    NoteRefMarker (NoteId noteId) ->
      object
        [ "type" .= T.pack "block",
          "value"
            .= object
              [ "isEmbed" .= embed,
                "parents" .= parents,
                "type" .= T.pack "__ext__note_ref",
                "attrs" .= object ["id" .= noteId]
              ]
        ]
    NoteContentMarker (NoteId noteId) ->
      object
        [ "type" .= T.pack "block",
          "value"
            .= object
              [ "isEmbed" .= embed,
                "parents" .= parents,
                "type" .= T.pack "__ext__note_content",
                "attrs" .= object ["id" .= noteId]
              ]
        ]
    MetaMarker meta ->
      object
        [ "type" .= T.pack "block",
          "value"
            .= object
              [ "isEmbed" .= embed,
                "parents" .= parents,
                "type" .= T.pack "__ext__meta",
                "attrs" .= object ["meta" .= meta]
              ]
        ]
  toJSON (TextSpan (AutomergeText val extractedMarks)) =
    object $
      [ "type" .= T.pack "text",
        "value" .= val
      ]
        <> ["marks" .= KM.fromList (map markToKeyVal extractedMarks) | not (null extractedMarks)]
    where
      markToKeyVal mark = case mark of
        Strong -> (K.fromText "strong", Bool True)
        Emphasis -> (K.fromText "em", Bool True)
        LinkMark link -> (K.fromText "link", String $ stringifyObject link)
        Code pandocAttributes
          | pandocAttributes == emptyPandocAttributes -> (K.fromText "code", Bool True)
          | otherwise -> (K.fromText "code", String $ stringifyObject pandocAttributes)

toJSONText :: [Span] -> T.Text
toJSONText = decodeUtf8 . BSL8.toStrict . encode

takeUntilNonEmbedBlockSpan :: [Span] -> [Span]
takeUntilNonEmbedBlockSpan [] = []
takeUntilNonEmbedBlockSpan (x : xs) = case x of
  BlockSpan (AutomergeBlock _ _ False) -> []
  _ -> x : takeUntilNonEmbedBlockSpan xs

takeUntilNextSameBlockTypeSibling :: BlockSpan -> [Span] -> [Span]
takeUntilNextSameBlockTypeSibling _ [] = []
takeUntilNextSameBlockTypeSibling bl (x : xs) = case x of
  BlockSpan blockSpan | (isSibling blockSpan bl && blockType blockSpan == blockType bl) -> []
  _ -> x : takeUntilNextSameBlockTypeSibling bl xs

isTopLevelBlock :: BlockSpan -> Bool
isTopLevelBlock (AutomergeBlock _ parents _) = null parents

isParent :: Maybe BlockSpan -> BlockSpan -> Bool
isParent (Just parentBlock) potentialChildBlock = lastParentMatches parentBlockType potentialChildParents && isProperPrefix parentParents potentialChildParents
  where
    parentBlockType = blockType parentBlock
    parentParents = parentTypes parentBlock
    potentialChildParents = parentTypes potentialChildBlock
isParent Nothing blockSpan = isTopLevelBlock blockSpan

isSibling :: BlockSpan -> BlockSpan -> Bool
isSibling (AutomergeBlock _ block1Parents _) (AutomergeBlock _ block2Parents _) = block1Parents == block2Parents

lastParentMatches :: BlockType -> [BlockType] -> Bool
lastParentMatches parentBlockType potentialChildParents = case unsnoc potentialChildParents of
  Nothing -> False
  Just (_, lastParentOfCandidate) -> parentBlockType == lastParentOfCandidate

isSiblingListItem :: BlockSpan -> BlockSpan -> Bool
isSiblingListItem (AutomergeBlock UnorderedListItemMarker listItem1Parents _) (AutomergeBlock UnorderedListItemMarker listItem2Parents _) = listItem1Parents == listItem2Parents
isSiblingListItem (AutomergeBlock OrderedListItemMarker listItem1Parents _) (AutomergeBlock OrderedListItemMarker listItem2Parents _) = listItem1Parents == listItem2Parents
isSiblingListItem (AutomergeBlock _ _ _) (AutomergeBlock _ _ _) = False

isProperPrefix :: [BlockType] -> [BlockType] -> Bool
isProperPrefix _ [] = False
isProperPrefix parents potentialChildParents = parents == (init potentialChildParents)