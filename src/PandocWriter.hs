module PandocWriter (writeAutomerge) where

import Automerge (BlockMarker (..), BlockSpan (..), BlockType (..), CodeBlock (..), CodeBlockLanguage (..), RawBlockFormat (..), Heading (..), HeadingLevel (..), Image (..), Link (..), Mark (..), NoteId (..), PandocAttributes (..), Span (..), TextSpan (..), toJSONText)
import Control.Monad (zipWithM)
import Control.Monad.State (State, get, modify, runState)
import Control.Monad.Writer (WriterT, runWriterT, tell)
import Data.Maybe (isJust)
import qualified Data.Text as T
import Text.Pandoc (WriterOptions)
import Text.Pandoc.Class (PandocMonad, report)
import Text.Pandoc.Definition as Pandoc (Attr, Block (..), Caption (..), Format (..), Inline (..), Meta, Pandoc (Pandoc), QuoteType (..), isNullMeta)
import Text.Pandoc.Logging (LogMessage (BlockNotRendered, InlineNotRendered))
import Text.Pandoc.Shared (stringify)
import Utils.JSON (stringifyObject)

data ContainerBlockType = BulletListItem | OrderedListItem | BlockQuote | Figure Pandoc.Attr | Caption | ShortCaption deriving (Show, Eq)

data NoteData = NoteData
  { noteCounter :: Int,
    -- Accumulated note content spans
    noteContents :: [Automerge.Span]
  }

type NotesState = State NoteData

data Unrepresentable = UnrepresentableBlock Pandoc.Block | UnrepresentableInline Pandoc.Inline

type UnrepresentableWriter = WriterT [Unrepresentable]

toAutomergeBlockType :: ContainerBlockType -> BlockType
toAutomergeBlockType BulletListItem = Automerge.UnorderedListItemType
toAutomergeBlockType OrderedListItem = Automerge.OrderedListItemType
toAutomergeBlockType PandocWriter.BlockQuote = Automerge.BlockQuoteType
toAutomergeBlockType (PandocWriter.Figure _) = Automerge.FigureType
toAutomergeBlockType PandocWriter.Caption = Automerge.CaptionType
toAutomergeBlockType ShortCaption = Automerge.ShortCaptionType

writeAutomerge :: (PandocMonad m) => WriterOptions -> Pandoc.Pandoc -> m T.Text
writeAutomerge _ (Pandoc.Pandoc meta blocks) = do
  mapM_ (report . toLogMessage) unrepresentable
  pure $ toJSONText (metaSpans meta ++ mainSpans ++ noteContents notesState)
  where
    ((mainSpans, unrepresentable), notesState) = runState (runWriterT (blocksToAutomergeSpans [] blocks)) initialState
    initialState = NoteData 0 []

    toLogMessage :: Unrepresentable -> LogMessage
    toLogMessage (UnrepresentableBlock block) = BlockNotRendered block
    toLogMessage (UnrepresentableInline inline) = InlineNotRendered inline

-- Automerge's rich text has no metadata, so it's written as one block at the start, holding Pandoc's JSON for it.
metaSpans :: Pandoc.Meta -> [Automerge.Span]
metaSpans meta
  | Pandoc.isNullMeta meta = []
  | otherwise = [Automerge.BlockSpan $ AutomergeBlock (MetaMarker $ stringifyObject meta) [] True]

blocksToAutomergeSpans :: [Automerge.BlockType] -> [Pandoc.Block] -> UnrepresentableWriter NotesState [Automerge.Span]
blocksToAutomergeSpans parentBlockTypes blocks = concat <$> zipWithM blockSpans (Nothing : map Just blocks) blocks
  where
    blockSpans :: Maybe Pandoc.Block -> Pandoc.Block -> UnrepresentableWriter NotesState [Automerge.Span]
    -- Automerge's rich text infers lists from their items, so a list right after one of the same kind
    -- is unrepresentable: the two would read back as one.
    blockSpans (Just previousBlock) block | isListOfSameKind previousBlock block = unrepresentableBlock block
    -- Automerge's rich text has only paragraphs, and text reads back as a Plain only right after
    -- a container's marker, so a Plain anywhere else is written as a paragraph.
    blockSpans previousBlock (Pandoc.Plain inlines)
      | isNotFirstInContainer || isTopLevel = blockToAutomergeSpans parentBlockTypes (Pandoc.Para inlines)
      where
        isNotFirstInContainer = isJust previousBlock
        isTopLevel = null parentBlockTypes
    blockSpans _ block = blockToAutomergeSpans parentBlockTypes block

    isListOfSameKind :: Pandoc.Block -> Pandoc.Block -> Bool
    isListOfSameKind (Pandoc.BulletList _) (Pandoc.BulletList _) = True
    isListOfSameKind (Pandoc.OrderedList _ _) (Pandoc.OrderedList _ _) = True
    isListOfSameKind _ _ = False

blockToAutomergeSpans :: [Automerge.BlockType] -> Pandoc.Block -> UnrepresentableWriter NotesState [Automerge.Span]
blockToAutomergeSpans parentBlockTypes block = case block of
  -- Plain has no Automerge marker — its inlines flow into the preceding non-embed block's span sequence.
  Pandoc.Plain inlines -> inlinesToAutomergeSpans parentBlockTypes inlines
  Pandoc.Para inlines -> do
    inlineSpans <- inlinesToAutomergeSpans (parentBlockTypes <> [ParagraphType]) inlines
    let blockSpan = Automerge.BlockSpan $ AutomergeBlock ParagraphMarker parentBlockTypes False
    return (blockSpan : inlineSpans)
  Pandoc.Header level attr inlines -> do
    inlineSpans <- inlinesToAutomergeSpans (parentBlockTypes <> [HeadingType]) inlines
    let blockSpan = Automerge.BlockSpan $ AutomergeBlock (Automerge.HeadingMarker $ Heading (HeadingLevel level) (fromPandocAttr attr)) parentBlockTypes False
    return (blockSpan : inlineSpans)
  Pandoc.CodeBlock attr text ->
    return
      [ Automerge.BlockSpan $ AutomergeBlock (Automerge.CodeBlockMarker $ codeBlockFromPandocAttr attr) parentBlockTypes False,
        Automerge.TextSpan $ AutomergeText text []
      ]
  Pandoc.RawBlock (Pandoc.Format format) text ->
    return
      [ Automerge.BlockSpan $ AutomergeBlock (Automerge.RawBlockMarker $ Automerge.RawBlockFormat format) parentBlockTypes False,
        Automerge.TextSpan $ AutomergeText text []
      ]
  Pandoc.BulletList items ->
    concat <$> mapM (containerBlockToAutomergeSpans parentBlockTypes BulletListItem) items
  Pandoc.OrderedList (start, _, _) items
    -- Automerge's rich text infers lists from their items, so an ordered list that doesn't start at 1
    -- is unrepresentable: it would read back starting at 1.
    | start /= 1 -> unrepresentableBlock block
    | otherwise -> concat <$> mapM (containerBlockToAutomergeSpans parentBlockTypes OrderedListItem) items
  Pandoc.BlockQuote blocks ->
    containerBlockToAutomergeSpans parentBlockTypes PandocWriter.BlockQuote blocks
  Pandoc.HorizontalRule -> return [Automerge.BlockSpan $ AutomergeBlock HorizontalRuleMarker parentBlockTypes False]
  Pandoc.Figure attr figCaption figBlocks -> do
    let figure = PandocWriter.Figure attr
        figureSpan = containerBlockToSpan parentBlockTypes figure
        figureChildParents = parentBlockTypes <> [toAutomergeBlockType figure]
    -- Emit figure blocks before the caption so embed blocks (e.g. ImageMarker) attach to the figure, not the caption.
    blockSpans <- blocksToAutomergeSpans figureChildParents figBlocks
    captionSpans <- captionToAutomergeSpans figureChildParents figCaption
    return (figureSpan : blockSpans ++ captionSpans)
  _ -> unrepresentableBlock block

captionToAutomergeSpans :: [Automerge.BlockType] -> Pandoc.Caption -> UnrepresentableWriter NotesState [Automerge.Span]
captionToAutomergeSpans _ (Pandoc.Caption Nothing []) = return []
captionToAutomergeSpans captionParents (Pandoc.Caption maybeShortCaption captionBlocks) = do
  let captionSpan = containerBlockToSpan captionParents PandocWriter.Caption
      childParents = captionParents <> [toAutomergeBlockType PandocWriter.Caption]
  blockSpans <- blocksToAutomergeSpans childParents captionBlocks
  -- Text belongs to the block marker before it, so the short caption comes after the caption's blocks.
  shortCaptionSpans <- maybe (return []) (shortCaptionToAutomergeSpans childParents) maybeShortCaption
  return (captionSpan : blockSpans ++ shortCaptionSpans)

shortCaptionToAutomergeSpans :: [Automerge.BlockType] -> [Pandoc.Inline] -> UnrepresentableWriter NotesState [Automerge.Span]
shortCaptionToAutomergeSpans parents shortCaption = do
  let shortCaptionSpan = containerBlockToSpan parents ShortCaption
  inlineSpans <- inlinesToAutomergeSpans (parents <> [toAutomergeBlockType ShortCaption]) shortCaption
  return (shortCaptionSpan : inlineSpans)

fromPandocAttr :: Pandoc.Attr -> Automerge.PandocAttributes
fromPandocAttr (attrIdentifier, attrClasses, attrKeyValues) =
  PandocAttributes {identifier = attrIdentifier, classes = attrClasses, keyValues = attrKeyValues}

codeBlockFromPandocAttr :: Pandoc.Attr -> Automerge.CodeBlock
codeBlockFromPandocAttr attr@(attrIdentifier, attrClasses, attrKeyValues) = case attrClasses of
  [] -> Automerge.CodeBlock Nothing (fromPandocAttr attr)
  -- Assuming language is the first class in Pandoc class attributes.
  language : otherClasses -> Automerge.CodeBlock (Just $ Automerge.CodeBlockLanguage language) (fromPandocAttr (attrIdentifier, otherClasses, attrKeyValues))

containerBlockToAutomergeSpans :: [Automerge.BlockType] -> ContainerBlockType -> [Pandoc.Block] -> UnrepresentableWriter NotesState [Automerge.Span]
containerBlockToAutomergeSpans parents itemType children = do
  let containerSpan = containerBlockToSpan parents itemType
      childParentTypes = parents <> [toAutomergeBlockType itemType]
  childSpans <- blocksToAutomergeSpans childParentTypes children
  return (containerSpan : childSpans)

containerBlockToSpan :: [Automerge.BlockType] -> ContainerBlockType -> Automerge.Span
containerBlockToSpan parents containerType =
  Automerge.BlockSpan $ AutomergeBlock (containerBlockMarker containerType) parents False
  where
    containerBlockMarker :: ContainerBlockType -> BlockMarker
    containerBlockMarker BulletListItem = UnorderedListItemMarker
    containerBlockMarker OrderedListItem = OrderedListItemMarker
    containerBlockMarker PandocWriter.BlockQuote = BlockQuoteMarker
    containerBlockMarker (PandocWriter.Figure attr) = FigureMarker (fromPandocAttr attr)
    containerBlockMarker PandocWriter.Caption = CaptionMarker
    containerBlockMarker ShortCaption = ShortCaptionMarker

inlinesToAutomergeSpans :: [Automerge.BlockType] -> [Pandoc.Inline] -> UnrepresentableWriter NotesState [Automerge.Span]
inlinesToAutomergeSpans parents inlines =
  -- Use fmap to lift `mergeSameMarkSpans . concat` over the State structure
  fmap (mergeSameMarkSpans . concat) (perInlineSpans inlines)
  where
    -- Convert each inline into a list of spans, inside the State monad.
    perInlineSpans :: [Pandoc.Inline] -> UnrepresentableWriter NotesState [[Automerge.Span]]
    perInlineSpans = mapM (inlineToAutomergeSpans parents)

inlineToAutomergeSpans :: [Automerge.BlockType] -> Pandoc.Inline -> UnrepresentableWriter NotesState [Automerge.Span]
inlineToAutomergeSpans parents inline = case inline of
  Pandoc.Note noteBlocks -> do
    -- Generate note ID and create note content
    notesState <- get
    let newNoteId = noteCounter notesState + 1
        noteIdText = T.pack $ show newNoteId

    -- Convert note blocks to spans
    noteContentChildBlockSpans <- blocksToAutomergeSpans [NoteContentType] noteBlocks
    let noteContentSpan = Automerge.BlockSpan $ AutomergeBlock (NoteContentMarker $ Automerge.NoteId noteIdText) [] False
        noteContentSpans = noteContentSpan : noteContentChildBlockSpans

    -- Update state
    modify
      ( \currentNotestState ->
          -- Getting a new state using the record update syntax.
          currentNotestState
            { noteCounter = newNoteId,
              noteContents = noteContents currentNotestState ++ noteContentSpans
            }
      )

    -- Return embedded note reference span
    return [Automerge.BlockSpan $ AutomergeBlock (NoteRefMarker $ Automerge.NoteId noteIdText) parents True]
  Pandoc.Strong inlines -> do
    wrappedSpans <- inlinesToAutomergeSpans parents inlines
    return $ addMark Automerge.Strong wrappedSpans
  Pandoc.Emph inlines -> do
    wrappedSpans <- inlinesToAutomergeSpans parents inlines
    return $ addMark Automerge.Emphasis wrappedSpans
  Pandoc.Link attr inlines (linkUrl, linkTtl) -> do
    wrappedSpans <- inlinesToAutomergeSpans parents inlines
    return $ addMark (Automerge.LinkMark $ Automerge.Link {url = linkUrl, linkTitle = linkTtl, linkPandocAttributes = fromPandocAttr attr}) wrappedSpans
  Pandoc.Image attr altInlines (imgUrl, imgTtl) ->
    return [Automerge.BlockSpan $ AutomergeBlock (ImageMarker $ buildAutomergeImage attr imgUrl imgTtl altInlines) parents True]
  -- The quotation marks are written as text.
  Pandoc.Quoted quoteType inlines -> do
    quotedSpans <- inlinesToAutomergeSpans parents inlines
    let (openingMark, closingMark) = quotationMarks quoteType
    return (textSpan openingMark : quotedSpans ++ [textSpan closingMark])
  Pandoc.Str text -> return [textSpan text]
  Pandoc.Space -> return [textSpan (T.pack " ")]
  Pandoc.SoftBreak -> return [textSpan (T.pack " ")]
  Pandoc.LineBreak -> return [textSpan (T.pack "\n")]
  Pandoc.Code attr text -> return [Automerge.TextSpan $ AutomergeText text [Automerge.Code (fromPandocAttr attr)]]
  _ -> unrepresentableInline inline
  where
    textSpan :: T.Text -> Automerge.Span
    textSpan text = Automerge.TextSpan $ AutomergeText text []

quotationMarks :: Pandoc.QuoteType -> (T.Text, T.Text)
quotationMarks Pandoc.SingleQuote = (T.pack "\8216", T.pack "\8217") -- ‘ ’
quotationMarks Pandoc.DoubleQuote = (T.pack "\8220", T.pack "\8221") -- “ ”

unrepresentableBlock :: (Monad m) => Pandoc.Block -> UnrepresentableWriter m [Automerge.Span]
unrepresentableBlock block = do
  tell [UnrepresentableBlock block]
  return []

unrepresentableInline :: (Monad m) => Pandoc.Inline -> UnrepresentableWriter m [Automerge.Span]
unrepresentableInline inline = do
  tell [UnrepresentableInline inline]
  return []

mergeSameMarkSpans :: [Automerge.Span] -> [Automerge.Span]
mergeSameMarkSpans = foldr mergeOrAppendAdjacent []
  where
    mergeOrAppendAdjacent :: Automerge.Span -> [Automerge.Span] -> [Automerge.Span]
    mergeOrAppendAdjacent x [] = [x]
    -- We only merge if the adjacent spans are **text** spans and they have the same marks.
    mergeOrAppendAdjacent (TextSpan xTextSpan) (TextSpan firstOrRestTextSpan : rest)
      | marks xTextSpan == marks firstOrRestTextSpan =
          TextSpan (joinSameMarkTextSpans xTextSpan firstOrRestTextSpan) : rest
    mergeOrAppendAdjacent x rest = x : rest

    joinSameMarkTextSpans :: Automerge.TextSpan -> Automerge.TextSpan -> Automerge.TextSpan
    joinSameMarkTextSpans textSpan1 textSpan2 = AutomergeText (value textSpan1 <> value textSpan2) (marks textSpan1)

-- Alt text is plain text, so formatted alt text is flattened.
buildAutomergeImage :: Pandoc.Attr -> T.Text -> T.Text -> [Pandoc.Inline] -> Automerge.Image
buildAutomergeImage attr imgUrl imgTtl altInlines =
  Automerge.Image imgUrl (textToMaybe imgTtl) (textToMaybe (stringify altInlines)) (fromPandocAttr attr)
  where
    textToMaybe t = if T.null t then Nothing else Just t

addMark :: Automerge.Mark -> [Automerge.Span] -> [Automerge.Span]
addMark mark spans = fmap (addMarkToSpan mark) spans
  where
    addMarkToSpan :: Automerge.Mark -> Automerge.Span -> Automerge.Span
    addMarkToSpan m (Automerge.TextSpan textSpan) = Automerge.TextSpan textSpan {marks = m : marks textSpan}
    -- Leave non-text spans (like note refs) unchanged
    addMarkToSpan _ otherSpan = otherSpan
