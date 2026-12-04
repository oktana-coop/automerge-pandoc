{-# LANGUAGE OverloadedStrings #-}

module PandocReader (toPandoc, readAutomerge) where

import Automerge (BlockMarker (..), BlockSpan (..), CodeBlock (..), CodeBlockLanguage (..), RawBlockFormat (..), Heading (..), HeadingLevel (..), Image(..), Link (..), Mark (..), NoteId (..), PandocAttributes (..), Span (..), TextSpan (..), isEmbed, isParent, parseAutomergeSpansText, takeUntilNextSameBlockTypeSibling, takeUntilNonEmbedBlockSpan)
import Control.Monad ((>=>))
import Control.Monad.Except (throwError)
import Data.Aeson (eitherDecodeStrictText)
import Data.Bifunctor (first)
import Data.List (find, groupBy, partition)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty, toList)
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import Data.Tree (Tree (Node), foldTree, unfoldForest)
import Text.Pandoc (PandocError (PandocParseError), ReaderOptions)
import Text.Pandoc.Builder as Pandoc
  ( Attr,
    Block (..),
    Blocks,
    Format (..),
    Inline (Note, Str),
    Inlines,
    ListNumberDelim (DefaultDelim),
    ListNumberStyle (DefaultStyle),
    Meta,
    Pandoc (..),
    caption,
    codeWith,
    emph,
    fromList,
    linkWith,
    nullMeta,
    singleton,
    str,
    strong,
    toList, imageWith, emptyCaption, Caption,
  )
import Text.Pandoc.Class (PandocMonad)
import Text.Pandoc.Shared (stringify)
import Text.Pandoc.Sources (ToSources, sourcesToText, toSources)
import Utils.Sequence (firstValue)

-- Although ReaderOptions are not used, the function is written like this so that it's consistent with the other Pandoc reader functions.
readAutomerge :: (PandocMonad m, ToSources a) => ReaderOptions -> a -> m Pandoc
readAutomerge _ =
  -- Using Kleisli composition to compose the 2 smaller functions in the monadic context (PandocMonad)
  parseSpansAndHandleErrors >=> toPandoc
  where
    -- Here we parse the JSON Automerge spans but also convert a potential error to a Pandoc parsing error
    -- The result is a list of Automerge spans wrapped within a Pandoc monad.
    parseSpansAndHandleErrors :: (ToSources a, PandocMonad m) => a -> m [Automerge.Span]
    parseSpansAndHandleErrors = either handleParsingErrorMessage pure . parseSpans

    parseSpans :: (ToSources a) => a -> Either String [Span]
    parseSpans = parseAutomergeSpansText . sourcesToText . toSources

    handleParsingErrorMessage :: (PandocMonad m) => String -> m a
    handleParsingErrorMessage = throwError . PandocParseError . T.pack

toPandoc :: (PandocMonad m) => [Automerge.Span] -> m Pandoc.Pandoc
toPandoc spans = either throwError pure $ do
  meta <- readMeta metaSpans
  blocks <- convertSpansToBlocks bodySpans
  pure $ Pandoc.Pandoc meta (Pandoc.toList blocks)
  where
    -- The metadata is a block at the top level.
    (metaSpans, bodySpans) = partition isTopLevelMetaSpan spans

    isTopLevelMetaSpan :: Automerge.Span -> Bool
    isTopLevelMetaSpan (Automerge.BlockSpan (AutomergeBlock (MetaMarker _) [] _)) = True
    isTopLevelMetaSpan _ = False

    readMeta :: [Automerge.Span] -> Either PandocError Pandoc.Meta
    readMeta [] = Right Pandoc.nullMeta
    readMeta [Automerge.BlockSpan (AutomergeBlock (MetaMarker meta) _ _)] = first toDecodeError (eitherDecodeStrictText meta)
    readMeta _ = Left $ PandocParseError "Error in mapping: found more than one metadata node"

    toDecodeError :: String -> PandocError
    toDecodeError message = PandocParseError $ "Error in mapping: could not decode the metadata: " <> T.pack message

    convertSpansToBlocks :: [Automerge.Span] -> Either PandocError Pandoc.Blocks
    convertSpansToBlocks = fromMaybe (Right $ Pandoc.fromList []) . fmap treeToPandocBlocks . buildTree

newtype NoteId = NoteId T.Text deriving (Show, Eq, Ord)

data BlockNode = PandocBlock Pandoc.Block | BulletListItem | OrderedListItem | Caption | ShortCaption | NoteRef PandocReader.NoteId | NoteContent PandocReader.NoteId | Metadata deriving (Show)

data DocNode = Root | BlockNode BlockNode | InlineNode Pandoc.Inlines deriving (Show)

buildTree :: [Automerge.Span] -> Maybe (Tree DocNode)
buildTree = (fmap (mapNotesToPandocNotes . groupListItems . buildRawTree)) . nonEmpty

buildRawTree :: NonEmpty Automerge.Span -> Tree DocNode
buildRawTree spans = Node Root $ unfoldForest buildDocNode $ getTopLevelBlockSeeds spansList
  where
    spansList = Data.List.NonEmpty.toList spans
    getTopLevelBlockSeeds = getChildBlockSeeds Nothing

buildDocNode :: (Automerge.Span, [Automerge.Span]) -> (DocNode, [(Automerge.Span, [Automerge.Span])])
buildDocNode (currentSpan, remainingSpans) = case currentSpan of
  -- Non-embed block markers
  (Automerge.BlockSpan blockSpan@(AutomergeBlock marker _ False)) -> (buildBlockNode marker, getChildSeeds blockSpan remainingSpans)
  -- Embed block markers don't have children
  (Automerge.BlockSpan (AutomergeBlock marker _ True)) -> (buildBlockNode marker, [])
  -- Text spans
  (Automerge.TextSpan textSpan) -> (InlineNode $ convertTextSpan textSpan, [])

getChildSeeds :: Automerge.BlockSpan -> [Automerge.Span] -> [(Automerge.Span, [Automerge.Span])]
getChildSeeds blockSpan = (addChildlessSeed . Automerge.takeUntilNonEmbedBlockSpan) <> (getChildBlockSeeds $ Just blockSpan)
  where
    addChildlessSeed = map (\x -> (x, []))

getChildBlockSeeds :: Maybe Automerge.BlockSpan -> [Automerge.Span] -> [(Automerge.Span, [Automerge.Span])]
getChildBlockSeeds blockSpan = addChildBlocks
  where
    addChildBlocks [] = []
    addChildBlocks (x : xs) = case x of
      -- Note that we will enter this case even when `blockSpan` is `Nothing`.
      -- In this case, `Automerge.isParent` will return true for the top-level blocks.
      Automerge.BlockSpan currentSpan | Automerge.isParent blockSpan currentSpan && (not $ isEmbed currentSpan) -> createChildBlockSeed currentSpan xs : addChildBlocks xs
      _ -> addChildBlocks xs
      where
        createChildBlockSeed :: BlockSpan -> [Automerge.Span] -> (Automerge.Span, [Automerge.Span])
        -- We stop seeding when we encounter a same block type sibling so that children don't get added (replicated) to all siblings
        createChildBlockSeed blSpan restSpans = (Automerge.BlockSpan blSpan, Automerge.takeUntilNextSameBlockTypeSibling blSpan restSpans)

buildBlockNode :: BlockMarker -> DocNode
buildBlockNode marker = case marker of
  Automerge.ParagraphMarker -> BlockNode $ PandocBlock $ Pandoc.Para []
  Automerge.HeadingMarker (Heading (HeadingLevel level) pandocAttributes) -> BlockNode $ PandocBlock $ Pandoc.Header level (toPandocAttr pandocAttributes) []
  Automerge.CodeBlockMarker (Automerge.CodeBlock maybeLanguage pandocAttributes) ->
    BlockNode $ PandocBlock $ Pandoc.CodeBlock (toPandocAttr (pandocAttributes {classes = languageClass <> classes pandocAttributes})) T.empty
    where
      languageClass = [language | Just (CodeBlockLanguage language) <- [maybeLanguage]]
  Automerge.RawBlockMarker (RawBlockFormat format) -> BlockNode $ PandocBlock $ Pandoc.RawBlock (Pandoc.Format format) T.empty
  Automerge.UnorderedListItemMarker -> BlockNode $ BulletListItem
  Automerge.OrderedListItemMarker -> BlockNode $ OrderedListItem
  Automerge.BlockQuoteMarker -> BlockNode $ PandocBlock $ Pandoc.BlockQuote []
  Automerge.ImageMarker (Automerge.Image imgSrc imgTitle imgAlt pandocAttributes) -> InlineNode $ Pandoc.imageWith (toPandocAttr pandocAttributes) imgSrc imgTitleText imgAltInlines
    where
      imgTitleText = fromMaybe T.empty imgTitle
      imgAltInlines = maybe mempty Pandoc.str imgAlt
  Automerge.FigureMarker pandocAttributes -> BlockNode $ PandocBlock $ Pandoc.Figure (toPandocAttr pandocAttributes) emptyCaption []
  Automerge.CaptionMarker -> BlockNode $ PandocReader.Caption
  Automerge.ShortCaptionMarker -> BlockNode $ PandocReader.ShortCaption
  Automerge.HorizontalRuleMarker -> BlockNode $ PandocBlock $ Pandoc.HorizontalRule
  Automerge.NoteRefMarker (Automerge.NoteId noteId) -> BlockNode $ NoteRef (PandocReader.NoteId noteId)
  Automerge.NoteContentMarker (Automerge.NoteId noteId) -> BlockNode $ NoteContent (PandocReader.NoteId noteId)
  Automerge.MetaMarker _ -> BlockNode Metadata

toPandocAttr :: Automerge.PandocAttributes -> Pandoc.Attr
toPandocAttr pandocAttributes = (identifier pandocAttributes, classes pandocAttributes, keyValues pandocAttributes)

convertTextSpan :: Automerge.TextSpan -> Pandoc.Inlines
convertTextSpan = convertMarksToInlines <*> convertTextToInlines

convertTextToInlines :: Automerge.TextSpan -> Pandoc.Inlines
convertTextToInlines = Pandoc.str . value

convertMarksToInlines :: Automerge.TextSpan -> Pandoc.Inlines -> Pandoc.Inlines
convertMarksToInlines textSpan inlines = foldl' (flip markToInlines) inlines $ marks textSpan

markToInlines :: Automerge.Mark -> Pandoc.Inlines -> Pandoc.Inlines
markToInlines mark = case mark of
  Automerge.Strong -> Pandoc.strong
  Automerge.Emphasis -> Pandoc.emph
  Automerge.LinkMark automergeLink -> Pandoc.linkWith (toPandocAttr (linkPandocAttributes automergeLink)) (url automergeLink) (linkTitle automergeLink)
  Automerge.Code pandocAttributes -> Pandoc.codeWith (toPandocAttr pandocAttributes) . concatStrInlines
    where
      concatStrInlines :: Inlines -> T.Text
      concatStrInlines inlines = T.concat [t | Pandoc.Str t <- Pandoc.toList inlines]

groupListItems :: Tree DocNode -> Tree DocNode
groupListItems = foldTree addListNodes
  where
    addListNodes :: DocNode -> [Tree DocNode] -> Tree DocNode
    addListNodes node subtrees = Node node $ case node of
      Root -> groupAdjacentListItems subtrees
      BlockNode _ -> groupAdjacentListItems subtrees
      InlineNode _ -> subtrees

groupAdjacentListItems :: [Tree DocNode] -> [Tree DocNode]
groupAdjacentListItems = concatMap nestListItemGroupsUnderList . groupBy isAdjacentListItemNode
  where
    isAdjacentListItemNode :: Tree DocNode -> Tree DocNode -> Bool
    isAdjacentListItemNode (Node (BlockNode (BulletListItem)) _) (Node (BlockNode (BulletListItem)) _) = True
    isAdjacentListItemNode (Node (BlockNode (OrderedListItem)) _) (Node (BlockNode (OrderedListItem)) _) = True
    isAdjacentListItemNode _ _ = False

    nestListItemGroupsUnderList :: [Tree DocNode] -> [Tree DocNode]
    nestListItemGroupsUnderList group = case (find listItemInGroup group) of
      -- add bullet list node
      Just (Node (BlockNode (BulletListItem)) _) -> [Node (BlockNode $ PandocBlock $ Pandoc.BulletList []) group]
      -- add ordered list node
      Just (Node (BlockNode (OrderedListItem)) _) -> [Node (BlockNode $ PandocBlock $ Pandoc.OrderedList (1, DefaultStyle, DefaultDelim) []) group]
      _ -> group

listItemInGroup :: Tree DocNode -> Bool
listItemInGroup (Node (BlockNode (BulletListItem)) _) = True
listItemInGroup (Node (BlockNode (OrderedListItem)) _) = True
listItemInGroup _ = False

mapNotesToPandocNotes :: Tree DocNode -> Tree DocNode
mapNotesToPandocNotes tree = pruneNonPandocNodeNotes $ replaceNoteRefsWithPandocNotes noteContentsMap tree
  where
    noteContentsMap = buildNoteContentsMap tree

type NoteContentsMap = M.Map PandocReader.NoteId (Tree DocNode)

buildNoteContentsMap :: Tree DocNode -> NoteContentsMap
buildNoteContentsMap subtree@(Node node children) = case node of
  BlockNode (NoteContent noteId) -> M.insert noteId subtree childMaps
  _ -> childMaps
  where
    childMaps = M.unions (map buildNoteContentsMap children)

replaceNoteRefsWithPandocNotes :: NoteContentsMap -> Tree DocNode -> Tree DocNode
replaceNoteRefsWithPandocNotes noteContentsMap = replaceNoteRefs
  where
    replaceNoteRefs (Node (BlockNode (NoteRef noteId)) _) =
      case M.lookup noteId noteContentsMap of
        Just (Node _ noteContents) ->
          Node (InlineNode (singleton $ Pandoc.Note [])) noteContents
        Nothing ->
          -- Leave as an orphan ref; will be pruned later
          Node (BlockNode (NoteRef noteId)) []
    -- Non-ref nodes remain the same. Call `replaceNoteRefs` recursively for their children.
    replaceNoteRefs (Node node children) = Node node $ map replaceNoteRefs children

pruneNonPandocNodeNotes :: Tree DocNode -> Tree DocNode
pruneNonPandocNodeNotes (Node node children) = Node node prunedChildren
  where
    prunedChildren = [pruneNonPandocNodeNotes child | child <- children, not (isNoteContentNode child || isNoteRefNode child)]
      where
        isNoteRefNode (Node (BlockNode (NoteRef _)) _) = True
        isNoteRefNode _ = False

        isNoteContentNode (Node (BlockNode (NoteContent _)) _) = True
        isNoteContentNode _ = False

treeToPandocBlocks :: Tree DocNode -> Either PandocError Pandoc.Blocks
treeToPandocBlocks tree = sequenceA (foldTree treeNodeToPandocElement tree) >>= getBlockSeq

data PandocElement = BlockElement Pandoc.Block | InlineElement Pandoc.Inlines | CaptionElement Pandoc.Caption | ShortCaptionElement Pandoc.Inlines

treeNodeToPandocElement :: DocNode -> [[Either PandocError PandocElement]] -> [Either PandocError PandocElement]
treeNodeToPandocElement node childrenNodes = case node of
  Root -> concat childrenNodes
  (BlockNode (PandocBlock (Pandoc.Para _))) -> [fmap (BlockElement . Pandoc.Para . Pandoc.toList) (concatChildrenInlines childrenNodes)]
  (BlockNode (PandocBlock (Pandoc.Header level attr _))) -> [fmap (BlockElement . Pandoc.Header level attr . Pandoc.toList) (concatChildrenInlines childrenNodes)]
  (BlockNode (PandocBlock (Pandoc.CodeBlock attr _))) ->
    [ do
        inlines <- concatChildrenInlines childrenNodes
        case firstInline inlines of
          Just (Str text) -> Right $ BlockElement $ Pandoc.CodeBlock attr text
          _ -> Left $ PandocParseError "Error in mapping: Could not extract code block text"
    ]
  (BlockNode (PandocBlock (Pandoc.RawBlock format _))) -> [BlockElement . Pandoc.RawBlock format <$> concatChildrenText childrenNodes]
  (BlockNode (BulletListItem)) -> wrapInlinesToPlain . concatAdjacentInlines $ concat childrenNodes
  (BlockNode (OrderedListItem)) -> wrapInlinesToPlain . concatAdjacentInlines $ concat childrenNodes
  (BlockNode (PandocBlock (Pandoc.BulletList _))) -> [fmap (BlockElement . Pandoc.BulletList) (mapToChildBlocks childrenNodes)]
  (BlockNode (PandocBlock (Pandoc.OrderedList attrs _))) -> [fmap (BlockElement . Pandoc.OrderedList attrs) (mapToChildBlocks childrenNodes)]
  (BlockNode (PandocBlock (Pandoc.BlockQuote _))) -> [fmap (BlockElement . Pandoc.BlockQuote) (collectChildrenAsBlocks childrenNodes)]
  (BlockNode (Caption)) -> [buildCaptionElement childrenNodes]
  (BlockNode (ShortCaption)) -> [fmap ShortCaptionElement (concatChildrenInlines childrenNodes)]
  (BlockNode (PandocBlock (Pandoc.Figure attr _ _))) -> [buildFigureElement attr childrenNodes]
  (BlockNode (PandocBlock (Pandoc.HorizontalRule))) -> [Right $ BlockElement Pandoc.HorizontalRule]
  (BlockNode (NoteRef _)) -> [Left $ PandocParseError "Error in mapping: found unmapped or orphan note ref node"]
  (BlockNode (NoteContent _)) -> [Left $ PandocParseError "Error in mapping: found unmapped or orphan note content node"]
  (BlockNode Metadata) -> [Left $ PandocParseError "Error in mapping: found a metadata node below the top level"]
  (InlineNode inlines) -> case Pandoc.toList inlines of
    -- A note can have block children, so it needs different handling compared to other inline nodes.
    -- We assume that Inline nodes contain a note only contain a single element since we are creating them in this module (see `replaceNoteRefsWithPandocNotes`).
    [Pandoc.Note []] ->
      [fmap (InlineElement . Pandoc.singleton . Pandoc.Note) (collectChildrenAsBlocks childrenNodes)]
    -- In the generic case for inlines, just wrap them with a list of a single `InlineElement`.
    _ ->
      [Right $ InlineElement inlines]
  _ -> undefined
  where
    concatChildrenInlines :: [[Either PandocError PandocElement]] -> Either PandocError Pandoc.Inlines
    concatChildrenInlines children = concatInlines $ map (>>= assertInlines) $ concat children
      where
        concatInlines :: [Either PandocError Pandoc.Inlines] -> Either PandocError Pandoc.Inlines
        concatInlines eitherInlines = fmap mconcat $ sequenceA eitherInlines

    concatChildrenText :: [[Either PandocError PandocElement]] -> Either PandocError T.Text
    concatChildrenText = fmap (stringify . Pandoc.toList) . concatChildrenInlines

    collectChildrenAsBlocks :: [[Either PandocError PandocElement]] -> Either PandocError [Pandoc.Block]
    collectChildrenAsBlocks = traverseAssertingChildIsBlock . wrapInlinesToPlain . concatAdjacentInlines . concat

    -- The short caption has a block of its own, so text right under the caption is a Plain block of it.
    buildCaptionElement :: [[Either PandocError PandocElement]] -> Either PandocError PandocElement
    buildCaptionElement children = do
      let (shortCaptionElements, blockChildren) = partition isShortCaptionElement $ concat children
      shortCaption <- buildShortCaption shortCaptionElements
      blocks <- collectChildrenAsBlocks [blockChildren]
      pure $ CaptionElement $ Pandoc.caption shortCaption (Pandoc.fromList blocks)
      where
        isShortCaptionElement :: Either PandocError PandocElement -> Bool
        isShortCaptionElement (Right (ShortCaptionElement _)) = True
        isShortCaptionElement _ = False

        buildShortCaption :: [Either PandocError PandocElement] -> Either PandocError (Maybe [Pandoc.Inline])
        buildShortCaption [] = Right Nothing
        buildShortCaption [Right (ShortCaptionElement inlines)] = Right $ Just $ Pandoc.toList inlines
        buildShortCaption _ = Left $ PandocParseError "Error in mapping: caption has more than one short caption"

    buildFigureElement :: Pandoc.Attr -> [[Either PandocError PandocElement]] -> Either PandocError PandocElement
    buildFigureElement attr children = do
      let (captionElements, blockChildren) = partitionFigureChildren $ concat children
      figCaption <- buildFigureCaption captionElements
      figBlocks <- collectChildrenAsBlocks [blockChildren]
      pure $ BlockElement $ Pandoc.Figure attr figCaption figBlocks
      where
        partitionFigureChildren :: [Either PandocError PandocElement] -> ([Either PandocError PandocElement], [Either PandocError PandocElement])
        partitionFigureChildren = partition isCaptionElement
          where
            isCaptionElement (Right (CaptionElement _)) = True
            isCaptionElement _ = False

        buildFigureCaption :: [Either PandocError PandocElement] -> Either PandocError Pandoc.Caption
        buildFigureCaption [] = Right emptyCaption
        buildFigureCaption [item] = item >>= assertCaption
        buildFigureCaption _ = Left $ PandocParseError "Error in mapping: figure has more than one caption"

    concatAdjacentInlines :: [Either PandocError PandocElement] -> [Either PandocError PandocElement]
    concatAdjacentInlines = foldr mergeOrAppendAdjacent []
      where
        mergeOrAppendAdjacent :: Either PandocError PandocElement -> [Either PandocError PandocElement] -> [Either PandocError PandocElement]
        mergeOrAppendAdjacent x [] = [x]
        mergeOrAppendAdjacent (Right (InlineElement currentInlines)) (Right (InlineElement firstOfRestInlines) : rest) =
          (Right (InlineElement (currentInlines <> firstOfRestInlines)) : rest)
        mergeOrAppendAdjacent x rest = (x : rest)

    wrapInlinesToPlain :: [Either PandocError PandocElement] -> [Either PandocError PandocElement]
    wrapInlinesToPlain eitherInlines = (fmap . fmap) wrapInlines eitherInlines
      where
        wrapInlines :: PandocElement -> PandocElement
        wrapInlines (BlockElement block) = BlockElement block
        wrapInlines (CaptionElement c) = CaptionElement c
        wrapInlines (ShortCaptionElement inlines) = ShortCaptionElement inlines
        wrapInlines (InlineElement inlines) = BlockElement $ Pandoc.Plain $ Pandoc.toList inlines

    mapToChildBlocks :: [[Either PandocError PandocElement]] -> Either PandocError [[Pandoc.Block]]
    mapToChildBlocks children = (traverse . traverse) (>>= assertBlock) children

    traverseAssertingChildIsBlock :: [Either PandocError PandocElement] -> Either PandocError [Pandoc.Block]
    traverseAssertingChildIsBlock children = traverse (>>= assertBlock) children

    firstInline :: Pandoc.Inlines -> Maybe Pandoc.Inline
    firstInline = firstValue

getBlockSeq :: [PandocElement] -> Either PandocError Pandoc.Blocks
getBlockSeq = fmap Pandoc.fromList . traverse assertBlock

assertBlock :: PandocElement -> Either PandocError Pandoc.Block
assertBlock (BlockElement block) = Right block
assertBlock (InlineElement _) = Left $ PandocParseError "Error in mapping: found orphan inline node"
assertBlock (CaptionElement _) = Left $ PandocParseError "Error in mapping: found orphan caption node"
assertBlock (ShortCaptionElement _) = Left $ PandocParseError "Error in mapping: found orphan short caption node"

assertInlines :: PandocElement -> Either PandocError Pandoc.Inlines
assertInlines (BlockElement _) = Left $ PandocParseError "Error in mapping: found block node in inline node slot"
assertInlines (CaptionElement _) = Left $ PandocParseError "Error in mapping: found caption node in inline node slot"
assertInlines (ShortCaptionElement _) = Left $ PandocParseError "Error in mapping: found short caption node in inline node slot"
assertInlines (InlineElement inlines) = Right $ inlines

assertCaption :: PandocElement -> Either PandocError Pandoc.Caption
assertCaption (CaptionElement c) = Right c
assertCaption (BlockElement _) = Left $ PandocParseError "Error in mapping: found block node in caption node slot"
assertCaption (InlineElement _) = Left $ PandocParseError "Error in mapping: found inline node in caption node slot"
assertCaption (ShortCaptionElement _) = Left $ PandocParseError "Error in mapping: found short caption node in caption node slot"
