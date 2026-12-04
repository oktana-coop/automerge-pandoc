{-# LANGUAGE OverloadedStrings #-}

module PandocReaderTest (tests) where

import Automerge as A (BlockType (..), Link (..), Mark (..), PandocAttributes (..), Span)
import AutomergeTestUtils as Automerge (blockQuoteSpan, captionSpan, codeBlockSpanWithPandocAttributes, codeTextSpan, emphasisTextSpan, figureSpan, figureSpanWithPandocAttributes, heading1Span, heading2Span, heading4Span, headingSpanWithPandocAttributes, horizontalRuleSpan, imageSpan, imageSpanWithPandocAttributes, linkTextSpan, metaSpan, noteContentSpan, noteRefSpan, orderedListItemSpan, paragraphSpan, rawBlockSpan, shortCaptionSpan, strongTextSpan, textSpan, textSpanWithMarks, unorderedListItemSpan)
import qualified Data.Text as T
import PandocReader (toPandoc)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hspec (testSpec)
import Text.Pandoc (PandocError (PandocParseError))
import Text.Pandoc.Builder as Pandoc (Pandoc, blockQuote, bulletList, caption, code, codeBlockWith, codeWith, doc, emph, emptyCaption, figure, figureWith, fromList, header, headerWith, horizontalRule, image, imageWith, link, linkWith, note, orderedList, para, plain, rawBlock, setTitle, simpleCaption, str, strong, toList)
import Text.Pandoc.Class (runIO)

tests :: IO TestTree
tests = do
  hspecTests <- testSpec "hspec" spec
  return $ testGroup "Reader" [hspecTests]

spec :: Spec
spec = do
  it "handles a list of empty automerge spans" $ do
    let input = []
        expected = fromList []

    result <- runIO $ toPandoc input
    case result of
      Left err -> expectationFailure ("toPandoc failed: " <> show err)
      Right actual -> actual `shouldBe` Pandoc.doc expected

  it "handles a simple document with headings and plain text paragraphs" $ do
    let input =
          [ Automerge.heading1Span [],
            Automerge.textSpan "A Heading 1",
            Automerge.paragraphSpan [],
            Automerge.textSpan "A paragraph",
            Automerge.paragraphSpan [],
            Automerge.textSpan "Another paragraph"
          ]

        expected =
          fromList $
            concat
              [ toList $ Pandoc.header 1 $ Pandoc.str "A Heading 1",
                toList $ Pandoc.para $ Pandoc.str "A paragraph",
                toList $ Pandoc.para $ Pandoc.str "Another paragraph"
              ]

    result <- runIO $ toPandoc input
    case result of
      Left err -> expectationFailure ("toPandoc failed: " <> show err)
      Right actual -> actual `shouldBe` Pandoc.doc expected

  describe "Marks" $ do
    it "handles strong text" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.strongTextSpan "Strong text"
            ]

          expected =
            fromList $
              concat
                [ toList $ Pandoc.para $ Pandoc.strong $ Pandoc.str "Strong text"
                ]

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles emphasized text" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.emphasisTextSpan "Emphasized text"
            ]

          expected =
            fromList $
              concat
                [ toList $ Pandoc.para $ Pandoc.emph $ Pandoc.str "Emphasized text"
                ]

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles the combination of strong and emphasized text" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.textSpanWithMarks "Both strong and emphasized text" [A.Strong, A.Emphasis]
            ]

          expected =
            fromList $
              concat
                -- TODO: There is no order in automerge marks but here the marks are inverted and it should be
                -- understood and investigated why this happens.
                [ toList $ Pandoc.para $ Pandoc.emph $ Pandoc.strong $ Pandoc.str "Both strong and emphasized text"
                ]

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles links" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.linkTextSpan "Automerge" "https://automerge.org/" "Automerge"
            ]

          expected =
            fromList $
              concat
                -- TODO: There is no order in automerge marks but here the marks are inverted and it should be
                -- understood and investigated why this happens.
                [ toList $ Pandoc.para $ Pandoc.link "https://automerge.org/" "Automerge" $ Pandoc.str "Automerge"
                ]

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles inline code" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.codeTextSpan "func1"
            ]

          expected =
            fromList $
              concat
                [ toList $ Pandoc.para $ Pandoc.code "func1"
                ]

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles text that is partially covered with marks" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "Some plain text followed by ",
              Automerge.strongTextSpan "strong text",
              Automerge.textSpan " and a link: ",
              Automerge.linkTextSpan "Automerge" "https://automerge.org/" "Automerge"
            ]

          expected =
            fromList $
              concat
                [ toList $
                    Pandoc.para $
                      fromList $
                        concat
                          [ toList $ Pandoc.str "Some plain text followed by ",
                            toList $ Pandoc.strong $ Pandoc.str "strong text",
                            toList $ Pandoc.str " and a link: ",
                            toList $ Pandoc.link "https://automerge.org/" "Automerge" $ Pandoc.str "Automerge"
                          ]
                ]

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

  describe "Lists" $ do
    it "handles unordered lists with plain text children" $ do
      let input =
            [ Automerge.heading1Span [],
              Automerge.textSpan "A Heading 1",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Paragraph above the list",
              Automerge.unorderedListItemSpan [],
              Automerge.textSpan "List item 1",
              Automerge.unorderedListItemSpan [],
              Automerge.textSpan "List item 2",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Paragraph below the list"
            ]

          expected =
            fromList $
              concat
                [ toList $ Pandoc.header 1 $ Pandoc.str "A Heading 1",
                  toList $ Pandoc.para $ Pandoc.str "Paragraph above the list",
                  -- using `Plain` pandoc blocks for list item text spans
                  toList $ Pandoc.bulletList [Pandoc.plain $ Pandoc.str "List item 1", Pandoc.plain $ Pandoc.str "List item 2"],
                  toList $ Pandoc.para $ Pandoc.str "Paragraph below the list"
                ]

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles ordered lists with plain text children" $ do
      let input =
            [ Automerge.heading1Span [],
              Automerge.textSpan "A Heading 1",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Paragraph above the list",
              Automerge.orderedListItemSpan [],
              Automerge.textSpan "List item 1",
              Automerge.orderedListItemSpan [],
              Automerge.textSpan "List item 2",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Paragraph below the list"
            ]

          expected =
            fromList $
              concat
                [ toList $ Pandoc.header 1 $ Pandoc.str "A Heading 1",
                  toList $ Pandoc.para $ Pandoc.str "Paragraph above the list",
                  -- using `Plain` pandoc blocks for list item text spans
                  toList $ Pandoc.orderedList [Pandoc.plain $ Pandoc.str "List item 1", Pandoc.plain $ Pandoc.str "List item 2"],
                  toList $ Pandoc.para $ Pandoc.str "Paragraph below the list"
                ]

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "returns list item text that includes marks in a single Pandoc `Plain` block" $ do
      let input =
            [ Automerge.heading1Span [],
              Automerge.textSpan "A Heading 1",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Paragraph above the list",
              Automerge.unorderedListItemSpan [],
              Automerge.textSpan "List item 1 with some ",
              Automerge.strongTextSpan "strong text",
              Automerge.unorderedListItemSpan [],
              Automerge.textSpan "List item 2 with a ",
              Automerge.linkTextSpan "link" "https://automerge.org/" "Automerge",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Paragraph below the list"
            ]

          expected =
            fromList $
              concat
                [ toList $ Pandoc.header 1 $ Pandoc.str "A Heading 1",
                  toList $ Pandoc.para $ Pandoc.str "Paragraph above the list",
                  toList $
                    Pandoc.bulletList
                      [ Pandoc.plain (Pandoc.str "List item 1 with some " <> (Pandoc.strong $ Pandoc.str "strong text")),
                        Pandoc.plain (Pandoc.str "List item 2 with a " <> (Pandoc.link "https://automerge.org/" "Automerge" $ str "link"))
                      ],
                  toList $ Pandoc.para $ Pandoc.str "Paragraph below the list"
                ]

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles nested lists with plain text children" $ do
      let input =
            [ Automerge.heading1Span [],
              Automerge.textSpan "A Heading 1",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Paragraph above the list",
              Automerge.unorderedListItemSpan [],
              Automerge.textSpan "List item 1",
              Automerge.unorderedListItemSpan [A.UnorderedListItemType],
              Automerge.textSpan "List item 1.1",
              Automerge.unorderedListItemSpan [A.UnorderedListItemType],
              Automerge.textSpan "List item 1.2",
              Automerge.unorderedListItemSpan [],
              Automerge.textSpan "List item 2",
              Automerge.unorderedListItemSpan [A.UnorderedListItemType],
              Automerge.textSpan "List item 2.1",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Paragraph below the list"
            ]

          expected =
            fromList $
              concat
                [ toList $ Pandoc.header 1 $ Pandoc.str "A Heading 1",
                  toList $ Pandoc.para $ Pandoc.str "Paragraph above the list",
                  toList $
                    Pandoc.bulletList
                      [ ( (Pandoc.plain $ str "List item 1")
                            <> ( Pandoc.bulletList
                                   [ Pandoc.plain $ Pandoc.str "List item 1.1",
                                     Pandoc.plain $ Pandoc.str "List item 1.2"
                                   ]
                               )
                        ),
                        ( (Pandoc.plain $ Pandoc.str "List item 2")
                            <> ( Pandoc.bulletList
                                   [Pandoc.plain $ Pandoc.str "List item 2.1"]
                               )
                        )
                      ],
                  toList $ Pandoc.para $ Pandoc.str "Paragraph below the list"
                ]

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles nested lists with child blocks and two levels of nesting" $ do
      let input =
            [ Automerge.heading1Span [],
              Automerge.textSpan "A Heading 1",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Paragraph above the list",
              Automerge.orderedListItemSpan [],
              Automerge.textSpan "List item 1",
              Automerge.heading4Span [A.OrderedListItemType],
              Automerge.textSpan "Heading 4 inside a list item",
              Automerge.orderedListItemSpan [A.OrderedListItemType],
              Automerge.textSpan "List item 1.1",
              Automerge.orderedListItemSpan [A.OrderedListItemType, A.OrderedListItemType],
              Automerge.textSpan "List item 1.1.1",
              Automerge.paragraphSpan [A.OrderedListItemType, A.OrderedListItemType, A.OrderedListItemType],
              Automerge.textSpan "Paragraph nested 3 levels deep",
              Automerge.orderedListItemSpan [A.OrderedListItemType],
              Automerge.textSpan "List item 1.2",
              Automerge.orderedListItemSpan [],
              Automerge.textSpan "List item 2",
              Automerge.orderedListItemSpan [A.OrderedListItemType],
              Automerge.textSpan "List item 2.1",
              Automerge.paragraphSpan [A.OrderedListItemType, A.OrderedListItemType],
              Automerge.textSpan "Paragraph nested 2 levels deep",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Paragraph below the list"
            ]

          expected =
            fromList $
              concat
                [ toList $ Pandoc.header 1 $ Pandoc.str "A Heading 1",
                  toList $ Pandoc.para $ Pandoc.str "Paragraph above the list",
                  toList $
                    Pandoc.orderedList
                      [ ( (plain $ str "List item 1")
                            <> (Pandoc.header 4 $ Pandoc.str "Heading 4 inside a list item")
                            <> ( Pandoc.orderedList
                                   [ ( (Pandoc.plain $ Pandoc.str "List item 1.1")
                                         <> Pandoc.orderedList
                                           [ ( (Pandoc.plain $ Pandoc.str "List item 1.1.1")
                                                 <> (Pandoc.para $ Pandoc.str "Paragraph nested 3 levels deep")
                                             )
                                           ]
                                     ),
                                     Pandoc.plain $ Pandoc.str "List item 1.2"
                                   ]
                               )
                        ),
                        ( (plain $ str "List item 2")
                            <> ( Pandoc.orderedList
                                   [ ( (Pandoc.plain $ Pandoc.str "List item 2.1")
                                         <> (Pandoc.para $ Pandoc.str "Paragraph nested 2 levels deep")
                                     )
                                   ]
                               )
                        )
                      ],
                  toList $ Pandoc.para $ Pandoc.str "Paragraph below the list"
                ]

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

  describe "BlockQuote" $ do
    it "handles a blockquote with nested paragraphs" $ do
      let input =
            [ Automerge.heading1Span [],
              Automerge.textSpan "A Heading 1",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Paragraph above the blockquote",
              Automerge.blockQuoteSpan [],
              Automerge.paragraphSpan [A.BlockQuoteType],
              Automerge.textSpan "Ticking away the moments that make up a dull day",
              Automerge.paragraphSpan [A.BlockQuoteType],
              Automerge.textSpan "You fritter and waste the hours in an offhand way",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Paragraph below the blockquote"
            ]

          expected =
            fromList $
              concat
                [ toList $ Pandoc.header 1 $ Pandoc.str "A Heading 1",
                  toList $ Pandoc.para $ Pandoc.str "Paragraph above the blockquote",
                  toList $
                    Pandoc.blockQuote $
                      fromList $
                        concat $
                          [ toList $ (Pandoc.para $ str "Ticking away the moments that make up a dull day"),
                            toList $ (Pandoc.para $ str "You fritter and waste the hours in an offhand way")
                          ],
                  toList $ Pandoc.para $ Pandoc.str "Paragraph below the blockquote"
                ]

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "wraps a text span just after the blockquote in a Plain block" $ do
      let input =
            [ Automerge.heading1Span [],
              Automerge.textSpan "A Heading 1",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Paragraph above the blockquote",
              Automerge.blockQuoteSpan [],
              Automerge.textSpan "Ticking away the moments that make up a dull day",
              Automerge.paragraphSpan [A.BlockQuoteType],
              Automerge.textSpan "You fritter and waste the hours in an offhand way",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Paragraph below the blockquote"
            ]

          expected =
            fromList $
              concat
                [ toList $ Pandoc.header 1 $ Pandoc.str "A Heading 1",
                  toList $ Pandoc.para $ Pandoc.str "Paragraph above the blockquote",
                  toList $
                    Pandoc.blockQuote $
                      fromList $
                        concat $
                          [ toList $ (Pandoc.plain $ str "Ticking away the moments that make up a dull day"),
                            toList $ (Pandoc.para $ str "You fritter and waste the hours in an offhand way")
                          ],
                  toList $ Pandoc.para $ Pandoc.str "Paragraph below the blockquote"
                ]

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles a heading and marks inside the blockquote" $ do
      let input =
            [ Automerge.heading1Span [],
              Automerge.textSpan "A Heading 1",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Paragraph above the blockquote",
              Automerge.blockQuoteSpan [],
              Automerge.heading2Span [A.BlockQuoteType],
              Automerge.textSpan "Time",
              Automerge.paragraphSpan [A.BlockQuoteType],
              Automerge.strongTextSpan "Ticking away",
              Automerge.textSpan " the moments that make up a dull day",
              Automerge.paragraphSpan [A.BlockQuoteType],
              Automerge.textSpan "You fritter and waste the hours in an offhand way",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Paragraph below the blockquote"
            ]

          expected =
            fromList $
              concat
                [ toList $ Pandoc.header 1 $ Pandoc.str "A Heading 1",
                  toList $ Pandoc.para $ Pandoc.str "Paragraph above the blockquote",
                  toList $
                    Pandoc.blockQuote $
                      fromList $
                        concat $
                          [ toList $ Pandoc.header 2 $ Pandoc.str "Time",
                            toList $
                              ( Pandoc.para $
                                  fromList $
                                    concat
                                      [ toList $ Pandoc.strong $ Pandoc.str "Ticking away",
                                        toList $ Pandoc.str " the moments that make up a dull day"
                                      ]
                              ),
                            toList $ (Pandoc.para $ str "You fritter and waste the hours in an offhand way")
                          ],
                  toList $ Pandoc.para $ Pandoc.str "Paragraph below the blockquote"
                ]

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected
  describe "HorizontalRule" $ do
    it "handles a horizontal rule between paragraphs" $ do
      let input =
            [ Automerge.heading1Span [],
              Automerge.textSpan "A Heading 1",
              Automerge.paragraphSpan [],
              Automerge.textSpan "A paragraph",
              Automerge.horizontalRuleSpan [],
              Automerge.paragraphSpan [],
              Automerge.textSpan "Another paragraph"
            ]

          expected =
            fromList $
              concat
                [ toList $ Pandoc.header 1 $ Pandoc.str "A Heading 1",
                  toList $ Pandoc.para $ Pandoc.str "A paragraph",
                  toList $ Pandoc.horizontalRule,
                  toList $ Pandoc.para $ Pandoc.str "Another paragraph"
                ]

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

  describe "Images" $ do
    it "handles an image inside a paragraph" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "Before image ",
              Automerge.imageSpan [A.ParagraphType] "image.png" Nothing (Just "alt"),
              Automerge.textSpan " after image"
            ]

          expected =
            fromList $
              toList $
                Pandoc.para $
                  Pandoc.str "Before image "
                    <> Pandoc.image "image.png" "" (Pandoc.str "alt")
                    <> Pandoc.str " after image"

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles an image with no alt text or title" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.imageSpan [A.ParagraphType] "image.png" Nothing Nothing
            ]

          expected =
            fromList $
              toList $
                Pandoc.para $ Pandoc.image "image.png" "" mempty

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles an image with title and alt text" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.imageSpan [A.ParagraphType] "image.png" (Just "Image title") (Just "alt")
            ]

          expected =
            fromList $
              toList $
                Pandoc.para $ Pandoc.image "image.png" "Image title" (Pandoc.str "alt")

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles an image with only a title" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.imageSpan [A.ParagraphType] "image.png" (Just "Image title") Nothing
            ]

          expected =
            fromList $
              toList $
                Pandoc.para $ Pandoc.image "image.png" "Image title" mempty

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "wraps an image in a Plain block when it appears inside a list item" $ do
      let input =
            [ Automerge.unorderedListItemSpan [],
              Automerge.imageSpan [A.UnorderedListItemType] "image.png" Nothing (Just "alt")
            ]

          expected =
            fromList $
              toList $
                Pandoc.bulletList
                  [Pandoc.plain $ Pandoc.image "image.png" "" (Pandoc.str "alt")]

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

  describe "Figures" $ do
    it "handles a figure with an image and no caption" $ do
      let input =
            [ Automerge.figureSpan [],
              Automerge.imageSpan [A.FigureType] "image.png" Nothing (Just "alt")
            ]

          expected =
            fromList $
              toList $
                Pandoc.figure
                  Pandoc.emptyCaption
                  (Pandoc.plain $ Pandoc.image "image.png" "" (Pandoc.str "alt"))

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "reads the text right under a caption as its plain text" $ do
      let input =
            [ Automerge.figureSpan [],
              Automerge.imageSpan [A.FigureType] "image.png" Nothing (Just "alt"),
              Automerge.captionSpan [A.FigureType],
              Automerge.textSpan "A caption"
            ]

          expected =
            fromList $
              toList $
                Pandoc.figure
                  (Pandoc.simpleCaption (Pandoc.plain $ Pandoc.str "A caption"))
                  (Pandoc.plain $ Pandoc.image "image.png" "" (Pandoc.str "alt"))

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles a figure with a block caption" $ do
      let input =
            [ Automerge.figureSpan [],
              Automerge.imageSpan [A.FigureType] "image.png" Nothing (Just "alt"),
              Automerge.captionSpan [A.FigureType],
              Automerge.paragraphSpan [A.FigureType, A.CaptionType],
              Automerge.textSpan "A caption paragraph"
            ]

          expected =
            fromList $
              toList $
                Pandoc.figure
                  (Pandoc.simpleCaption (Pandoc.para $ Pandoc.str "A caption paragraph"))
                  (Pandoc.plain $ Pandoc.image "image.png" "" (Pandoc.str "alt"))

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles a figure with a multi-paragraph block caption" $ do
      let input =
            [ Automerge.figureSpan [],
              Automerge.imageSpan [A.FigureType] "image.png" Nothing (Just "alt"),
              Automerge.captionSpan [A.FigureType],
              Automerge.paragraphSpan [A.FigureType, A.CaptionType],
              Automerge.textSpan "First caption paragraph",
              Automerge.paragraphSpan [A.FigureType, A.CaptionType],
              Automerge.textSpan "Second caption paragraph"
            ]

          expected =
            fromList $
              toList $
                Pandoc.figure
                  ( Pandoc.simpleCaption $
                      Pandoc.para (Pandoc.str "First caption paragraph")
                        <> Pandoc.para (Pandoc.str "Second caption paragraph")
                  )
                  (Pandoc.plain $ Pandoc.image "image.png" "" (Pandoc.str "alt"))

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles a figure with a caption of plain text followed by a paragraph" $ do
      let input =
            [ Automerge.figureSpan [],
              Automerge.imageSpan [A.FigureType] "image.png" Nothing (Just "alt"),
              Automerge.captionSpan [A.FigureType],
              Automerge.textSpan "Plain text",
              Automerge.paragraphSpan [A.FigureType, A.CaptionType],
              Automerge.textSpan "A paragraph"
            ]

          expected =
            fromList $
              toList $
                Pandoc.figure
                  ( Pandoc.simpleCaption $
                      Pandoc.plain (Pandoc.str "Plain text")
                        <> Pandoc.para (Pandoc.str "A paragraph")
                  )
                  (Pandoc.plain $ Pandoc.image "image.png" "" (Pandoc.str "alt"))

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles a figure with caption text and a short caption" $ do
      let input =
            [ Automerge.figureSpan [],
              Automerge.imageSpan [A.FigureType] "image.png" Nothing (Just "alt"),
              Automerge.captionSpan [A.FigureType],
              Automerge.textSpan "Caption text",
              Automerge.shortCaptionSpan [A.FigureType, A.CaptionType],
              Automerge.textSpan "Short"
            ]

          expected =
            fromList $
              toList $
                Pandoc.figure
                  (Pandoc.caption (Just $ Pandoc.toList $ Pandoc.str "Short") (Pandoc.plain $ Pandoc.str "Caption text"))
                  (Pandoc.plain $ Pandoc.image "image.png" "" (Pandoc.str "alt"))

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

  describe "Notes" $ do
    it "converts a note reference and its content into a Pandoc note" $ do
      let noteId = "1"
          input =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "A paragraph ",
              Automerge.noteRefSpan [A.ParagraphType] noteId,
              Automerge.paragraphSpan [],
              Automerge.textSpan "Another paragraph",
              Automerge.noteContentSpan [] noteId,
              Automerge.textSpan "This is a note"
            ]

          expected =
            fromList $
              concat
                [ toList $
                    Pandoc.para $
                      fromList $
                        concat $
                          [ toList $ Pandoc.str "A paragraph ",
                            toList $
                              Pandoc.note $
                                fromList $
                                  concat $
                                    [ toList $
                                        (Pandoc.plain $ Pandoc.str "This is a note")
                                    ]
                          ],
                  toList $
                    Pandoc.para $
                      Pandoc.str "Another paragraph"
                ]
      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles consecutive notes at the end of a paragraph" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "A paragraph ",
              Automerge.noteRefSpan [A.ParagraphType] "1",
              Automerge.noteRefSpan [A.ParagraphType] "2",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Another paragraph",
              Automerge.noteContentSpan [] "1",
              Automerge.textSpan "Note 1 content",
              Automerge.noteContentSpan [] "2",
              Automerge.textSpan "Note 2 content"
            ]

          expected =
            fromList $
              concat
                [ toList $
                    Pandoc.para $
                      fromList $
                        concat $
                          [ toList $ Pandoc.str "A paragraph ",
                            toList $
                              Pandoc.note $
                                fromList $
                                  concat $
                                    [ toList $
                                        (Pandoc.plain $ Pandoc.str "Note 1 content")
                                    ],
                            toList $
                              Pandoc.note $
                                fromList $
                                  concat $
                                    [ toList $
                                        (Pandoc.plain $ Pandoc.str "Note 2 content")
                                    ]
                          ],
                  toList $
                    Pandoc.para $
                      Pandoc.str "Another paragraph"
                ]
      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles notes between other text" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "A paragraph ",
              Automerge.noteRefSpan [A.ParagraphType] "1",
              Automerge.textSpan " ",
              Automerge.noteRefSpan [A.ParagraphType] "2",
              Automerge.textSpan " continuing after the note.",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Another paragraph",
              Automerge.noteContentSpan [] "1",
              Automerge.textSpan "Note 1 content",
              Automerge.noteContentSpan [] "2",
              Automerge.textSpan "Note 2 content"
            ]

          expected =
            fromList $
              concat
                [ toList $
                    Pandoc.para $
                      fromList $
                        concat $
                          [ toList $ Pandoc.str "A paragraph ",
                            toList $
                              Pandoc.note $
                                fromList $
                                  concat $
                                    [ toList $
                                        (Pandoc.plain $ Pandoc.str "Note 1 content")
                                    ],
                            toList $ Pandoc.str " ",
                            toList $
                              Pandoc.note $
                                fromList $
                                  concat $
                                    [ toList $
                                        (Pandoc.plain $ Pandoc.str "Note 2 content")
                                    ],
                            toList $ Pandoc.str " continuing after the note."
                          ],
                  toList $
                    Pandoc.para $
                      Pandoc.str "Another paragraph"
                ]
      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "handles multi-block note content" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "A paragraph ",
              Automerge.noteRefSpan [A.ParagraphType] "1",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Another paragraph",
              Automerge.noteContentSpan [] "1",
              Automerge.paragraphSpan [A.NoteContentType],
              Automerge.textSpan "Note content paragraph 1",
              Automerge.paragraphSpan [A.NoteContentType],
              Automerge.textSpan "Note content paragraph 2"
            ]

          expected =
            fromList $
              concat
                [ toList $
                    Pandoc.para $
                      fromList $
                        concat $
                          [ toList $ Pandoc.str "A paragraph ",
                            toList $
                              Pandoc.note $
                                fromList $
                                  concat $
                                    [ toList $
                                        (Pandoc.para $ Pandoc.str "Note content paragraph 1"),
                                      toList $
                                        (Pandoc.para $ Pandoc.str "Note content paragraph 2")
                                    ]
                          ],
                  toList $
                    Pandoc.para $
                      Pandoc.str "Another paragraph"
                ]
      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "ignores a note reference without content" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "A paragraph ",
              Automerge.noteRefSpan [A.ParagraphType] "1",
              Automerge.noteRefSpan [A.ParagraphType] "2",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Another paragraph",
              Automerge.noteContentSpan [] "1",
              Automerge.textSpan "Note 1 content"
            ]

          expected =
            fromList $
              concat
                [ toList $
                    Pandoc.para $
                      fromList $
                        concat $
                          [ toList $ Pandoc.str "A paragraph ",
                            toList $
                              Pandoc.note $
                                fromList $
                                  concat $
                                    [ toList $
                                        (Pandoc.plain $ Pandoc.str "Note 1 content")
                                    ]
                          ],
                  toList $
                    Pandoc.para $
                      Pandoc.str "Another paragraph"
                ]
      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "ingores note content without a corresponding reference" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "A paragraph ",
              Automerge.noteRefSpan [A.ParagraphType] "1",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Another paragraph",
              Automerge.noteContentSpan [] "1",
              Automerge.textSpan "Note 1 content",
              Automerge.noteContentSpan [] "2",
              Automerge.textSpan "Note 2 content"
            ]

          expected =
            fromList $
              concat
                [ toList $
                    Pandoc.para $
                      fromList $
                        concat $
                          [ toList $ Pandoc.str "A paragraph ",
                            toList $
                              Pandoc.note $
                                fromList $
                                  concat $
                                    [ toList $
                                        (Pandoc.plain $ Pandoc.str "Note 1 content")
                                    ]
                          ],
                  toList $
                    Pandoc.para $
                      Pandoc.str "Another paragraph"
                ]
      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected
  describe "Raw blocks" $ do
    it "reads a raw block with its format and the text after it" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "Before",
              Automerge.rawBlockSpan [] "html",
              Automerge.textSpan "<details>\n<summary>More</summary>\n</details>",
              Automerge.paragraphSpan [],
              Automerge.textSpan "After"
            ]

          expected =
            Pandoc.para (Pandoc.str "Before")
              <> Pandoc.rawBlock "html" "<details>\n<summary>More</summary>\n</details>"
              <> Pandoc.para (Pandoc.str "After")

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "reads a raw block in a list item" $ do
      let input =
            [ Automerge.unorderedListItemSpan [],
              Automerge.paragraphSpan [A.UnorderedListItemType],
              Automerge.textSpan "Item",
              Automerge.rawBlockSpan [A.UnorderedListItemType] "tex",
              Automerge.textSpan "\\newpage"
            ]

          expected = Pandoc.bulletList [Pandoc.para (Pandoc.str "Item") <> Pandoc.rawBlock "tex" "\\newpage"]

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

    it "reads a raw block without text as an empty raw block" $ do
      let input = [Automerge.rawBlockSpan [] "html"]

          expected = Pandoc.rawBlock "html" ""

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` Pandoc.doc expected

  describe "Attributes" $ do
    it "reads a heading's attributes" $ do
      let input =
            [ Automerge.headingSpanWithPandocAttributes [] 2 (A.PandocAttributes "setup" ["unnumbered"] [("lang", "en")]),
              Automerge.textSpan "Setup"
            ]

      assertReads input $ Pandoc.doc $ Pandoc.headerWith ("setup", ["unnumbered"], [("lang", "en")]) 2 (Pandoc.str "Setup")

    it "reads a code block's language as its first class, before the other classes" $ do
      let input =
            [ Automerge.codeBlockSpanWithPandocAttributes [] (Just "haskell") (A.PandocAttributes "example" ["numberLines"] [("startFrom", "10")]),
              Automerge.textSpan "main = pure ()"
            ]

      assertReads input $ Pandoc.doc $ Pandoc.codeBlockWith ("example", ["haskell", "numberLines"], [("startFrom", "10")]) "main = pure ()"

    it "reads the attributes of a code block without a language" $ do
      let input =
            [ Automerge.codeBlockSpanWithPandocAttributes [] Nothing (A.PandocAttributes "example" [] []),
              Automerge.textSpan "x"
            ]

      assertReads input $ Pandoc.doc $ Pandoc.codeBlockWith ("example", [], []) "x"

    it "reads a figure's attributes and its image's" $ do
      let input =
            [ Automerge.figureSpanWithPandocAttributes [] (A.PandocAttributes "fig-cat" ["wide"] []),
              Automerge.imageSpanWithPandocAttributes [A.FigureType] "cat.png" Nothing (Just "A cat") (A.PandocAttributes "" ["photo"] [("width", "50%")])
            ]

      assertReads input $
        Pandoc.doc $
          Pandoc.figureWith
            ("fig-cat", ["wide"], [])
            Pandoc.emptyCaption
            (Pandoc.plain $ Pandoc.imageWith ("", ["photo"], [("width", "50%")]) "cat.png" "" (Pandoc.str "A cat"))

    it "reads an image's attributes" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.imageSpanWithPandocAttributes [A.ParagraphType] "logo.png" Nothing Nothing (A.PandocAttributes "logo" [] [("height", "2em")])
            ]

      assertReads input $ Pandoc.doc $ Pandoc.para $ Pandoc.imageWith ("logo", [], [("height", "2em")]) "logo.png" "" mempty

    it "reads a link's attributes from its mark" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.textSpanWithMarks "Example" [A.LinkMark $ A.Link "https://example.com" "" (A.PandocAttributes "" ["external"] [("rel", "noopener")])]
            ]

      assertReads input $ Pandoc.doc $ Pandoc.para $ Pandoc.linkWith ("", ["external"], [("rel", "noopener")]) "https://example.com" "" (Pandoc.str "Example")

    it "reads inline code's attributes from its mark" $ do
      let input =
            [ Automerge.paragraphSpan [],
              Automerge.textSpanWithMarks "main" [A.Code (A.PandocAttributes "" ["haskell"] [])]
            ]

      assertReads input $ Pandoc.doc $ Pandoc.para $ Pandoc.codeWith ("", ["haskell"], []) "main"

  describe "Metadata" $ do
    it "reads the metadata from the block at the start" $ do
      let input =
            [ Automerge.metaSpan "{\"title\":{\"t\":\"MetaInlines\",\"c\":[{\"t\":\"Str\",\"c\":\"Café\"}]}}",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Text."
            ]

          expected = Pandoc.setTitle (Pandoc.str "Café") $ Pandoc.doc $ Pandoc.para $ Pandoc.str "Text."

      result <- runIO $ toPandoc input
      case result of
        Left err -> expectationFailure ("toPandoc failed: " <> show err)
        Right actual -> actual `shouldBe` expected

  describe "Malformed spans" $ do
    it "fails with a parse error for more than one metadata node" $ do
      let input =
            [ Automerge.metaSpan "{}",
              Automerge.metaSpan "{}"
            ]

      result <- runIO $ toPandoc input
      case result of
        Left (PandocParseError message) -> message `shouldBe` "Error in mapping: found more than one metadata node"
        Left err -> expectationFailure ("Expected a parse error, got: " <> show err)
        Right actual -> expectationFailure ("Expected a parse error, got: " <> show actual)

    it "fails with a parse error for metadata it can't decode" $ do
      let input = [Automerge.metaSpan "not JSON"]

      result <- runIO $ toPandoc input
      case result of
        Left (PandocParseError message) -> message `shouldSatisfy` T.isPrefixOf "Error in mapping: could not decode the metadata: "
        Left err -> expectationFailure ("Expected a parse error, got: " <> show err)
        Right actual -> expectationFailure ("Expected a parse error, got: " <> show actual)

    it "fails with a parse error for a caption outside a figure" $ do
      let input =
            [ Automerge.captionSpan [],
              Automerge.textSpan "A caption"
            ]

      result <- runIO $ toPandoc input
      case result of
        Left (PandocParseError message) -> message `shouldBe` "Error in mapping: found orphan caption node"
        Left err -> expectationFailure ("Expected a parse error, got: " <> show err)
        Right actual -> expectationFailure ("Expected a parse error, got: " <> show actual)

assertReads :: [A.Span] -> Pandoc.Pandoc -> IO ()
assertReads input expected = do
  result <- runIO $ toPandoc input
  case result of
    Left err -> expectationFailure ("toPandoc failed: " <> show err)
    Right actual -> actual `shouldBe` expected
