{-# LANGUAGE MultilineStrings #-}
{-# LANGUAGE OverloadedStrings #-}

module PandocWriterTest (tests) where

import Automerge as A (BlockType (..), Link (..), Mark (..), PandocAttributes (..), parseAutomergeSpansText)
import qualified Automerge as Automerge (Span)
import AutomergeTestUtils as Automerge (blockQuoteSpan, captionSpan, codeBlockSpanWithPandocAttributes, emphasisTextSpan, figureSpan, figureSpanWithPandocAttributes, heading1Span, headingSpanWithPandocAttributes, horizontalRuleSpan, imageSpan, imageSpanWithPandocAttributes, linkTextSpan, metaSpan, noteContentSpan, noteRefSpan, orderedListItemSpan, paragraphSpan, rawBlockSpan, shortCaptionSpan, strongTextSpan, textSpan, textSpanWithMarks, unorderedListItemSpan)
import Data.Aeson (Value, eitherDecodeStrictText)
import PandocWriter (writeAutomerge)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hspec (testSpec)
import Text.Pandoc (def)
import Text.Pandoc.Builder as Pandoc (Block (BulletList, Div, LineBlock, OrderedList, Para, Plain), Inline (Math, Str, Strikeout, Strong), ListNumberDelim (DefaultDelim), ListNumberStyle (DefaultStyle), MathType (InlineMath), Pandoc, blockQuote, bulletList, caption, code, codeBlockWith, codeWith, divWith, doc, doubleQuoted, emph, emptyCaption, figure, figureWith, fromList, header, headerWith, horizontalRule, image, imageWith, lineBlock, link, linkWith, math, note, orderedList, orderedListWith, para, plain, rawBlock, setTitle, simpleCaption, singleQuoted, str, strikeout, strong)
import Text.Pandoc.Class (getLog, runPure)
import Text.Pandoc.Logging (LogMessage (BlockNotRendered, InlineNotRendered))

tests :: IO TestTree
tests = do
  hspecTests <- testSpec "hspec" spec
  return $ testGroup "Writer" [hspecTests]

spec :: Spec
spec = do
  it "writes a document with a heading and paragraphs" $ do
    let input =
          Pandoc.doc $
            Pandoc.header 1 (Pandoc.str "A Heading 1")
              <> Pandoc.para (Pandoc.str "A paragraph")
              <> Pandoc.para (Pandoc.str "Another paragraph")

        expected =
          [ Automerge.heading1Span [],
            Automerge.textSpan "A Heading 1",
            Automerge.paragraphSpan [],
            Automerge.textSpan "A paragraph",
            Automerge.paragraphSpan [],
            Automerge.textSpan "Another paragraph"
          ]

    assertWritesSpans input expected

  describe "Plain" $ do
    it "writes a Plain that follows another block of its container as a paragraph" $ do
      let input =
            Pandoc.doc $
              Pandoc.bulletList
                [ Pandoc.plain (Pandoc.str "a")
                    <> Pandoc.bulletList [Pandoc.plain (Pandoc.str "b")]
                    <> Pandoc.plain (Pandoc.str "c")
                ]

          expected =
            [ Automerge.unorderedListItemSpan [],
              Automerge.textSpan "a",
              Automerge.unorderedListItemSpan [A.UnorderedListItemType],
              Automerge.textSpan "b",
              Automerge.paragraphSpan [A.UnorderedListItemType],
              Automerge.textSpan "c"
            ]

      assertWritesSpans input expected

    it "writes a top-level Plain as a paragraph" $ do
      let input = Pandoc.doc $ Pandoc.plain (Pandoc.str "x") <> Pandoc.para (Pandoc.str "y")

          expected =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "x",
              Automerge.paragraphSpan [],
              Automerge.textSpan "y"
            ]

      assertWritesSpans input expected

  describe "Marks" $ do
    it "writes interleaved marks as separate text spans" $ do
      let input =
            Pandoc.doc $
              Pandoc.para $
                Pandoc.str "Before "
                  <> Pandoc.strong (Pandoc.str "bold")
                  <> Pandoc.str " mid "
                  <> Pandoc.emph (Pandoc.str "emph")
                  <> Pandoc.str " after"

          expected =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "Before ",
              Automerge.strongTextSpan "bold",
              Automerge.textSpan " mid ",
              Automerge.emphasisTextSpan "emph",
              Automerge.textSpan " after"
            ]

      assertWritesSpans input expected

    it "writes adjacent text with the same marks as one text span" $ do
      let input = Pandoc.doc $ Pandoc.fromList [Pandoc.Para [Pandoc.Strong [Pandoc.Str "a"], Pandoc.Strong [Pandoc.Str "b"]]]

          expected =
            [ Automerge.paragraphSpan [],
              Automerge.strongTextSpan "ab"
            ]

      assertWritesSpans input expected

    it "writes a link with non-ASCII text in its title" $ do
      let input = Pandoc.doc $ Pandoc.para $ Pandoc.link "https://example.com" "Le café" (Pandoc.str "Un café")

          expected =
            [ Automerge.paragraphSpan [],
              Automerge.linkTextSpan "Un café" "https://example.com" "Le café"
            ]

      assertWritesSpans input expected

  describe "Lists" $ do
    it "writes an unordered list with text items" $ do
      let input =
            Pandoc.doc $
              Pandoc.bulletList
                [ Pandoc.plain (Pandoc.str "Item 1"),
                  Pandoc.plain (Pandoc.str "Item 2")
                ]

          expected =
            [ Automerge.unorderedListItemSpan [],
              Automerge.textSpan "Item 1",
              Automerge.unorderedListItemSpan [],
              Automerge.textSpan "Item 2"
            ]

      assertWritesSpans input expected

    it "writes a nested ordered list with the correct parent chain" $ do
      let input =
            Pandoc.doc $
              Pandoc.orderedList
                [ Pandoc.plain (Pandoc.str "Outer 1")
                    <> Pandoc.orderedList [Pandoc.plain (Pandoc.str "Inner 1.1")]
                ]

          expected =
            [ Automerge.orderedListItemSpan [],
              Automerge.textSpan "Outer 1",
              Automerge.orderedListItemSpan [A.OrderedListItemType],
              Automerge.textSpan "Inner 1.1"
            ]

      assertWritesSpans input expected

    it "leaves out and reports an ordered list that doesn't start at 1" $ do
      let input = Pandoc.doc $ Pandoc.orderedListWith (3, Pandoc.DefaultStyle, Pandoc.DefaultDelim) [Pandoc.plain (Pandoc.str "Third")]

          reported = [BlockNotRendered (Pandoc.OrderedList (3, Pandoc.DefaultStyle, Pandoc.DefaultDelim) [[Pandoc.Plain [Pandoc.Str "Third"]]])]

      assertWritesSpansAndReports input [] reported

    it "leaves out and reports a list that directly follows a list of the same kind" $ do
      let input =
            Pandoc.doc $
              Pandoc.bulletList [Pandoc.plain (Pandoc.str "One")]
                <> Pandoc.bulletList [Pandoc.plain (Pandoc.str "Two")]
                <> Pandoc.orderedList [Pandoc.plain (Pandoc.str "Three")]

          expected =
            [ Automerge.unorderedListItemSpan [],
              Automerge.textSpan "One",
              Automerge.orderedListItemSpan [],
              Automerge.textSpan "Three"
            ]

          reported = [BlockNotRendered (Pandoc.BulletList [[Pandoc.Plain [Pandoc.Str "Two"]]])]

      assertWritesSpansAndReports input expected reported

  describe "Raw blocks" $ do
    it "writes a raw block with its format, followed by its text" $ do
      let input =
            Pandoc.doc $
              Pandoc.para (Pandoc.str "Before")
                <> Pandoc.rawBlock "html" "<details>\n<summary>More</summary>\n</details>"
                <> Pandoc.para (Pandoc.str "After")

          expected =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "Before",
              Automerge.rawBlockSpan [] "html",
              Automerge.textSpan "<details>\n<summary>More</summary>\n</details>",
              Automerge.paragraphSpan [],
              Automerge.textSpan "After"
            ]

      assertWritesSpans input expected

    it "writes a raw block in a list item with the item as its parent" $ do
      let input =
            Pandoc.doc $
              Pandoc.bulletList
                [Pandoc.para (Pandoc.str "Item") <> Pandoc.rawBlock "tex" "\\newpage"]

          expected =
            [ Automerge.unorderedListItemSpan [],
              Automerge.paragraphSpan [A.UnorderedListItemType],
              Automerge.textSpan "Item",
              Automerge.rawBlockSpan [A.UnorderedListItemType] "tex",
              Automerge.textSpan "\\newpage"
            ]

      assertWritesSpans input expected

  describe "Content the spans can't hold" $ do
    it "leaves out and reports blocks" $ do
      let input =
            Pandoc.doc $
              Pandoc.para (Pandoc.str "Before")
                <> Pandoc.lineBlock [Pandoc.str "A line"]
                <> Pandoc.para (Pandoc.str "After")

          expected =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "Before",
              Automerge.paragraphSpan [],
              Automerge.textSpan "After"
            ]

          reported = [BlockNotRendered (Pandoc.LineBlock [[Pandoc.Str "A line"]])]

      assertWritesSpansAndReports input expected reported

    it "leaves out and reports a div" $ do
      let input = Pandoc.doc $ Pandoc.divWith ("", ["warning"], []) (Pandoc.para (Pandoc.str "Inside"))

          reported = [BlockNotRendered (Pandoc.Div ("", ["warning"], []) [Pandoc.Para [Pandoc.Str "Inside"]])]

      assertWritesSpansAndReports input [] reported

    it "leaves out and reports inlines" $ do
      let input =
            Pandoc.doc $
              Pandoc.para $
                Pandoc.str "Some "
                  <> Pandoc.strikeout (Pandoc.str "struck")
                  <> Pandoc.str " text and "
                  <> Pandoc.math "x^2"

          expected =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "Some  text and "
            ]

          reported =
            [ InlineNotRendered (Pandoc.Strikeout [Pandoc.Str "struck"]),
              InlineNotRendered (Pandoc.Math Pandoc.InlineMath "x^2")
            ]

      assertWritesSpansAndReports input expected reported

  describe "Quotes" $ do
    it "writes quoted text with its quotation marks" $ do
      let input =
            Pandoc.doc $
              Pandoc.para $
                Pandoc.str "Say "
                  <> Pandoc.doubleQuoted (Pandoc.str "hi")
                  <> Pandoc.str " and "
                  <> Pandoc.singleQuoted (Pandoc.str "bye")

          expected =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "Say \8220hi\8221 and \8216bye\8217"
            ]

      assertWritesSpans input expected

  describe "BlockQuote" $ do
    it "writes a blockquote with nested paragraphs" $ do
      let input =
            Pandoc.doc $
              Pandoc.blockQuote $
                Pandoc.para (Pandoc.str "First quoted paragraph")
                  <> Pandoc.para (Pandoc.str "Second quoted paragraph")

          expected =
            [ Automerge.blockQuoteSpan [],
              Automerge.paragraphSpan [A.BlockQuoteType],
              Automerge.textSpan "First quoted paragraph",
              Automerge.paragraphSpan [A.BlockQuoteType],
              Automerge.textSpan "Second quoted paragraph"
            ]

      assertWritesSpans input expected

    it "writes a blockquote in a list item with the item as its parent" $ do
      let input =
            Pandoc.doc $
              Pandoc.bulletList
                [Pandoc.para (Pandoc.str "Item") <> Pandoc.blockQuote (Pandoc.para (Pandoc.str "Quoted"))]

          expected =
            [ Automerge.unorderedListItemSpan [],
              Automerge.paragraphSpan [A.UnorderedListItemType],
              Automerge.textSpan "Item",
              Automerge.blockQuoteSpan [A.UnorderedListItemType],
              Automerge.paragraphSpan [A.UnorderedListItemType, A.BlockQuoteType],
              Automerge.textSpan "Quoted"
            ]

      assertWritesSpans input expected

  describe "HorizontalRule" $ do
    it "writes a horizontal rule between paragraphs" $ do
      let input =
            Pandoc.doc $
              Pandoc.para (Pandoc.str "Above")
                <> Pandoc.horizontalRule
                <> Pandoc.para (Pandoc.str "Below")

          expected =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "Above",
              Automerge.horizontalRuleSpan [],
              Automerge.paragraphSpan [],
              Automerge.textSpan "Below"
            ]

      assertWritesSpans input expected

  describe "Notes" $ do
    it "appends single-block note content after the main spans" $ do
      let input =
            Pandoc.doc $
              Pandoc.para $
                Pandoc.str "Before "
                  <> Pandoc.note (Pandoc.plain (Pandoc.str "The note text"))

          expected =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "Before ",
              Automerge.noteRefSpan [A.ParagraphType] "1",
              Automerge.noteContentSpan [] "1",
              Automerge.textSpan "The note text"
            ]

      assertWritesSpans input expected

    it "writes a note with multi-block content" $ do
      let input =
            Pandoc.doc $
              Pandoc.para $
                Pandoc.note (Pandoc.para (Pandoc.str "Para 1") <> Pandoc.para (Pandoc.str "Para 2"))

          expected =
            [ Automerge.paragraphSpan [],
              Automerge.noteRefSpan [A.ParagraphType] "1",
              Automerge.noteContentSpan [] "1",
              Automerge.paragraphSpan [A.NoteContentType],
              Automerge.textSpan "Para 1",
              Automerge.paragraphSpan [A.NoteContentType],
              Automerge.textSpan "Para 2"
            ]

      assertWritesSpans input expected

  describe "Images" $ do
    it "writes an image with title and alt text inside a paragraph" $ do
      let input =
            Pandoc.doc $
              Pandoc.para $
                Pandoc.str "Before "
                  <> Pandoc.image "image.png" "Image title" (Pandoc.str "alt")

          expected =
            [ Automerge.paragraphSpan [],
              Automerge.textSpan "Before ",
              Automerge.imageSpan [A.ParagraphType] "image.png" (Just "Image title") (Just "alt")
            ]

      assertWritesSpans input expected

    it "writes formatted alt text as plain text" $ do
      let input =
            Pandoc.doc $
              Pandoc.para $
                Pandoc.image "image.png" "" (Pandoc.str "An " <> Pandoc.emph (Pandoc.str "important") <> Pandoc.str " image")

          expected =
            [ Automerge.paragraphSpan [],
              Automerge.imageSpan [A.ParagraphType] "image.png" Nothing (Just "An important image")
            ]

      assertWritesSpans input expected

  describe "Figures" $ do
    it "writes a figure with no caption" $ do
      let input =
            Pandoc.doc $
              Pandoc.figure
                Pandoc.emptyCaption
                (Pandoc.plain $ Pandoc.image "image.png" "" (Pandoc.str "alt"))

          expected =
            [ Automerge.figureSpan [],
              Automerge.imageSpan [A.FigureType] "image.png" Nothing (Just "alt")
            ]

      assertWritesSpans input expected

    it "emits figure blocks before the caption" $ do
      let input =
            Pandoc.doc $
              Pandoc.figure
                (Pandoc.simpleCaption (Pandoc.para (Pandoc.str "Caption text")))
                (Pandoc.plain $ Pandoc.image "image.png" "" (Pandoc.str "alt"))

          expected =
            [ Automerge.figureSpan [],
              Automerge.imageSpan [A.FigureType] "image.png" Nothing (Just "alt"),
              Automerge.captionSpan [A.FigureType],
              Automerge.paragraphSpan [A.FigureType, A.CaptionType],
              Automerge.textSpan "Caption text"
            ]

      assertWritesSpans input expected

    it "writes a caption's plain text right under the caption" $ do
      let input =
            Pandoc.doc $
              Pandoc.figure
                (Pandoc.simpleCaption (Pandoc.plain (Pandoc.str "Caption text")))
                (Pandoc.plain $ Pandoc.image "image.png" "" (Pandoc.str "alt"))

          expected =
            [ Automerge.figureSpan [],
              Automerge.imageSpan [A.FigureType] "image.png" Nothing (Just "alt"),
              Automerge.captionSpan [A.FigureType],
              Automerge.textSpan "Caption text"
            ]

      assertWritesSpans input expected

    it "writes a short caption after the caption's blocks" $ do
      let input =
            Pandoc.doc $
              Pandoc.figure
                (Pandoc.caption (Just [Pandoc.Str "Short"]) (Pandoc.plain (Pandoc.str "Caption text")))
                (Pandoc.plain $ Pandoc.image "image.png" "" (Pandoc.str "alt"))

          expected =
            [ Automerge.figureSpan [],
              Automerge.imageSpan [A.FigureType] "image.png" Nothing (Just "alt"),
              Automerge.captionSpan [A.FigureType],
              Automerge.textSpan "Caption text",
              Automerge.shortCaptionSpan [A.FigureType, A.CaptionType],
              Automerge.textSpan "Short"
            ]

      assertWritesSpans input expected

  describe "Attributes" $ do
    it "writes a heading's attributes" $ do
      let input = Pandoc.doc $ Pandoc.headerWith ("setup", ["unnumbered"], [("lang", "en")]) 2 (Pandoc.str "Setup")

          expected =
            [ Automerge.headingSpanWithPandocAttributes [] 2 (A.PandocAttributes "setup" ["unnumbered"] [("lang", "en")]),
              Automerge.textSpan "Setup"
            ]

      assertWritesSpans input expected

    it "writes a code block's first class as its language and the other attributes next to it" $ do
      let input = Pandoc.doc $ Pandoc.codeBlockWith ("example", ["haskell", "numberLines"], [("startFrom", "10")]) "main = pure ()"

          expected =
            [ Automerge.codeBlockSpanWithPandocAttributes [] (Just "haskell") (A.PandocAttributes "example" ["numberLines"] [("startFrom", "10")]),
              Automerge.textSpan "main = pure ()"
            ]

      assertWritesSpans input expected

    it "writes the attributes of a code block without classes" $ do
      let input = Pandoc.doc $ Pandoc.codeBlockWith ("example", [], []) "x"

          expected =
            [ Automerge.codeBlockSpanWithPandocAttributes [] Nothing (A.PandocAttributes "example" [] []),
              Automerge.textSpan "x"
            ]

      assertWritesSpans input expected

    it "writes a figure's attributes and its image's" $ do
      let input =
            Pandoc.doc $
              Pandoc.figureWith
                ("fig-cat", ["wide"], [])
                Pandoc.emptyCaption
                (Pandoc.plain $ Pandoc.imageWith ("", ["photo"], [("width", "50%")]) "cat.png" "" (Pandoc.str "A cat"))

          expected =
            [ Automerge.figureSpanWithPandocAttributes [] (A.PandocAttributes "fig-cat" ["wide"] []),
              Automerge.imageSpanWithPandocAttributes [A.FigureType] "cat.png" Nothing (Just "A cat") (A.PandocAttributes "" ["photo"] [("width", "50%")])
            ]

      assertWritesSpans input expected

    it "writes an image's attributes" $ do
      let input = Pandoc.doc $ Pandoc.para $ Pandoc.imageWith ("logo", [], [("height", "2em")]) "logo.png" "" mempty

          expected =
            [ Automerge.paragraphSpan [],
              Automerge.imageSpanWithPandocAttributes [A.ParagraphType] "logo.png" Nothing Nothing (A.PandocAttributes "logo" [] [("height", "2em")])
            ]

      assertWritesSpans input expected

    it "writes a link's attributes in its mark" $ do
      let input = Pandoc.doc $ Pandoc.para $ Pandoc.linkWith ("", ["external"], [("rel", "noopener")]) "https://example.com" "" (Pandoc.str "Example")

          expected =
            [ Automerge.paragraphSpan [],
              Automerge.textSpanWithMarks "Example" [A.LinkMark $ A.Link "https://example.com" "" (A.PandocAttributes "" ["external"] [("rel", "noopener")])]
            ]

      assertWritesSpans input expected

    it "writes inline code's attributes in its mark" $ do
      let input = Pandoc.doc $ Pandoc.para $ Pandoc.codeWith ("", ["haskell"], []) "main"

          expected =
            [ Automerge.paragraphSpan [],
              Automerge.textSpanWithMarks "main" [A.Code (A.PandocAttributes "" ["haskell"] [])]
            ]

      assertWritesSpans input expected

    it "leaves out empty attributes, and writes inline code's attributes as JSON in place of true" $ do
      let input =
            Pandoc.doc $
              Pandoc.header 1 (Pandoc.str "A")
                <> Pandoc.headerWith ("b", [], []) 1 (Pandoc.str "B")
                <> Pandoc.para (Pandoc.code "x" <> Pandoc.codeWith ("", ["haskell"], []) "y")

          expected =
            """
            [
              {"type": "block", "value": {"isEmbed": false, "parents": [], "type": "heading", "attrs": {"level": 1}}},
              {"type": "text", "value": "A"},
              {"type": "block", "value": {"isEmbed": false, "parents": [], "type": "heading", "attrs": {"level": 1, "id": "b"}}},
              {"type": "text", "value": "B"},
              {"type": "block", "value": {"isEmbed": false, "parents": [], "type": "paragraph", "attrs": {}}},
              {"type": "text", "value": "x", "marks": {"code": true}},
              {"type": "text", "value": "y", "marks": {"code": "{\\"classes\\":[\\"haskell\\"]}"}}
            ]
            """

      case runPure (writeAutomerge def input) of
        Left err -> expectationFailure ("writeAutomerge failed: " <> show err)
        Right jsonText -> (eitherDecodeStrictText jsonText :: Either String Value) `shouldBe` eitherDecodeStrictText expected

  describe "Metadata" $ do
    it "writes the metadata as a block before the document's blocks" $ do
      let input = Pandoc.setTitle (Pandoc.str "Café") $ Pandoc.doc $ Pandoc.para (Pandoc.str "Text.")

          expected =
            [ Automerge.metaSpan "{\"title\":{\"t\":\"MetaInlines\",\"c\":[{\"t\":\"Str\",\"c\":\"Café\"}]}}",
              Automerge.paragraphSpan [],
              Automerge.textSpan "Text."
            ]

      assertWritesSpans input expected

assertWritesSpans :: Pandoc.Pandoc -> [Automerge.Span] -> IO ()
assertWritesSpans input expected = assertWritesSpansAndReports input expected []

assertWritesSpansAndReports :: Pandoc.Pandoc -> [Automerge.Span] -> [LogMessage] -> IO ()
assertWritesSpansAndReports input expectedSpans expectedLog =
  case runPure writeWithLog of
    Left err -> expectationFailure ("writeAutomerge failed: " <> show err)
    Right (jsonText, logMessages) -> case parseAutomergeSpansText jsonText of
      Left parseErr -> expectationFailure ("parseAutomergeSpansText failed: " <> parseErr)
      Right actualSpans -> (actualSpans, logMessages) `shouldBe` (expectedSpans, expectedLog)
  where
    writeWithLog = do
      jsonText <- writeAutomerge def input
      logMessages <- getLog
      pure (jsonText, logMessages)
