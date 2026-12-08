{-# LANGUAGE OverloadedStrings #-}

module MarkdownSpec (tests) where

import Data.Char (isControl)
import Data.List (isInfixOf, isSuffixOf)
import Data.Maybe (fromMaybe, listToMaybe)
import Hutian.Markdown
import qualified Data.Text as Text
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)
import TestSupport (stripAnsi)

tests :: TestTree
tests =
  testGroup
    "markdown"
    [ unitTests
    , propertyTests
    ]

unitTests :: TestTree
unitTests =
  testGroup
    "unit"
    [ testCase "headings are highlighted without changing the text" $ do
        let rendered = renderAll "# Heading\n"
        assertBool "expected ANSI heading style" ("\ESC[1;38;2;137;180;250m" `isInfixOf` rendered)
        stripAnsi rendered @?= "# Heading\n"
    , testCase "complete rendering flushes the final block" $ do
        let source = "```haskell\nmain = putStrLn \"hi\"\n```\n"
            rendered = renderMarkdownComplete 80 source
        assertBool "expected ANSI styling" ("\ESC[" `isInfixOf` rendered)
        stripAnsi rendered @?= source
    , testCase "inline emphasis and code are highlighted" $ do
        let source = "Use **bold**, *italic*, and `code`.\n"
            rendered = renderAll source
        assertBool "expected bold style" ("\ESC[1;38;2;249;226;175m" `isInfixOf` rendered)
        assertBool "expected italic style" ("\ESC[3;38;2;249;226;175m" `isInfixOf` rendered)
        assertBool "expected code style" ("\ESC[38;2;166;227;161m" `isInfixOf` rendered)
        stripAnsi rendered @?= source
    , testCase "highlighting delimiters are faint" $
        mapM_
          (\source -> do
             let rendered = renderAll source
             assertBool
               ("expected the faint delimiter style: " ++ show source)
               (delimiterStyle `isInfixOf` rendered)
             stripAnsi rendered @?= source
          )
          [ "**bold**\n"
          , "*italic*\n"
          , "__strong__\n"
          , "_em_\n"
          , "~~gone~~\n"
          , "`code`\n"
          , "[text](https://example.test)\n"
          , "$x + y$\n"
          , "$$\\frac{a}{b}$$\n"
          , "```\ncode\n```\n"
          ]
    , testCase "delimiters reset the content style before drawing" $
        mapM_
          (\(source, delimiter) -> do
             let rendered = renderAll source
             assertBool
               ("expected a clean delimiter in " ++ show source)
               ((delimiterReset ++ delimiterStyle ++ delimiter) `isInfixOf` rendered)
             stripAnsi rendered @?= source
          )
          [ ("**bold**\n", "**")
          , ("*italic*\n", "*")
          , ("__strong__\n", "__")
          , ("_em_\n", "_")
          , ("~~gone~~\n", "~~")
          , ("`code`\n", "`")
          , ("[text](https://example.test)\n", "[")
          , ("$x + y$\n", "$")
          , ("$$\\frac{a}{b}$$\n", "$$")
          ]
    , testCase "inline LaTeX is highlighted as LaTeX source, not math" $ do
        let source = "Euler: $e^{i\\pi} + 1 = 0$.\n"
            rendered = renderAll source
        assertBool
          "expected the LaTeX function style"
          (latexFunctionStyle `isInfixOf` rendered)
        assertBool
          "the math-mode colour should not paint the whole snippet"
          (not (latexMathStyle `isInfixOf` rendered))
        stripAnsi rendered @?= source
    , testCase "all inline LaTeX delimiter forms use the LaTeX lexer" $
        mapM_
          (\source -> do
             let rendered = renderAll source
             assertBool
               ("expected the LaTeX function style: " ++ show source)
               (latexFunctionStyle `isInfixOf` rendered)
             assertBool
               ("the math-mode colour should be absent: " ++ show source)
               (not (latexMathStyle `isInfixOf` rendered))
             stripAnsi rendered @?= source
          )
          [ "inline $\\frac{x}{2}$\n"
          , "display $$\\frac{x}{2}$$\n"
          , "paren \\(\\frac{x}{2}\\)\n"
          , "bracket \\[\\frac{x}{2}\\]\n"
          ]
    , testCase "LaTeX styling wins over emphasis markers" $ do
        let source = "$\\alpha_1 + \\beta_2$\n"
            rendered = renderAll source
        assertBool
          "expected the LaTeX function style"
          (latexFunctionStyle `isInfixOf` rendered)
        assertBool
          "math underscores should not become italics"
          (not ("\ESC[3;38;2;249;226;175m" `isInfixOf` rendered))
        stripAnsi rendered @?= source
    , testCase "dollar amounts and code spans are not LaTeX" $ do
        let source = "It costs $5 and $10, or `\\frac{x}{2}`.\n"
            rendered = renderAll source
        assertBool
          "ordinary dollars and code spans should not use LaTeX highlighting"
          ( not (latexFunctionStyle `isInfixOf` rendered)
              && not (latexMathStyle `isInfixOf` rendered)
          )
        stripAnsi rendered @?= source
    , testCase "escaped dollar signs stay literal" $ do
        let source = "\\$x\\$ and \\$5\n"
            rendered = renderAll source
        assertBool
          "escaped dollars should not use LaTeX highlighting"
          (not (latexFunctionStyle `isInfixOf` rendered))
        stripAnsi rendered @?= source
    , testCase "an incomplete LaTeX snippet waits for its closing delimiter" $ do
        let (state1, output1) = renderMarkdown initialMarkdownState "value $\\alpha^"
            (state2, output2) = renderMarkdown state1 "2$\n"
            rendered = output1 ++ output2 ++ finishMarkdown state2
        stripAnsi output1 @?= "value "
        assertBool
          "expected the LaTeX function style"
          (latexFunctionStyle `isInfixOf` rendered)
        stripAnsi rendered @?= "value $\\alpha^2$\n"
    , testCase "fenced code blocks stay highlighted across lines and chunks" $ do
        let (state1, output1) = renderMarkdown initialMarkdownState "```\ncode\n"
            (state2, output2) = renderMarkdown state1 "```\nafter\n"
            rendered = output1 ++ output2 ++ finishMarkdown state2
        stripAnsi rendered @?= "```\ncode\n```\nafter\n"
        assertBool "expected fence style" ("\ESC[38;2;166;227;161m" `isInfixOf` rendered)
    , testCase "LaTeX delimiters in a plain fence stay on the code path" $ do
        let source = "```\n$\\frac{a}{b}$\n```\n"
            rendered = renderAll source
        assertBool "expected the code body style" ("\ESC[38;2;166;227;161m" `isInfixOf` rendered)
        assertBool
          "inline LaTeX highlighting must not run inside a fence"
          (not (latexFunctionStyle `isInfixOf` rendered))
        stripAnsi rendered @?= source
    , testCase "a latex fence still uses the LaTeX lexer" $ do
        let source = "```latex\n\\frac{a}{b}\n```\n"
            rendered = renderAll source
        assertBool
          "expected the LaTeX function style"
          (latexFunctionStyle `isInfixOf` rendered)
        stripAnsi rendered @?= source
    , testCase "plain prose streams its safe prefix before the newline" $ do
        let (state1, output1) = renderMarkdown initialMarkdownState "hel"
            (state2, output2) = renderMarkdown state1 "lo\n"
        output1 @?= "hel"
        stripAnsi (output1 ++ output2 ++ finishMarkdown state2) @?= "hello\n"
    , testCase "a partial line waits once it reaches inline markup" $ do
        let (state1, output1) = renderMarkdown initialMarkdownState "hello *wor"
            (state2, output2) = renderMarkdown state1 "ld*\n"
        stripAnsi output1 @?= "hello "
        stripAnsi (output1 ++ output2 ++ finishMarkdown state2) @?= "hello *world*\n"
    , testCase "a bare hash run stays buffered until a space settles the heading" $ do
        let (state1, output1) = renderMarkdown initialMarkdownState "###"
            (state2, output2) = renderMarkdown state1 " head\n"
        output1 @?= ""
        stripAnsi (output1 ++ output2 ++ finishMarkdown state2) @?= "### head\n"
    , testCase "a heading streams once its level is settled" $ do
        let (_, output) = renderMarkdown initialMarkdownState "### head"
        stripAnsi output @?= "### head"
        assertBool "expected heading style" ("\ESC[1;38;2;203;166;247m" `isInfixOf` output)
    , testCase "a bare ordered marker stays buffered until a space rules out a decimal" $ do
        let (state1, output1) = renderMarkdown initialMarkdownState "1."
            (state2, output2) = renderMarkdown state1 " item\n"
        output1 @?= ""
        stripAnsi (output1 ++ output2 ++ finishMarkdown state2) @?= "1. item\n"
    , testCase "an ordered list item streams once its marker is settled" $ do
        let (_, output) = renderMarkdown initialMarkdownState "1. item"
        stripAnsi output @?= "1. item"
    , testCase "a bullet marker stays buffered until it cannot become a rule" $ do
        let (state1, output1) = renderMarkdown initialMarkdownState "- "
            (state2, output2) = renderMarkdown state1 "item\n"
        output1 @?= ""
        stripAnsi (output1 ++ output2 ++ finishMarkdown state2) @?= "- item\n"
    , testCase "a list item streams after its marker" $ do
        let (_, output) = renderMarkdown initialMarkdownState "- item"
        stripAnsi output @?= "- item"
        assertBool "expected marker style" ("\ESC[1;38;2;250;179;135m" `isInfixOf` output)
    , testCase "a blockquote streams as soon as its marker arrives" $ do
        let (_, output) = renderMarkdown initialMarkdownState "> quoted"
        stripAnsi output @?= "> quoted"
        assertBool "expected blockquote style" ("\ESC[38;2;147;153;178m" `isInfixOf` output)
    , testCase "prose resumes streaming after an inline construct closes" $ do
        let (state1, output1) = renderMarkdown initialMarkdownState "bla **blup**"
            (state2, output2) = renderMarkdown state1 " zot\n"
        stripAnsi output1 @?= "bla **blup**"
        assertBool "expected bold style" ("\ESC[1;38;2;249;226;175m" `isInfixOf` output1)
        stripAnsi (output1 ++ output2 ++ finishMarkdown state2) @?= "bla **blup** zot\n"
    , testCase "prose resumes streaming after a closed code span or link" $ do
        let (_, codeOutput) = renderMarkdown initialMarkdownState "see `code` now"
            (_, linkOutput) = renderMarkdown initialMarkdownState "see [x](u) now"
        stripAnsi codeOutput @?= "see `code` now"
        stripAnsi linkOutput @?= "see [x](u) now"
    , testCase "a decimal prefix is not mistaken for an ordered list" $ do
        let (_, output) = renderMarkdown initialMarkdownState "1.5 apples"
        output @?= "1.5 apples"
    , testCase "a rule prefix stays buffered until it is complete" $ do
        let (state1, output1) = renderMarkdown initialMarkdownState "--"
            (state2, output2) = renderMarkdown state1 "-\n"
        output1 @?= ""
        stripAnsi (output1 ++ output2 ++ finishMarkdown state2) @?= "---\n"
    , testCase "a bare digit run stays buffered until it can be classified" $ do
        let (state1, output1) = renderMarkdown initialMarkdownState "12"
            (state2, output2) = renderMarkdown state1 ". item\n"
        output1 @?= ""
        stripAnsi (output1 ++ output2 ++ finishMarkdown state2) @?= "12. item\n"
    , testCase "digits followed by a space are a paragraph" $ do
        let (_, output) = renderMarkdown initialMarkdownState "12 apples"
        output @?= "12 apples"
    , testCase "a partial table header stays buffered" $ do
        let (state1, output1) = renderMarkdown initialMarkdownState "Name | Age"
            (state2, output2) = renderMarkdown state1 "\n--- | ---\n"
        output1 @?= ""
        stripAnsi (output1 ++ output2 ++ finishMarkdown state2)
          @?= stripAnsi (renderAll "Name | Age\n--- | ---\n")
    , testCase "control characters from the model are neutralized" $ do
        stripAnsi (renderAll "a\ESC[31mb") @?= "a [31mb"
    , testCase "list markers are colored" $ do
        let rendered = renderAll "- item\n1. ordered\n"
        assertBool "expected marker style" ("\ESC[1;38;2;250;179;135m" `isInfixOf` rendered)
        stripAnsi rendered @?= "- item\n1. ordered\n"
    , testCase "list item text does not inherit the marker's bold style" $ do
        let marker = "\ESC[1;38;2;250;179;135m"
            reset = delimiterReset ++ "\ESC[39m"
            bullet = renderAll "- item\n"
            ordered = renderAll "1. item\n"
        assertBool
          "expected the bullet marker to be bold before its text"
          ((marker ++ "-" ++ reset ++ " item") `isInfixOf` bullet)
        assertBool
          "expected the ordered marker to be bold before its text"
          ((marker ++ "1." ++ reset ++ " item") `isInfixOf` ordered)
    , testCase "all heading levels use distinct styles" $
        mapM_
          (\(level, source, colour) -> do
             let rendered = renderAll source
             assertBool
               ("expected heading level " ++ show level ++ " style")
               (colour `isInfixOf` rendered)
             stripAnsi rendered @?= source
          )
          [ (1 :: Int, "# one\n", "\ESC[1;38;2;137;180;250m")
          , (2, "## two\n", "\ESC[1;38;2;180;190;254m")
          , (3, "### three\n", "\ESC[1;38;2;203;166;247m")
          , (4, "#### four\n", "\ESC[1;38;2;245;194;231m")
          , (5, "##### five\n", "\ESC[1;38;2;235;160;172m")
          , (6, "###### six\n", "\ESC[1;38;2;166;173;200m")
          ]
    , testCase "blockquotes and horizontal rules are highlighted" $ do
        let quoted = renderAll "> quoted\n"
            rule = renderAll "---\n"
        assertBool "expected blockquote style" ("\ESC[38;2;147;153;178m" `isInfixOf` quoted)
        assertBool "expected rule style" ("\ESC[2;38;2;127;132;156m" `isInfixOf` rule)
        stripAnsi quoted @?= "> quoted\n"
        stripAnsi rule @?= "---\n"
    , testCase "a thematic break needs one repeated marker character" $ do
        let mixed = renderAll "-*_\n"
            spaced = renderAll "- - -\n"
        assertBool
          "mixed markers should not use the rule style"
          (not ("\ESC[2;38;2;127;132;156m" `isInfixOf` mixed))
        stripAnsi mixed @?= "-*_\n"
        assertBool
          "spaced copies of one marker are a rule"
          ("\ESC[2;38;2;127;132;156m" `isInfixOf` spaced)
        stripAnsi spaced @?= "- - -\n"
    , testCase "underscore italics, strikethrough, and links are highlighted" $ do
        let source = "_italic_ ~~gone~~ [text](https://example.test)\n"
            rendered = renderAll source
        assertBool "expected italic style" ("\ESC[3;38;2;249;226;175m" `isInfixOf` rendered)
        assertBool "expected strikethrough style" ("\ESC[9m" `isInfixOf` rendered)
        assertBool "expected link style" ("\ESC[4;38;2;148;226;213m" `isInfixOf` rendered)
        stripAnsi rendered @?= source
    , testCase "escaped emphasis markers are not highlighted" $ do
        let rendered = renderAll "\\*literal\\*\n"
        assertBool "escaped asterisks should stay plain" (not ("\ESC[3;38;2;249;226;175m" `isInfixOf` rendered))
        stripAnsi rendered @?= "\\*literal\\*\n"
    , testCase "alternative list and fence markers are supported" $ do
        let lists = renderAll "* star\n+ plus\n2) paren\n"
            fence = renderAll "~~~\nbody\n~~~\n"
        assertBool "expected marker style" ("\ESC[1;38;2;250;179;135m" `isInfixOf` lists)
        assertBool "expected fence marker style" (delimiterStyle `isInfixOf` fence)
        assertBool "expected code body style" ("\ESC[38;2;166;227;161m" `isInfixOf` fence)
        stripAnsi lists @?= "* star\n+ plus\n2) paren\n"
        stripAnsi fence @?= "~~~\nbody\n~~~\n"
    , testCase "empty lines and Unicode are preserved" $ do
        let source = "# Héllo 👋\n\nplain\n"
            rendered = renderAll source
        stripAnsi rendered @?= source
    , testCase "a custom base color applies to thinking text" $ do
        let source = "plain **bold** and `code`\n"
            rendered = renderAllWith (DimMarkdown "\ESC[38;5;245m") source
        assertBool "expected grey base color" ("\ESC[38;5;245m" `isInfixOf` rendered)
        stripAnsi rendered @?= source
    , testCase "thinking text dims the Markdown highlight colours" $ do
        let source = "# Head\n**bold** `code` [link](https://example.test)\n"
            rendered = renderAllWith (DimMarkdown thinkingBase) source
        assertBool "dim heading" ("\ESC[1;38;2;82;108;150m" `isInfixOf` rendered)
        assertBool "dim bold" ("\ESC[1;38;2;149;136;105m" `isInfixOf` rendered)
        assertBool "dim code" ("\ESC[38;2;100;136;97m" `isInfixOf` rendered)
        assertBool "dim link" ("\ESC[4;38;2;89;136;128m" `isInfixOf` rendered)
        assertBool "base colour is unchanged" (thinkingBase `isInfixOf` rendered)
        assertBool
          "normal emphasis colour is gone"
          (not ("\ESC[1;38;2;249;226;175m" `isInfixOf` rendered))
        stripAnsi rendered @?= source
    , testCase "thinking code blocks dim Skylighting colours too" $ do
        let source = "```haskell\nmain = putStrLn \"hi\"\n```\n"
            normal = renderAll source
            dimmed = renderAllWith (DimMarkdown thinkingBase) source
        assertBool "dimmed fence differs from normal" (dimmed /= normal)
        assertBool "dimmed fence markers" ("\ESC[2;38;2;76;79;94m" `isInfixOf` dimmed)
        assertBool "base colour is unchanged" (thinkingBase `isInfixOf` dimmed)
        stripAnsi dimmed @?= source
    , testCase "tables align columns and keep pipe separators" $ do
        let source = "| Name | Age |\n| --- | ---: |\n| Ada | 36 |\n| Bob | 7 |\n"
            expected =
              "| Name | Age |\n"
                ++ "| ---- | --- |\n"
                ++ "| Ada  |  36 |\n"
                ++ "| Bob  |   7 |"
        stripAnsi (renderAll source) @?= expected
    , testCase "table body text does not inherit the pipe's faint style" $ do
        let rendered = renderAll "| A | B |\n| --- | --- |\n| body | x |\n"
            bodyLine =
              fromMaybe
                ""
                (listToMaybe [line | line <- lines rendered, "body" `isInfixOf` line])
        assertBool
          ("body line should reset faint: " ++ show bodyLine)
          ("\ESC[22m" `isInfixOf` bodyLine)
    , testCase "table alignment markers pad each column" $ do
        let source = "| L | C | R |\n| :--- | :---: | ---: |\n| a | b | c |\n"
            expected =
              "| L   |  C  |   R |\n"
                ++ "| --- | --- | --- |\n"
                ++ "| a   |  b  |   c |"
        stripAnsi (renderAll source) @?= expected
    , testCase "table columns use display width for wide characters" $ do
        let rendered = stripAnsi (renderAll "| A | B |\n| --- | --- |\n| 漢 | x |\n")
        assertBool
          ("wide character should occupy two cells: " ++ show rendered)
          ("| 漢  |" `isInfixOf` rendered)
    , testCase "table cells handle escaped pipes and code spans" $ do
        let rendered =
              stripAnsi
                (renderAll "| A | B |\n| --- | --- |\n| x \\| y | `p \\| q` |\n")
            outputLines = lines rendered
        assertBool
          "escaped pipe should become a literal cell character"
          ("x | y" `isInfixOf` rendered)
        assertBool
          "a pipe inside a code span should stay escaped"
          ("`p \\| q`" `isInfixOf` rendered)
        assertBool
          ("table lines should stay aligned: " ++ show outputLines)
          (allEqual (map length outputLines))
    , testCase "table header inline markup restores the header style" $ do
        let rendered = renderAll "| **Name** X | Y |\n| --- | --- |\n| a | b |\n"
            header = fromMaybe "" (listToMaybe (lines rendered))
            boldStyle = "\ESC[1;38;2;249;226;175m"
        assertBool
          ("expected the header style after inline markup: " ++ show header)
          ((boldStyle ++ " X") `isInfixOf` header)
    , testCase "tables wrap long cells at spaces" $ do
        let source = "| A | B |\n| --- | --- |\n| 1 | alpha beta gamma |\n"
            expected =
              "| A   | B          |\n"
                ++ "| --- | ---------- |\n"
                ++ "| 1   | alpha      |\n"
                ++ "|     | beta gamma |"
        stripAnsi (renderAllWidth 20 source) @?= expected
    , testCase "table cells keep words longer than the column intact" $ do
        let source = "| A | B |\n| --- | --- |\n| 1 | supercalifragilistic |\n"
            rendered = stripAnsi (renderAllWidth 15 source)
        assertBool
          ("the long word should not be split: " ++ show rendered)
          ("supercalifragilistic" `isInfixOf` rendered)
    , testCase "table body rows alternate their background starting with the first" $ do
        let source =
              "| A | B |\n"
                ++ "| --- | --- |\n"
                ++ "| one | 1 |\n"
                ++ "| two | 2 |\n"
                ++ "| three | 3 |\n"
                ++ "| four | 4 |"
            expected =
              "| A     | B   |\n"
                ++ "| ----- | --- |\n"
                ++ "| one   | 1   |\n"
                ++ "| two   | 2   |\n"
                ++ "| three | 3   |\n"
                ++ "| four  | 4   |"
            rendered = renderAll source
            outputLines = lines rendered
            stripeStyle = "\ESC[48;2;27;27;27m"
        case outputLines of
          headerLine : separatorLine : bodyLines -> do
            map (stripeStyle `isInfixOf`) bodyLines @?= [True, False, True, False]
            assertBool
              "the header must not be striped"
              (not (stripeStyle `isInfixOf` headerLine))
            assertBool
              "the separator must not be striped"
              (not (stripeStyle `isInfixOf` separatorLine))
          _ -> assertFailure "expected a header, separator, and body rows"
        stripAnsi rendered @?= expected
    , testCase "a wrapped striped row keeps its background on every line" $ do
        let source =
              "| A | B |\n"
                ++ "| --- | --- |\n"
                ++ "| one | alpha beta gamma |\n"
                ++ "| two | alpha beta gamma |\n"
            outputLines = lines (renderAllWidth 20 source)
            stripeStyle = "\ESC[48;2;27;27;27m"
        map (stripeStyle `isInfixOf`) (drop 2 outputLines) @?= [True, True, False, False]
    , testCase "inline resets keep a striped row's background" $ do
        let source = "| A | B |\n| --- | --- |\n| one | $x$ |\n| two | $y$ |"
            outputLines = lines (renderAll source)
            stripeStyle = "\ESC[48;2;27;27;27m"
            resetStyle = "\ESC[0m"
        case drop 2 outputLines of
          stripedLine : _ ->
            assertBool
              ("the LaTeX reset must restore the stripe: " ++ show stripedLine)
              ((resetStyle ++ stripeStyle) `isInfixOf` stripedLine)
          _ -> assertFailure "expected two table body rows"
    , testCase "a table too wide for the terminal falls back to its source" $ do
        let source =
              "| A | B | C | D | E | F | G | H | I | J |\n"
                ++ "| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |\n"
                ++ "| 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 | 10 |\n"
                ++ "after\n"
        stripAnsi (renderAllWidth 10 source) @?= source
    , testCase "a table ending at EOF still flushes its last row" $ do
        let source = "| A | B |\n| --- | --- |\n| 1 | 2 |"
            expected =
              "| A   | B   |\n"
                ++ "| --- | --- |\n"
                ++ "| 1   | 2   |"
        stripAnsi (renderAll source) @?= expected
    , testCase "tables keep the dim base color and reset each line" $ do
        let source = "| A | B |\n| --- | --- |\n| 1 | 2 |\n"
            rendered = renderAllWithWidth (DimMarkdown thinkingBase) 80 source
            expected =
              "| A   | B   |\n"
                ++ "| --- | --- |\n"
                ++ "| 1   | 2   |"
        assertBool "dim base colour" (thinkingBase `isInfixOf` rendered)
        assertBool
          ("each table line resets: " ++ show (lines rendered))
          (all ("\ESC[0m" `isSuffixOf`) (lines rendered))
        stripAnsi rendered @?= expected
    , testCase "a table streams across chunks without changing its layout" $ do
        let source = "| Name | Age |\n| --- | ---: |\n| Ada | 36 |\n| Bob | 7 |\n"
            (state1, output1) =
              renderMarkdown
                initialMarkdownState
                (Text.pack "| Name | Age |\n| --- | ---: |\n")
            (state2, output2) =
              renderMarkdown
                state1
                (Text.pack "| Ada | 36 |\n| Bob | 7 |\n")
        output1 @?= ""
        output1 ++ output2 ++ finishMarkdown state2 @?= renderAll source
    , testCase "a fence after a table flushes the table first" $ do
        let source = "| A | B |\n| --- | --- |\n| 1 | 2 |\n```\ncode\n```\n"
            expected =
              "| A   | B   |\n"
                ++ "| --- | --- |\n"
                ++ "| 1   | 2   |\n"
                ++ "```\ncode\n```\n"
        stripAnsi (renderAll source) @?= expected
    , testCase "a non-table line flushes the buffered table" $ do
        let source = "| A | B |\n| --- | --- |\n| 1 | 2 |\nafter\n"
            expected =
              "| A   | B   |\n"
                ++ "| --- | --- |\n"
                ++ "| 1   | 2   |\n"
                ++ "after\n"
        stripAnsi (renderAll source) @?= expected
    , testCase "a pipe line without a delimiter is not a table" $ do
        let source = "| not | a table |\nplain\n"
        stripAnsi (renderAll source) @?= source
    , testCase "a list item with a pipe is not a table header" $ do
        let source = "- not | a table\n| --- | --- |\n"
        stripAnsi (renderAll source) @?= "- not | a table\n| --- | --- |"
    , testCase "fenced code uses its language lexer" $ do
        let source = "```haskell\nmain = putStrLn \"hi\"\n```\n"
            plain = renderAll "```\nmain = putStrLn \"hi\"\n```\n"
            haskell = renderAll source
        assertBool "language-specific highlighting should differ from plain fallback" (haskell /= plain)
        stripAnsi haskell @?= source
    , testCase "input rows are highlighted without changing their text or count" $ do
        let rows = ["# Heading", "Use **bold** and `code`.", "- item", ""]
            rendered = renderMarkdownRows rows
        assertBool "expected heading style" ("\ESC[1;38;2;137;180;250m" `isInfixOf` concat rendered)
        assertBool "expected bold style" ("\ESC[1;38;2;249;226;175m" `isInfixOf` concat rendered)
        assertBool "expected code style" ("\ESC[38;2;166;227;161m" `isInfixOf` concat rendered)
        assertBool "expected marker style" ("\ESC[1;38;2;250;179;135m" `isInfixOf` concat rendered)
        length rendered @?= length rows
        map stripAnsi rendered @?= rows
    , testCase "input rows highlight inline LaTeX" $ do
        let rows = ["$\\frac{x}{2}$", "plain"]
            rendered = renderMarkdownRows rows
        assertBool
          "expected the LaTeX function style"
          (latexFunctionStyle `isInfixOf` concat rendered)
        length rendered @?= length rows
        map stripAnsi rendered @?= rows
    , testCase "input rows keep fenced code highlighted across rows" $ do
        let rows = ["```", "main = putStrLn \"hi\"", "```", "after"]
            rendered = renderMarkdownRows rows
        assertBool "expected fence style" ("\ESC[38;2;166;227;161m" `isInfixOf` concat rendered)
        assertBool "expected code style" ("\ESC[38;2;166;227;161m" `isInfixOf` concat rendered)
        length rendered @?= length rows
        map stripAnsi rendered @?= rows
    , testCase "an unclosed fence highlights the remaining input rows" $ do
        let rows = ["```", "code", "more"]
            rendered = renderMarkdownRows rows
        assertBool "expected fence style" ("\ESC[38;2;166;227;161m" `isInfixOf` concat rendered)
        length rendered @?= length rows
        map stripAnsi rendered @?= rows
    , testCase "wrapped input rows keep inline styles across the wrap" $ do
        let rendered = renderMarkdownRowsWrapped 6 ["**bold words**"]
            boldStyle = "\ESC[1;38;2;249;226;175m"
        length rendered @?= 3
        map stripAnsi rendered @?= ["**bold", " words", "**"]
        case rendered of
          first : wrapped : _ -> do
            assertBool "the first row starts the bold span" (boldStyle `isInfixOf` first)
            assertBool "the wrapped row reopens the bold span" (boldStyle `isInfixOf` wrapped)
          _ -> assertFailure "expected three wrapped rows"
    , testCase "wrapped input rows count wide characters as two cells" $ do
        let rendered = renderMarkdownRowsWrapped 4 ["日本語"]
        map stripAnsi rendered @?= ["日本", "語"]
    ]

propertyTests :: TestTree
propertyTests =
  testGroup
    "properties"
    [ testProperty "highlighting preserves printable source text" prop_preservesText
    , testProperty "chunk boundaries do not change highlighting" prop_chunking
    , testProperty "single-character chunks produce the same highlighting" prop_characterChunks
    , testProperty "styles are reset by the end of each emitted line" prop_resetsStyles
    , testProperty "control characters are neutralized" prop_sanitizesControls
    , testProperty "a base color does not change the source text" prop_basePreservesText
    ]

renderAll :: String -> String
renderAll = renderAllWith NormalMarkdown

renderAllWidth :: Int -> String -> String
renderAllWidth = renderAllWithWidth NormalMarkdown

thinkingBase :: String
thinkingBase = "\ESC[38;2;130;130;130m"

delimiterStyle :: String
delimiterStyle = "\ESC[2;38;2;127;132;156m"

delimiterReset :: String
delimiterReset = "\ESC[22m\ESC[23m\ESC[24m\ESC[29m"

latexFunctionStyle :: String
latexFunctionStyle = "\ESC[38;2;239;239;143"

latexMathStyle :: String
latexMathStyle = "\ESC[38;2;204;147;147"

renderAllWith :: MarkdownFlavor -> String -> String
renderAllWith flavor = renderAllWithWidth flavor defaultMarkdownWidth

renderAllWithWidth :: MarkdownFlavor -> Int -> String -> String
renderAllWithWidth flavor width source =
  let (state, rendered) =
        renderMarkdownWith
          flavor
          (initialMarkdownStateWithWidth width)
          (Text.pack source)
   in rendered ++ finishMarkdownWith flavor state

allEqual :: [Int] -> Bool
allEqual [] = True
allEqual (first : rest) = all (== first) rest

prop_preservesText :: String -> Property
prop_preservesText source =
  let clean = filter (not . isControl) source
   in notElem '|' clean ==> stripAnsi (renderAll clean) === clean

prop_chunking :: String -> Property
prop_chunking source =
  let clean = filter (not . isControl) source
      (first, second) = splitAt (length clean `div` 2) clean
      (state1, output1) = renderMarkdown initialMarkdownState (Text.pack first)
      (state2, output2) = renderMarkdown state1 (Text.pack second)
      chunked = output1 ++ output2 ++ finishMarkdown state2
   in -- A streamed plain line commits to being a paragraph, so a split that
      -- lands before a pipe can turn a table header into prose.
      notElem '|' clean ==> chunked === renderAll clean

prop_characterChunks :: String -> Property
prop_characterChunks source =
  let clean = filter (not . isControl) source
      (state, rendered) = foldl renderCharacter (initialMarkdownState, "") clean
   in notElem '|' clean ==> rendered ++ finishMarkdown state === renderAll clean
  where
    renderCharacter (state, rendered) character =
      let (next, chunkOutput) = renderMarkdown state (Text.pack [character])
       in (next, rendered ++ chunkOutput)

prop_resetsStyles :: String -> Property
prop_resetsStyles source =
  let rendered = renderAll (filter (not . isControl) source)
      outputLines = lines rendered
   in counterexample (show outputLines) $
        conjoin (map (property . ("\ESC[0m" `isSuffixOf`)) outputLines)

prop_basePreservesText :: String -> Property
prop_basePreservesText source =
  let clean = filter (not . isControl) source
   in notElem '|' clean
        ==> stripAnsi (renderAllWith (DimMarkdown "\ESC[38;5;245m") clean) === clean

prop_sanitizesControls :: String -> Property
prop_sanitizesControls source =
  counterexample (show rendered) $
    conjoin (map (property . allowed) rendered)
  where
    rendered = stripAnsi (renderAll source)
    allowed character =
      not (isControl character)
        || character == '\n'
        || character == '\t'