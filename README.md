# automerge-pandoc

CLI tool that converts [Automerge rich text](https://automerge.org/docs/reference/documents/rich-text/) to/from other formats, leveraging [Pandoc](https://pandoc.org/). Built using [Haskell](https://www.haskell.org/).

## How it Works

[Automerge Spans](https://automerge.org/automerge/api-docs/js/types/next.Span.html) (their JSON format) are used as the representation of Automerge rich text. When converting from Automerge spans to other formats, a conversion to the Haskell [Pandoc](https://hackage.haskell.org/package/pandoc-types-1.23.1/docs/Text-Pandoc-Definition.html) type is done first. This type corresponds to Pandoc's model for rich text. Then, Pandoc can handle producing an output to any of its supported formats. The inverse operation (other formats to Automerge spans) are done by first converting to the `Pandoc` model and then mapping it to the Automerge spans. Reading from and writing to various formats using Pandoc is based on its [simple example](https://pandoc.org/using-the-pandoc-api.html#a-simple-example).

### Content the Spans Can't Hold

Like Pandoc's writers, the conversion to Automerge spans leaves out the content the spans can't hold, and reports each block or inline it leaves out with a `BlockNotRendered` or `InlineNotRendered` log message:

- blocks like tables, line blocks, definition lists and divs, and inlines like strikeout, math, citations, spans and raw inlines;
- ordered lists that don't start at 1;
- a list that directly follows a list of the same kind, since its items would be read back as part of that list.

Other content it writes in the closest form the spans can hold, so it reads back slightly changed:

- an image's alt text is written as plain text, without its formatting;
- a `Plain` block is written as a paragraph unless it's the first block of a list item, block quote, note, figure or caption, since Automerge's rich text has only paragraphs.

### Raw Blocks

A raw block, Pandoc's block of text in another format like HTML or LaTeX, is written as an `__ext__raw_block` block with the format in its `format` attribute, followed by its text, like a code block.

Automerge merges the text character by character, so concurrent changes to one raw block can combine into text that isn't valid in its format.

### Attributes

Pandoc's attributes are written as `id`, `classes` and `attributes`: a string, a list of strings, and a list of `[key, value]` pairs in Pandoc's order. Each is left out when it's empty, so the spans of content without attributes don't change.

- Headings, code blocks, figures and images hold them in their block's attributes. A code block's first class is its `language`, so `classes` holds the ones after it.
- A link holds them in its mark's JSON, next to `href` and `title`.
- Inline code's mark is `true` when it has no attributes, and their JSON when it has.

A mark's value is one string, so concurrent changes to a link's or inline code's attributes keep one side's. A string in a block's attributes is text to Automerge unless it's loaded as an immutable string, so concurrent changes to one id, class or value can combine their characters, as they can for a code block's language or an image's source.

### Metadata

Automerge's rich text has no metadata, so the document's metadata is written as one `__ext__meta` block at the start of the spans, with Pandoc's JSON for it in its `meta` attribute.

The metadata is held as one string, which Automerge merges character by character. So when concurrent changes both change the metadata, even in the same way, the merged string isn't usable metadata.

## Prerequisites

Install GHC and [cabal](https://www.haskell.org/cabal/), e.g. with [GHCup](https://www.haskell.org/ghcup/), so that you can run the CLI. Use the GHC version that `with-compiler` names in `cabal.project`, and a cabal version that supports it.

### MacOS

Pandoc needs [pkg-config](https://formulae.brew.sh/formula/pkgconf) to be built in MacOS. To install it, first install [Homebrew](https://brew.sh/) and then run `brew install pkg-config`.

## How to Run

Navigate to project root and run `cabal build` to compile the project.

### Convert from Automerge Spans

#### To Pandoc AST

```
cabal run automerge-pandoc -- fromAutomerge --to pandoc AUTOMERGE_SPANS_JSON
```

#### To Markdown

```
cabal run automerge-pandoc -- fromAutomerge --to markdown AUTOMERGE_SPANS_JSON
```

#### To HTML

```
cabal run automerge-pandoc -- fromAutomerge --to html AUTOMERGE_SPANS_JSON
```

#### To JSON

```
cabal run automerge-pandoc -- fromAutomerge --to json AUTOMERGE_SPANS_JSON
```

### Convert to Automerge Spans

#### From Pandoc AST

```
cabal run automerge-pandoc -- toAutomerge --from pandoc PANDOC_AST
```

#### From Markdown

```
cabal run automerge-pandoc -- toAutomerge --from markdown MARKDOWN_STRING
```

#### From HTML

```
cabal run automerge-pandoc -- toAutomerge --from html HTML_STRING
```

#### From JSON

```
cabal run automerge-pandoc -- toAutomerge --from json JSON_STRING
```

## Testing

Navigate to the project root folder and run the following command to build and run the tests:

```
cabal test
```

## Dependency Versions

The dependencies are solved from the state of the package index in `index-state` in `cabal.project`, and `cabal.project.freeze` pins their versions. Commit both with any change to the dependencies.

After adding or removing a dependency, run `cabal freeze`.

To upgrade the dependencies:

1. Run `cabal update`, which prints the state it updated the index to.
2. Set `index-state` in `cabal.project` to that time.
3. Delete `cabal.project.freeze` and run `cabal freeze`.
4. Build, run the tests, and commit `cabal.project` together with `cabal.project.freeze`.
