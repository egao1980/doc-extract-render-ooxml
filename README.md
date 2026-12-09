# doc-extract-render-ooxml

`:xlsx` and `:docx` methods for [`doc-extract-render`](https://github.com/egao1980/doc-extract-render): write an `extracted-document` as Office Open XML.

- Parts are [`xml-protocol`](https://github.com/egao1980/xml-protocol) nodes (native backend).
- The package is a zip from [`compression-protocol`](https://github.com/egao1980/compression-protocol) (`write-archive-bytes`, deflated entries, fixed date `*package-date*` so output is byte-stable).
- `parse-document` `:xlsx` / `:docx` reads back with the `doc-extract-protocol` reader.

```lisp
(asdf:load-system "doc-extract-render-ooxml")

(stack-doc-extract-render:render-document doc :xlsx)            ; → octets
(stack-doc-extract-render:render-document doc :xlsx :stream out) ; → out
(stack-doc-extract-render:parse-document #p"report.xlsx" :xlsx)  ; → extracted-document
```

## XLSX

| Model | Workbook |
|-------|----------|
| each `:body` table block | one worksheet, named after the closest section (`[]:*?/\` → `_`, ≤ 31 chars, `Sales (2)` when taken) |
| empty top-level section | empty worksheet |
| section attrs `(:state :hidden)` / `:very-hidden` | sheet state |
| `header-p` cells | bold |
| spans / merged regions | `<mergeCells>` |
| column widths | longest line + 2 (wide CJK chars count 2), max 80; short and spanned columns keep the default |
| metadata title, first author, language, dates | `docProps/core.xml` |

Cell types come from the cell's text block attrs (the reader leaves the same ones):

| attrs | Cell |
|-------|------|
| `(:value-type :number :value 0.125 :number-format "0.0%")` | number + format |
| `(:value-type :datetime :value "2025-11-30T14:05:09")` | date serial, `yyyy-mm-dd h:mm:ss` unless `:number-format` |
| `(:value-type :date :value "2025-11-30")` | date serial, `yyyy-mm-dd` |
| `(:value-type :time :value "14:30:00")` | time fraction, `h:mm:ss` |
| `(:value-type :duration :value 5400)` | seconds → `[h]:mm:ss` |
| `(:value-type :boolean :value t)` | boolean |
| `(:value-type :string)` | always a string |
| no attrs | General number when the text is a plain decimal (`120`, `-1.5e3`; not `007`, max 15 digits), else a string |

`:date1904 t` writes the 1904 date system. No table → one empty `Sheet1`.

## DOCX

| Model | Document |
|-------|----------|
| section | `heading N` paragraph (N = level, 1–9), then its children |
| text block | paragraph; kind `:title` / `:quote` / `:caption` → Title / Quote / caption style |
| annotations | `:strong` bold, `:emphasis` italic, `:strike`, `:code` Courier New, `:link` → `w:hyperlink` |
| list block | `List Bullet` / `List Number` paragraphs (`List Number 2`… when nested), numbered through `word/numbering.xml`; ordered lists restart at 1 |
| code block | `Code` paragraph, lines as `w:br` |
| key-value | bold key, `: `, value |
| table block | `w:tbl` (Table Grid): `gridSpan` / `vMerge` for spans, all-header rows repeat (`w:tblHeader`) |
| `:furniture` blocks with `(:role :page-header)` / `(:role :page-footer)` | `header1.xml` / `footer1.xml`, each with its own relationships for annotated links |
| metadata | `docProps/core.xml` |

Image blocks embed PNG, JPEG, GIF and BMP bytes as inline pictures, sized at 96 DPI. The image description carries the alt text. A block with missing bytes or an unrecognized header renders its alt text when available. Footnotes and endnotes are pending.

## Illegal characters

XML 1.0 cannot hold most C0 controls. `*illegal-xml-characters*` `:drop` (default) leaves them out; `:error` signals `illegal-xml-character` (a `render-error`) with `continue` (drop) and `use-value` (replacement string) restarts.

## Tests

- Round trip: write, read back with the `doc-extract-protocol` reader.
- Gold: `tests/fixtures/written/*` are the written files; `tests/fixtures/make-gold.py` freezes what openpyxl / python-docx read from them. Regenerate:

```sh
DOC_EXTRACT_OOXML_REGEN=1 cl-repo test
uv run --with openpyxl==3.1.5 --with python-docx==1.1.2 python -I tests/fixtures/make-gold.py tests/fixtures
```

- LibreOffice headless conversion when `soffice` is installed (or `SOFFICE=/path`); skipped otherwise.

## License

MIT — see [LICENSE](LICENSE).
