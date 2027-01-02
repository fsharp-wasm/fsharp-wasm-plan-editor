# fsharp-wasm-plan-editor

A Markdown editor for plans that are reviewed: the source beside its preview, comments on any passage, and the comments as instructions for a model of language. The whole interface is written in F#,
compiled to WebAssembly GC by [fsharp-wasm](https://github.com/fsharp-wasm/fsharp-wasm) and drawn on one canvas.

**Use it**: <https://fsharp-wasm.github.io/fsharp-wasm-plan-editor/>. There is no server: documents stay in the browser, the page's content security policy lets nothing leave it, and after the first visit it opens offline.

**Publishing**: GitHub Pages follows a green CI run of the default branch by itself; Cloudflare is published by hand (`.github/workflows/cloudflare.yml`, "Run workflow": the released build, or a
preview on the latest layers).

## What it does

- **Write**: source with line numbers, soft wrap, highlighting, list continuation and undo; a preview that shows the selection and the comments, follows the caret and ticks tasks.
- **Comment**: select, `Ctrl+M`. A comment says what should happen to its passage (change, remove, add, question, keep), can be answered, done or dismissed, and moves with its text.
  The comments are a tree under the headings of the document, or a list in the order of the text.
- **To the AI and back**: copy or download the review as instructions with the marked text (`Ctrl+Shift+C`), the instructions alone, the marked text, the Markdown or a review file (JSON).
  Paste the answer (`Ctrl+Shift+V`): a verdict per comment, the changes nobody asked for, and the choice to apply only what was asked. One undo takes a revision back.
- **Documents**: kept in the browser and saved by themselves; open `.md` files, review files, Word documents and PDFs. A DOCX comes in as Markdown (headings, emphasis, links, lists, tables, code, quotes, footnotes) and its comments stay comments on the same passages, with their replies and what was marked done. A PDF is read back into paragraphs, headings, lists and code from where its glyphs stand; highlights, notes, strike-outs and carets become comments that ask for a change, a removal or an addition. Both readers are `FSharp.Wasm.Documents`, with no .NET library and no JavaScript in them.
- **Out again**: `Ctrl+Shift+E` downloads the plan as a PDF (the layout of the preview, on A4, with page numbers, bookmarks and pictures). "Download as Word" puts the revised text back into the Word file it came from as tracked changes, word by word, and leaves the rest of that file as it was; a plan that did not come from Word becomes a new `.docx`. "Download as web page" makes one HTML file without script, which wraps on a phone.
- **Columns and boxes**: `::: columns` … `:::` sets what is in it side by side, `::: box round fill=#eef` (or `ellipse`, `diamond`, `rect`) puts an outline around it, and each holds the other; the preview, the PDF, the web page and Word show them.
- **Diagrams**: `::: diagram` (or `::: diagram right`) holds boxes with a `name` and lines `a -> b: words`; the boxes are arranged by their links, in the preview and in the PDF (the web page and Word list the links as lines).
- **Plans in plans**: `::: embed of=Other plan#a-heading` … `:::` shows a section of another plan (or all of it, or a section of this one with `of=#a-heading`) in the preview, the PDF, the web page and Word; the text keeps the name only, and plans that embed each other are said to, not followed. A change another tab makes in an embedded plan is seen when a plan is opened.
- **Two tabs, one document**: they stay in step while you type, over the Ghost protocol (`FSharp.Wasm.Server.Graph`: the patches of the data layer as GGBP) on a `BroadcastChannel`. Undo takes back your own steps only.

`Ctrl+K` lists every command, `F1` every key.

## Build and run

```bash
npm install
bash build/build.sh    # the compiler is the .NET tool of .config/dotnet-tools.json
bash build/serve.sh    # dist/site, as Pages serves it: http://127.0.0.1:8080/site/
```

The platform's libraries are packages at one version (`FwVersion`, `Directory.Build.targets`). To build against the latest state of the layers checked out beside this one (AGENTS.md of the compiler,
section 16):

```bash
eval "$(bash ../fsharp-wasm-core/tools/fw/latest.sh --export)"
npm install && bash ../fsharp-wasm-core/tools/fw/latest.sh link
```

## Test

```bash
bash build/test.sh                       # a scripted session under .NET, with screenshots in shots/
npm install && node tests/e2e/editor.mjs # the WasmGC module in Chromium (after build/build.sh)
```

## Layout

| Path | What |
|---|---|
| `src/PlanEditor` | what is the editor's own: its screen, commands, views, and the host that joins the blocks below |
| `src/PlanEditor.Browser` | the exports of the module and the effects of a browser |

| Package | What the editor takes from it |
|---|---|
| `FSharp.Wasm.*` (core) | `Markdown`, `Info` (the preview is set from its elements), `Review`, `Documents`, `Edit`, `Store`: the data |
| `FSharp.Wasm.Server.Graph` (backend) | `Workspace`: the list of documents, saving, and the Ghost replicas that keep places in step |
| `FSharp.Gui*` | the shell and widgets, `Gui.Document` (the preview), `Gui.Review` (comments, revision, export) |
| `FSharp.Graphics.*`, `FSharpWasmRuntime*` | the scene graph and the browser glue |

## Limits (2026-12-24)

- Text arrives as key presses: input methods (CJK), the emoji picker, dead keys on some systems and the keyboards of phones do not reach the canvas.
- Documents live in `localStorage` of the browser (a few megabytes per origin).
- An imported document loses what Markdown cannot say (colours, fonts, layout) and the pictures themselves. A download as Word keeps them in the file it came from; a row added to a table arrives there as paragraphs after it, and a change of emphasis alone is not tracked.
- A PDF says where glyphs stand, not what they are: tables come out as lines, unusual layouts may need a tidy-up, scanned pages (no text) and encrypted files are not read.
- Sharing is between the tabs of one browser; there is no server yet that carries it to another machine (`Replica` needs only a channel for bytes).
- At 64 pages (2000 lines) a key takes 21 to 23 ms to the next frame in the median (29 ms for Enter), against 17 ms at a page: every change still parses the whole text, though only the blocks that read differently are set again (measured 2026-12-24 in headless Chromium, while a test suite was also running).
- A single line of more than 64 KiB (UTF-8) cannot be sent to other tabs; the editor says so.

## Licence

Apache-2.0, see [LICENSE](LICENSE) and [NOTICE](NOTICE).
