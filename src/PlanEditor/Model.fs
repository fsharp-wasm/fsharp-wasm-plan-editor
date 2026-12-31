/// What the screen shows of a review that is being worked on.  The text and its comments are not here: they are the `Review` of the workspace (the data layer); this is what would be lost without harm.
namespace FSharp.Wasm.PlanEditor

open FSharp.Wasm.Documents
open FSharp.Gui
open FSharp.Gui.Review
open FSharp.Wasm.Edit
open FSharp.Wasm.Review

type Area =
    | Write
    | Documents
    | Export

/// What of the document is on the screen.
type Mode =
    | Both
    | Source
    | Preview

type Model =
    { Area: Area
      Mode: Mode
      Text: Editing
      PreviewScroll: float32
      /// the share of the source in the split view, and of the text next to the comments
      Split: float32
      Side: float32
      /// the comments column
      Panel: Panel
      Palette: PaletteState option
      Help: bool
      Output: Output
      OutputScroll: float32
      /// a revision that came back and waits for the person
      Answer: Response option
      /// the document that is picked in the list
      Picked: string
      Collapsed: bool
      Drawer: bool
      Toast: string voption
      /// the addresses of elsewhere the person let pictures be fetched from, for as long as the page is open
      Allowed: Set<string>
      Ui: UiState }

module Model =

    let start (lines: string[]) : Model =
        { Area = Write; Mode = Both; Text = Editing.start lines; PreviewScroll = 0.0f; Split = 0.5f; Side = 0.68f; Panel = Panel.start; Palette = None; Help = false
          Output = Bundle; OutputScroll = 0.0f; Answer = None; Picked = ""; Collapsed = true; Drawer = false; Toast = ValueNone; Allowed = Set.empty; Ui = UiState.empty }

    /// Another document: what was about the last one is gone, how the person likes the screen stays.
    let opened (lines: string[]) (m: Model) : Model =
        { start lines with
            Mode = m.Mode; Split = m.Split; Side = m.Side; Panel = Panel.opened m.Panel; Collapsed = m.Collapsed; Area = m.Area; Ui = m.Ui; Toast = m.Toast; Picked = m.Picked; Allowed = m.Allowed }

type Msg =
    | UiMsg of UiMsg
    /// a key, a typed text, a chord: read by what has the focus
    | Key of string
    | Typed of string
    | Chord of string
    /// what changes only the screen
    | Set of (Model -> Model)
    // the text
    | Place of Pos * extend: bool * fromPreview: bool
    | PickRange of Pos * Pos
    | ScrollSource of float32
    | ToggleTask of line: int
    /// a link to a part of the document: `#name`
    | Follow of link: string
    | LoadPictures
    | InsertText of string
    | Undo
    | Redo
    | CopyText
    | CutText
    | PasteText
    // the comments
    | Comments of PanelMsg
    | Cancel
    // the documents
    | NewDocument
    | OpenDocument of string
    | RemoveDocument of string
    | ImportFile
    | Imported of name: string * text: string
    /// a Word or PDF document that was chosen, as it was read
    | ImportedDocument of name: string * content: byte[] * result: Result<Document, string>
    | DownloadDocument
    /// the plan as paper: set by the layout of the preview, its headings as bookmarks
    | DownloadPdf
    /// the plan as Word: into the file it came from as tracked changes, or a new one
    | DownloadWord
    /// the plan as one web page: nothing to install to read it
    | DownloadWeb
    // to the model of language and back
    | CopyOutput of Output
    | SaveOutput of Output
    | PasteAnswer
    | AnswerFile
    | AnswerText of string
    | Apply of requestedOnly: bool
    | Notify of string
