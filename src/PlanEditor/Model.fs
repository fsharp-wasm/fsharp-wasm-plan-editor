/// What the screen shows of a review that is being worked on.  The text and its comments are not here: they are the `Review` of the session (the data layer); this is what would be lost without harm.
namespace FSharp.Wasm.PlanEditor

open FSharp.Wasm.Documents
open FSharp.Gui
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

/// The comments that are listed.
type Filter =
    | Pending
    | Everything
    | Resolved

/// What the person is writing into the box.
type Target =
    | OnPassage of Passage option
    | Change of comment: int
    | Respond of comment: int
    | Title

/// A text that is edited: the caret, the scroll, and the x that Up and Down keep.
type Editing = { Buffer: Buffer; Scroll: float32; Goal: float32 voption }

type Composer = { Target: Target; Kind: Kind; Text: Editing }

/// The forms a review is handed out in.
type Output =
    | Bundle
    | Instructions
    | Annotated
    | Markdown
    | Backup

type Model =
    { Area: Area
      Mode: Mode
      Text: Editing
      PreviewScroll: float32
      /// the share of the source in the split view, and of the text next to the comments
      Split: float32
      Side: float32
      /// listed as a tree under the headings, or in the order of the text
      ByHeading: bool
      Filter: Filter
      /// the rows of the tree that are not as they start (a heading starts open, the replies of a comment closed)
      Toggled: Set<string>
      TreeFirst: int
      /// the comment that is looked at, 0 for none
      Selected: int
      CardScroll: float32
      Composer: Composer option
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
      Ui: UiState }

module Editing =

    let start (lines: string[]) : Editing = { Buffer = Buffer.create lines; Scroll = 0.0f; Goal = ValueNone }

    let text (e: Editing) : string = Lines.toText e.Buffer.Lines

    /// What `Buffer` says of a key or a text, as the next state and the splice it made.
    let apply (e: Editing) (keyed: Keyed) : Editing * Splice voption =
        match keyed with
        | Moved b -> { e with Buffer = b; Goal = ValueNone }, ValueNone
        | Changed(b, s) -> { e with Buffer = b; Goal = ValueNone }, ValueSome s

    /// A key in an editor: Up, Down and the pages walk the rows the text is wrapped into, every other key is the buffer's.  `None` is a key that is no editing key.
    let key (flow: TextFlow) (page: int) (shift: bool) (name: string) (e: Editing) : (Editing * Splice voption) option =
        let vertical (delta: int) =
            let goal = match e.Goal with ValueSome g -> g | ValueNone -> flow.X e.Buffer.Caret
            Some({ e with Buffer = Buffer.moveTo (flow.Vertical(e.Buffer.Caret, goal, delta)) shift e.Buffer; Goal = ValueSome goal }, ValueNone)
        match name with
        | "Up" -> vertical -1
        | "Down" -> vertical 1
        | "PageUp" -> vertical -page
        | "PageDown" -> vertical page
        | _ -> Buffer.key shift name e.Buffer |> Option.map (apply e)

    /// Where a place of the text is after splices that someone else made.
    let carry (splices: Splice list) (p: Pos) : Pos = splices |> List.fold (fun p s -> Splice.move false s p) p

    /// The text was changed by someone else (undo, a revision): the caret goes to where the first change ends.
    let follow (lines: string[]) (e: Editing) : Editing =
        let caret =
            match List.tryLast (Diff.splices e.Buffer.Lines lines) with
            | Some s -> Splice.endOf s.From s.Text
            | None -> e.Buffer.Caret
        { e with Buffer = Buffer.moveTo caret false (Buffer.create lines); Goal = ValueNone }

module Model =

    let start (lines: string[]) : Model =
        { Area = Write; Mode = Both; Text = Editing.start lines; PreviewScroll = 0.0f; Split = 0.5f; Side = 0.68f; ByHeading = true; Filter = Pending
          Toggled = Set.empty; TreeFirst = 0; Selected = 0; CardScroll = 0.0f; Composer = None; Palette = None; Help = false; Output = Bundle; OutputScroll = 0.0f
          Answer = None; Picked = ""; Collapsed = true; Drawer = false; Toast = ValueNone; Ui = UiState.empty }

    /// Another document: what was about the last one is gone, how the person likes the screen stays.
    let opened (lines: string[]) (m: Model) : Model =
        { start lines with
            Mode = m.Mode; Split = m.Split; Side = m.Side; ByHeading = m.ByHeading; Filter = m.Filter; Collapsed = m.Collapsed; Area = m.Area; Ui = m.Ui; Toast = m.Toast; Picked = m.Picked }

    let visible (f: Filter) (comments: Comment list) : Comment list =
        match f with
        | Everything -> comments
        | Pending -> comments |> List.filter (fun c -> c.Status = Open)
        | Resolved -> comments |> List.filter (fun c -> c.Status <> Open)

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
    | InsertText of string
    | Undo
    | Redo
    | CopyText
    | CutText
    | PasteText
    // the comments
    | Compose of Target
    | ComposePlace of Pos * extend: bool
    | ComposeSelect of Pos * Pos
    | Submit
    | Cancel
    | Select of comment: int
    | Step of int
    | Jump of line: int
    | SetStatus of comment: int * Status
    | ToggleDone of comment: int
    | Delete of comment: int
    // the documents
    | NewDocument
    | OpenDocument of string
    | RemoveDocument of string
    | ImportFile
    | Imported of name: string * text: string
    /// a Word or PDF document that was chosen, as it was read
    | ImportedDocument of name: string * result: Result<Document, string>
    | DownloadDocument
    // to the model of language and back
    | CopyOutput of Output
    | SaveOutput of Output
    | PasteAnswer
    | AnswerFile
    | AnswerText of string
    | Apply of requestedOnly: bool
    | Notify of string
