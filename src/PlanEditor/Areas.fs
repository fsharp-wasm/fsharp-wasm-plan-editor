/// The pages beside the text, and what lies over them: the documents, the export, the revision that came back, the keys.
namespace FSharp.Wasm.PlanEditor

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Gui
open FSharp.Wasm.Data
open FSharp.Wasm.Edit
open FSharp.Wasm.Review
open FSharp.Wasm.Store

/// A review in the forms it is handed out in.
module Outputs =

    let all = [ Bundle; Instructions; Annotated; Markdown; Backup ]

    let title (o: Output) : string =
        match o with
        | Bundle -> "Instructions + text"
        | Instructions -> "Instructions"
        | Annotated -> "Marked text"
        | Markdown -> "Markdown"
        | Backup -> "Review file"

    /// The name of the file, its type and its text.
    let render (o: Output) (s: Snapshot) : string * string * string =
        let stem = if s.Name.EndsWith ".md" then s.Name.Substring(0, s.Name.Length - 3) else s.Name
        match o with
        | Bundle -> stem + "-review.md", "text/markdown", Export.bundle s
        | Instructions -> stem + "-instructions.md", "text/markdown", Export.instructions s
        | Annotated -> stem + "-annotated.md", "text/markdown", Export.annotated s
        | Markdown -> stem + ".md", "text/markdown", Lines.toText s.Lines
        | Backup -> stem + ".review.json", "application/json", Codec.encode s

module Areas =

    let private Pad = 16.0f

    let documents (s: Screen) (width: float32) (height: float32) : Scene =
        let ui = s.Ui
        let th = ui.Theme
        let picked = if s.Documents |> List.exists (fun d -> d.Id = s.Model.Picked) then s.Model.Picked else s.Current
        let actions, actionsHeight =
            Screen.buttons ui (width - Pad * 2.0f)
                [ "docs/open", Button.Primary, "Open", OpenDocument picked
                  "docs/new", Button.Secondary, "New", NewDocument
                  "docs/file", Button.Secondary, "Open file…", ImportFile
                  "docs/remove", Button.Ghost, "Delete", RemoveDocument picked ]
        let top = 48.0f + actionsHeight + 12.0f
        let count = max 1 (int ((height - top) / Tree.rowHeight ui))
        let nodes =
            [ for d in s.Documents ->
                { Tree.leaf d.Id (Screen.ellipsis ui th.FontSize (width - 320.0f) (if d.Info = "" || d.Info = d.Name then d.Name else d.Name + " — " + d.Info)) with
                    Detail = string d.Size + (if d.Size = 1 then " comment · " else " comments · ") + Dates.stamp d.Modified } ]
        let first = Tree.reveal 0 count (s.Documents |> List.tryFindIndex (fun d -> d.Id = picked) |> Option.defaultValue 0)
        let list =
            Tree.view ui "documents" "Documents"
                { Tree.make nodes picked (fun _ -> false)
                    (fun id -> if id = picked then Screen.send s (OpenDocument id) else Screen.set s (fun m -> { m with Picked = id }))
                    ignore
                  with First = first; Count = count; Width = max 200.0f (width - Pad * 2.0f) }
        Group [ shift Pad 16.0f (Screen.label ui 18.0f th.Text "Documents")
                shift Pad 48.0f actions
                shift Pad top list ]

    let export (s: Screen) (text: string) (width: float32) (height: float32) : Scene =
        let ui = s.Ui
        let th = ui.Theme
        let inner = width - Pad * 2.0f
        let kinds, kindsHeight =
            Screen.buttons ui inner
                [ for o in Outputs.all ->
                    "export/" + Outputs.title o, (if o = s.Model.Output then Button.Primary else Button.Secondary), Outputs.title o,
                    Set(fun m -> { m with Output = o; OutputScroll = 0.0f }) ]
        let actions, actionsHeight =
            Screen.buttons ui inner
                [ "export/copy", Button.Primary, "Copy", CopyOutput s.Model.Output
                  "export/save", Button.Secondary, "Download", SaveOutput s.Model.Output
                  "export/paste", Button.Secondary, "Paste the AI's answer", PasteAnswer
                  "export/file", Button.Ghost, "Answer from a file…", AnswerFile ]
        let top = 48.0f + kindsHeight + 12.0f
        let room = max 40.0f (height - top - actionsHeight - 24.0f)
        let lines = s.Caches.Lines.Get text
        let body =
            CodeEditor.view ui "output" "Export"
                { CodeEditor.make s.Caches.Output (Buffer.create lines) with
                    Width = inner; Height = room; Size = 13.0f; Numbers = false; Scroll = s.Model.OutputScroll
                    OnScroll = fun v -> Screen.set s (fun m -> { m with OutputScroll = v }) }
        Group [ shift Pad 16.0f (Screen.label ui 18.0f th.Text "Export the review")
                shift Pad 48.0f kinds
                shift Pad top (Group [ body; rectangle { bounds 0.0f 0.0f inner room; radius 4.0f; stroke th.Border 1.0f; fill Color.Transparent } ])
                shift Pad (top + room + 12.0f) actions ]

    let private verdict (th: Theme) (o: Outcome) : string * Color =
        match o with
        | Applied -> "applied", th.Success
        | Answered -> "answered", th.Indicator
        | Untouched -> "untouched", th.TextMuted
        | Violated -> "violated", th.Danger

    /// What the answer of the model does, comment by comment, before any of it is applied.
    let answer (s: Screen) (window: Vec2) (r: Response) : Scene =
        let ui = s.Ui
        let th = ui.Theme
        let rowH = 24.0f
        let lines = s.Review.Lines
        let oneLine (t: string) = t.Replace("\n", " ↵ ")
        let verdicts =
            [ for v in r.Verdicts ->
                let word, color = verdict th v.Outcome
                let body = match s.Review.TryComment v.Id with Some c -> oneLine c.Body | None -> ""
                color, "C" + string v.Number + "  " + word, body ]
        // whole lines, not the characters that differ: that is what a person can judge
        let unrequested =
            [ for x in r.Unrequested ->
                let after, _ = Lines.apply x lines
                let line (of': string[]) = if x.From.Line < of'.Length then of'.[x.From.Line] else ""
                th.Danger, "line " + string (x.From.Line + 1), "“" + line lines + "” → “" + line after + "”" ]
        let rows = verdicts @ unrequested
        let shown = max 1 (min rows.Length (int ((window.Y - 200.0f) / rowH)))
        let height = 140.0f + float32 shown * rowH + (if rows.Length > shown then rowH else 0.0f)
        let plural (n: int) (word: string) = string n + " " + word + (if n = 1 then "" else "s")
        Screen.dialog ui window "The revision of the AI" 640.0f height (fun () -> ()) (fun w ->
            let row (i: int) (color: Color, head: string, body: string) =
                shift 20.0f (76.0f + float32 i * rowH)
                    (Group [ rectangle { bounds 0.0f 4.0f 8.0f 8.0f; radius 4.0f; fill color }
                             shift 16.0f 0.0f (Screen.label ui 13.0f th.Text head)
                             shift 140.0f 0.0f (Screen.label ui 13.0f th.TextMuted (Screen.ellipsis ui 13.0f (w - 180.0f) body)) ])
            let actions, _ =
                Screen.buttons ui (w - 40.0f)
                    [ "answer/all", Button.Primary, "Apply all", Apply false
                      if not r.Unrequested.IsEmpty then "answer/requested", Button.Secondary, "Apply only what was asked", Apply true
                      "answer/discard", Button.Ghost, "Discard", Cancel ]
            Group [ shift 20.0f 16.0f (Screen.label ui 18.0f th.Text "The revision of the AI")
                    shift 20.0f 46.0f
                        (Screen.label ui 13.0f (if r.Unrequested.IsEmpty then th.TextMuted else th.Danger)
                            (plural r.Splices.Length "change" + " · " + plural r.Unrequested.Length "change" + " nobody asked for"))
                    Group(rows |> List.truncate shown |> List.mapi row)
                    (if rows.Length > shown then shift 36.0f (76.0f + float32 shown * rowH) (Screen.label ui 13.0f th.TextMuted ("and " + string (rows.Length - shown) + " more")) else Empty)
                    shift 20.0f (height - th.ControlHeight - 16.0f) actions ])

    let help (s: Screen) (window: Vec2) : Scene =
        let ui = s.Ui
        let th = ui.Theme
        let rowH = 20.0f
        let groups = Commands.help EditorCommands.groups EditorCommands.all |> List.filter (fun (_, cs) -> not cs.IsEmpty)
        // two columns: the groups go into the shorter one
        let columns =
            groups
            |> List.fold (fun (left, lh: float32, right, rh: float32) (name, cs) ->
                let h = 26.0f + float32 cs.Length * rowH + 10.0f
                if lh <= rh then (name, cs, lh) :: left, lh + h, right, rh
                else left, lh, (name, cs, rh) :: right, rh + h) ([], 0.0f, [], 0.0f)
        let left, lh, right, rh = columns
        let close () = Screen.set s (fun m -> { m with Help = false })
        Screen.dialog ui window "Keyboard shortcuts" 760.0f (max lh rh + 68.0f) close (fun w ->
            let column (x: float32) (items: (string * Command<Model, Msg> list * float32) list) =
                let cw = w * 0.5f - 28.0f
                Group
                    [ for name, cs, y in items ->
                        shift x (52.0f + y)
                            (Group [ yield Screen.label ui 13.0f th.Focus name
                                     for i, c in List.indexed cs do
                                        // "Undo" and "Redo" are the names the glue gives to chords that are listed already
                                        let keys = c.Keys |> List.filter (fun k -> k <> "Undo" && k <> "Redo") |> String.concat "  "
                                        let at = 22.0f + float32 i * rowH
                                        yield shift 0.0f at (Screen.label ui 12.0f th.Text (Screen.ellipsis ui 12.0f (cw - 140.0f) c.Title))
                                        yield shift (cw - Ui.textWidth ui 12.0f keys) at (Screen.label ui 12.0f th.TextMuted keys) ]) ]
            Group [ shift 20.0f 16.0f (Screen.label ui 18.0f th.Text "Keyboard shortcuts")
                    column 20.0f left
                    column (w * 0.5f + 8.0f) right ])
