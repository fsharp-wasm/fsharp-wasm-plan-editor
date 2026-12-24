/// Hosts the editor: a message changes the review (the data layer) or the screen (the model), and the next `Build` draws what they are.
namespace FSharp.Wasm.PlanEditor

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Gui
open FSharp.Wasm.Edit
open FSharp.Wasm.Review
open FSharp.Wasm.Store
open FSharp.Wasm.Documents

/// What the editor asks of its host.
type Effects =
    { /// Where the documents are kept.
      Store: Store
      /// Milliseconds since 1970.
      Now: unit -> int64
      /// Gives the person a file: its name, its type and its text.
      Download: string -> string -> string -> unit
      /// Asks for a file of these endings: its name and its text reach the callback, later; never when the dialog is cancelled.
      /// Ask for a file (name, content), the accepted endings first.
      Pick: string -> (string -> byte[] -> unit) -> unit
      Copy: string -> unit
      /// The text of the clipboard, "" when it cannot be read.
      Read: (string -> unit) -> unit
      /// The way to the other places (tabs) that have the document of a name open: what they post reaches the callback.
      Join: string -> (byte[] -> unit) -> Link }

module Effects =
    /// Nothing outside the process: documents in memory, a clock that counts its questions, a clipboard of its own.
    let memory () : Effects =
        let mutable time = 0L
        let mutable clipboard = ""
        { Store = Store.memory ()
          Now = fun () ->
            time <- time + 1000L
            time
          Download = fun _ _ _ -> ()
          Pick = fun _ _ -> ()
          Copy = fun t -> clipboard <- t
          Read = fun k -> k clipboard
          Join = fun _ _ -> { Post = ignore; Close = ignore } }

/// The editor a key or a typed text goes to.
type private Field =
    | Document
    | Box

type App(text: ITextEngine, effects: Effects) =
    let caches = Caches text
    let mutable model = Model.start [| "" |]
    let mutable version = 0
    let mutable toastSeen : (string * float32) voption = ValueNone

    let notify (t: string) =
        model <- { model with Toast = ValueSome t }
        version <- version + 1

    /// Another place changed the document: the caret, the selection and a comment being written stay on their text.  A revision that waits was read against a text that is no more.
    let remoted (review: Review) =
        let lines = review.Lines
        let buffer = model.Text.Buffer
        let carry = Editing.carry (Diff.splices buffer.Lines lines)
        caches.Source.Reflow lines
        let composer =
            model.Composer
            |> Option.map (fun c ->
                match c.Target with
                | OnPassage(Some r) -> { c with Target = OnPassage(Some { From = carry r.From; To = carry r.To }) }
                | _ -> c)
        let waiting = model.Answer.IsSome
        model <-
            { model with
                Text = { model.Text with Buffer = { Lines = lines; Anchor = carry buffer.Anchor; Caret = carry buffer.Caret }; Goal = ValueNone }
                Composer = composer
                Answer = None }
        version <- version + 1
        if waiting then notify "Changed in another tab: paste the answer again"

    let session =
        Session(
            effects.Store, effects.Now, effects.Join,
            (fun (review: Review) ->
                model <- Model.opened review.Lines model
                version <- version + 1),
            remoted,
            notify)

    do session.Start()

    let review () = session.Review

    let field () : Field voption =
        match model.Ui.Focus with
        | Some "composer" when model.Composer.IsSome && model.Area = Write -> ValueSome Box
        | Some "source" when model.Area = Write -> ValueSome Document
        | _ -> ValueNone

    let focus (id: string) = { model.Ui with Focus = Some id }

    /// The scroll of the preview that shows a line of the source, when it does not already.
    let previewAt (line: int) (scroll: float32) : float32 =
        let y = caches.Preview.YOf line
        if y >= scroll && y <= scroll + caches.PreviewHeight - 60.0f then scroll
        else max 0.0f (y - caches.PreviewHeight * 0.3f)

    /// The document's editor in a new state: the caret is kept in sight in both panes.
    let show (next: Editing) =
        let lines = next.Buffer.Lines
        caches.Source.Reflow lines
        let caret = next.Buffer.Caret
        model <-
            { model with
                Text = { next with Scroll = caches.Source.Reveal(caret, next.Scroll, caches.SourceHeight) }
                PreviewScroll = previewAt caret.Line model.PreviewScroll }

    /// An editor changed: a splice of the document goes into the review — typed ones join into one step to undo, the others (`label`) are steps of their own.
    let edited (where: Field) (label: string voption) (next: Editing, splice: Splice voption) =
        match where with
        | Box ->
            caches.Box.Reflow next.Buffer.Lines
            let scrolled = { next with Scroll = caches.Box.Reveal(next.Buffer.Caret, next.Scroll, 104.0f) }
            model <- { model with Composer = model.Composer |> Option.map (fun c -> { c with Text = scrolled }) }
        | Document ->
            match splice with
            | ValueSome s ->
                match label with
                | ValueSome l -> (review ()).Splice(l, [ s ])
                | ValueNone -> (review ()).Type s
            | ValueNone -> (review ()).Seal()
            show { next with Buffer = { next.Buffer with Lines = (review ()).Lines } }

    let editing (where: Field) : Editing voption =
        match where with
        | Document -> ValueSome model.Text
        | Box ->
            match model.Composer with
            | Some c -> ValueSome c.Text
            | None -> ValueNone

    let change (label: string voption) (where: Field) (edit: Buffer -> Keyed) =
        match editing where with
        | ValueSome e -> edited where label (Editing.apply e (edit e.Buffer))
        | ValueNone -> ()

    /// The document was changed from outside the editor (undo, a comment, a revision).
    let refresh () = show (Editing.follow (review ()).Lines model.Text)

    let place (p: Pos) (extend: bool) (b: Buffer) = Buffer.moveTo p extend b

    let reveal (c: Comment) =
        match c.Passage with
        | Some r ->
            (review ()).Seal()
            show { model.Text with Buffer = place r.From false model.Text.Buffer; Goal = ValueNone }
        | None -> ()

    /// Look at a comment: its passage, its card and its row of the tree.
    let select (ui: Ui<Msg>) (id: int) =
        match (review ()).TryComment id with
        | Some c ->
            model <- { model with Selected = id; CardScroll = 0.0f; Area = Write; Composer = None }
            reveal c
            let rows = Tree.rows (Panels.isOpen model) (Panels.roots { Ui = ui; Model = model; Review = review (); Caches = caches; Documents = []; Current = ""; State = Clean } 360.0f)
            let at = Tree.indexOf rows ("c" + string id)
            model <- { model with TreeFirst = Tree.reveal model.TreeFirst caches.TreeCount at }
        | None -> ()

    let compose (target: Target) =
        let comment =
            match target with
            | Change id -> (review ()).TryComment id
            | _ -> None
        let initial =
            match target, comment with
            | _, Some c -> c.Body
            | Title, _ -> (review ()).Name
            | _ -> ""
        let e = Editing.start (Lines.ofText initial)
        let box = { Target = target; Kind = (match comment with Some c -> c.Kind | None -> Kind.Change); Text = { e with Buffer = Buffer.moveTo (Lines.last e.Buffer.Lines) false e.Buffer } }
        model <- { model with Composer = Some box; Area = Write; Palette = None; Ui = focus "composer" }

    let submit (c: Composer) =
        let body = (Editing.text c.Text).Trim()
        let done' (selected: int) (toast: string) =
            model <- { model with Composer = None; Selected = selected; CardScroll = 0.0f; Ui = focus "source"; Toast = ValueSome toast }
        // removing and keeping say what they ask for; the other kinds need the words
        let said =
            match c.Target, c.Kind, body with
            | OnPassage _, Kind.Remove, "" -> "Remove this."
            | OnPassage _, Kind.Keep, "" -> "Keep this as it is."
            | _ -> body
        if said = "" then notify "Write what should be done first"
        else
            let r = review ()
            match c.Target with
            | OnPassage passage -> done' (r.Add(passage, c.Kind, said, You, effects.Now())) "Comment added"
            | Change id ->
                r.SetBody(id, said)
                r.SetKind(id, c.Kind)
                done' id "Comment saved"
            | Respond id ->
                r.Reply(id, You, said, effects.Now())
                done' id "Reply added"
            | Title ->
                r.Rename((Lines.ofText said).[0])
                done' model.Selected "Renamed"

    let answered (answer: string) =
        match Response.read (review ()).Snapshot answer with
        // what had the focus gives it up: Enter is the dialog's
        | Ok r -> model <- { model with Answer = Some r; Area = Write; Palette = None; Ui = { model.Ui with Focus = None } }
        | Error e -> notify e

    let apply (r: Response) (requestedOnly: bool) =
        let splices =
            if requestedOnly then r.Splices |> List.filter (fun s -> not (List.contains s r.Unrequested))
            else r.Splices
        let resolved = r.Verdicts |> List.choose (fun v -> if v.Outcome = Applied then Some v.Id else None)
        (review ()).Revise(splices, r.Answers, resolved, Ai, effects.Now())
        model <- { model with Answer = None }
        refresh ()
        notify ("Applied; Ctrl+Z takes it back")

    let toggleTask (line: int) =
        let lines = (review ()).Lines
        if line >= 0 && line < lines.Length then
            let s = lines.[line]
            let at = s.IndexOf "["
            if at >= 0 && at + 2 < s.Length && s.[at + 2] = ']' then
                let mark = if s.[at + 1] = ' ' then "x" else " "
                (review ()).Splice("task", [ { From = { Line = line; Col = at + 1 }; To = { Line = line; Col = at + 2 }; Text = mark } ])
                model <- { model with Text = { model.Text with Buffer = { model.Text.Buffer with Lines = (review ()).Lines } } }

    let importEndings = ".md,.markdown,.txt,.json"

    /// Documents of others, read as Markdown with what was written beside them.
    let documentReaders = [ ".docx", Docx.read; ".pdf", Pdf.read ]

    let readerOf (name: string) =
        documentReaders |> List.tryFind (fun (ending, _) -> name.ToLowerInvariant().EndsWith ending) |> Option.map snd

    /// A file that is text, as text: UTF-8, without a byte order mark.
    let textOf (content: byte[]) =
        let text = System.Text.Encoding.UTF8.GetString content
        if text.Length > 0 && text.[0] = '\uFEFF' then text.Substring 1 else text

    let titleOf (name: string) =
        let dot = name.LastIndexOf '.'
        if dot > 0 then name.Substring(0, dot) else name

    member _.Model = model
    member _.Review : Review = session.Review
    member _.Documents = session.Documents
    member _.SaveState = session.State
    member _.Caches = caches
    member _.Version = version
    member _.Animating = model.Toast.IsSome

    member this.Ui(time: float32) : Ui<Msg> =
        { Theme = Theme.dark; Text = text; State = model.Ui; Time = time; Lift = UiMsg; Send = this.Dispatch }

    member this.Dispatch(msg: Msg) =
        version <- version + 1
        match msg with
        | UiMsg u -> model <- { model with Ui = UiState.update model.Ui u }
        | Set f -> model <- f model
        | Key k -> this.Press k
        | Chord c -> this.Press c
        | Typed t -> this.Type t
        | Place(p, extend, fromPreview) ->
            (review ()).Seal()
            let next = { model.Text with Buffer = place p extend model.Text.Buffer; Goal = ValueNone }
            if fromPreview then show next
            else model <- { model with Text = next; PreviewScroll = previewAt next.Buffer.Caret.Line model.PreviewScroll }
        | PickRange(a, z) ->
            (review ()).Seal()
            let b = model.Text.Buffer |> place a false |> place z true
            model <- { model with Text = { model.Text with Buffer = b; Goal = ValueNone } }
        | ScrollSource scroll ->
            let rows = caches.Source.Rows
            let top = if rows.Length = 0 then 0 else max 0 (min (rows.Length - 1) (int (scroll / caches.Source.RowHeight)))
            let follow =
                if model.Mode = Both && rows.Length > 0 then (if scroll <= 0.0f then 0.0f else caches.Preview.YOf rows.[top].Line)
                else model.PreviewScroll
            model <- { model with Text = { model.Text with Scroll = scroll }; PreviewScroll = follow }
        | ToggleTask line -> toggleTask line
        | InsertText t ->
            match field () with
            | ValueSome f -> change (ValueSome "paste") f (Buffer.replace t)
            | ValueNone -> ()
        | Undo -> if field () <> ValueSome Box && (review ()).Undo() then refresh ()
        | Redo -> if field () <> ValueSome Box && (review ()).Redo() then refresh ()
        | CopyText -> this.Copy() |> ignore
        | CutText ->
            if this.Copy() then
                match field () with
                | ValueSome f -> change (ValueSome "cut") f (Buffer.replace "")
                | ValueNone -> ()
        | PasteText -> effects.Read(fun t -> if t <> "" then this.Dispatch(InsertText t))
        | Compose target -> compose target
        | ComposePlace(p, extend) -> change ValueNone Box (place p extend >> Moved)
        | ComposeSelect(a, z) -> change ValueNone Box (place a false >> place z true >> Moved)
        | Submit ->
            match model.Composer with
            | Some c -> submit c
            | None -> ()
        | Cancel ->
            if model.Help then model <- { model with Help = false }
            elif model.Answer.IsSome then model <- { model with Answer = None }
            elif model.Composer.IsSome then model <- { model with Composer = None; Ui = focus "source" }
            elif model.Drawer then model <- { model with Drawer = false }
            elif model.Area <> Write then model <- { model with Area = Write }
            else model <- { model with Selected = 0 }
        | Select id -> select (this.Ui 0.0f) id
        | Step delta ->
            let listed = Model.visible model.Filter (review ()).Comments |> List.map (fun c -> c.Id) |> Array.ofList
            if listed.Length > 0 then
                let next =
                    match Array.tryFindIndex (fun i -> i = model.Selected) listed with
                    | Some i -> ((i + delta) % listed.Length + listed.Length) % listed.Length
                    | None -> if delta > 0 then 0 else listed.Length - 1
                select (this.Ui 0.0f) listed.[next]
        | Jump line ->
            (review ()).Seal()
            model <- { model with Ui = focus "source"; Area = Write }
            show { model.Text with Buffer = place { Line = line; Col = 0 } false model.Text.Buffer; Goal = ValueNone }
        | ToggleDone id ->
            match (review ()).TryComment id with
            | Some c -> (review ()).SetStatus(id, (if c.Status = Done then Open else Done))
            | None -> ()
        | SetStatus(id, status) -> (review ()).SetStatus(id, status)
        | Delete id ->
            (review ()).Delete id
            model <- { model with Selected = 0 }
        | NewDocument ->
            session.New("Plan", "# New plan\n\n")
            model <- { model with Area = Write; Ui = focus "source" }
        | OpenDocument id ->
            session.Open id
            model <- { model with Area = Write; Ui = focus "source" }
        | RemoveDocument id ->
            session.Remove id
            notify "Document deleted"
        | ImportFile ->
            let endings = String.concat "," (importEndings :: List.map fst documentReaders)
            effects.Pick endings (fun name content ->
                match readerOf name with
                | Some read -> this.Dispatch(ImportedDocument(name, read content))
                | None -> this.Dispatch(Imported(name, textOf content)))
        | Imported(name, content) ->
            session.New(titleOf name, content)
            model <- { model with Area = Write; Ui = focus "source" }
            notify ("Opened " + name)
        | ImportedDocument(name, result) ->
            match result with
            | Ok document ->
                session.Import(titleOf name, document)
                model <- { model with Area = Write; Ui = focus "source" }
                notify (
                    match document.Remarks.Length with
                    | 0 -> "Imported " + name
                    | 1 -> "Imported " + name + " with 1 comment"
                    | n -> "Imported " + name + " with " + string n + " comments")
            | Error e -> notify (name + " could not be read: " + e)
        | DownloadDocument -> this.Dispatch(SaveOutput Markdown)
        | CopyOutput output ->
            let _, _, content = Outputs.render output (review ()).Snapshot
            effects.Copy content
            notify (Outputs.title output + " copied")
        | SaveOutput output ->
            let name, mime, content = Outputs.render output (review ()).Snapshot
            effects.Download name mime content
            notify ("Downloaded " + name)
        | PasteAnswer -> effects.Read(fun t -> this.Dispatch(AnswerText t))
        | AnswerFile -> effects.Pick importEndings (fun _ content -> this.Dispatch(AnswerText(textOf content)))
        | AnswerText content -> answered content
        | Apply requestedOnly ->
            match model.Answer with
            | Some r -> apply r requestedOnly
            | None -> ()
        | Notify t -> notify t

    /// Put the selection on the clipboard: that of the box when it has the focus, else that of the document.
    member private _.Copy() : bool =
        let where = if field () = ValueSome Box then Box else Document
        match editing where with
        | ValueSome e when Buffer.hasSelection e.Buffer ->
            effects.Copy(Buffer.selected e.Buffer)
            true
        | _ -> false

    /// What a key or a chord does: the palette and a waiting revision take their keys first, then the editor that has the focus, then the commands.
    member private this.Press(key: string) =
        match model.Palette with
        | Some p ->
            match Palette.key model.Ui.Shift EditorCommands.all model key p with
            | PaletteOutcome.Stay next -> model <- { model with Palette = Some next }
            | PaletteOutcome.Close -> model <- { model with Palette = None; Ui = focus "source" }
            | PaletteOutcome.Do msg ->
                model <- { model with Palette = None; Ui = focus "source" }
                this.Dispatch msg
        | None when model.Answer.IsSome ->
            if key = "Enter" || key = "Ctrl+Enter" then this.Dispatch(Apply false)
            elif key = "Escape" then this.Dispatch Cancel
        | None ->
            let command () =
                match Commands.resolve EditorCommands.all model key with
                | Some msg -> this.Dispatch msg
                | None -> ()
            match field () with
            | ValueSome where when not (EditorCommands.isCommand key) ->
                let title = match model.Composer with Some { Target = Title } -> true | _ -> false
                if where = Box && title && key = "Enter" then this.Dispatch Submit
                else
                    let flow, height = if where = Box then caches.Box, 104.0f else caches.Source, caches.SourceHeight
                    let page = max 1 (int (height / flow.RowHeight) - 1)
                    match editing where with
                    | ValueSome e ->
                        match Editing.key flow page model.Ui.Shift key e with
                        | Some result -> edited where ValueNone result
                        | None -> command ()
                    | ValueNone -> command ()
            | _ -> command ()

    member private this.Type(typed: string) =
        match model.Palette with
        | Some p -> model <- { model with Palette = Some(Palette.text typed p) }
        | None when model.Answer.IsSome -> ()
        | None ->
            match field () with
            | ValueSome where -> change ValueNone where (Buffer.replace typed)
            | ValueNone ->
                match Commands.resolve EditorCommands.all model typed with
                | Some msg -> this.Dispatch msg
                | None -> ()

    /// Call it on every frame, before drawing: the document saves itself when it is quiet.
    member _.Tick(nowMs: float) = session.Tick nowMs

    /// Save now (the page is being left).
    member _.Flush() = session.Flush()

    /// The scene of the current state for a window of `size`; `time` (milliseconds) drives the caret and the life of a toast.
    member this.Build(time: float32, size: Vec2) : Scene =
        (match model.Toast with
         | ValueSome t ->
            match toastSeen with
            | ValueSome(seen, at) when seen = t ->
                if time - at > 2600.0f then model <- { model with Toast = ValueNone }
            | _ -> toastSeen <- ValueSome(t, time)
         | ValueNone -> toastSeen <- ValueNone)
        let screen =
            { Ui = this.Ui time; Model = model; Review = session.Review; Caches = caches
              Documents = session.Documents; Current = session.Current; State = session.State }
        View.view screen size (fun () ->
            let _, _, content = Outputs.render model.Output session.Review.Snapshot
            content)
