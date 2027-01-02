/// Hosts the editor: a message changes the review (the data layer) or the screen (the model), and the next `Build` draws what they are.
namespace FSharp.Wasm.PlanEditor

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Gui
open FSharp.Gui.Review
open FSharp.Wasm.Server
open FSharp.Wasm.Edit
open FSharp.Wasm.Review
open FSharp.Wasm.Store
open FSharp.Wasm.Documents
open FSharp.Wasm.Data
open FSharp.Wasm.Info

/// What the editor asks of its host.
type Effects =
    { /// Where the documents are kept.
      Store: Store
      /// Milliseconds since 1970.
      Now: unit -> int64
      /// Gives the person a file: its name, its type and its bytes.
      Download: string -> string -> byte[] -> unit
      /// Asks for a file of these endings: its name and its text reach the callback, later; never when the dialog is cancelled.
      /// Ask for a file (name, content), the accepted endings first.
      Pick: string -> (string -> byte[] -> unit) -> unit
      Copy: string -> unit
      /// The text of the clipboard, "" when it cannot be read.
      Read: (string -> unit) -> unit
      /// The pictures the host can show.
      Pictures: IPictures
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
          Pictures = NoPictures.instance
          Join = fun _ _ -> { Post = ignore; Close = ignore } }

/// The editor a key or a typed text goes to.
type private Field =
    | Document
    | Box

type App(text: ITextEngine, effects: Effects) =
    let mutable model = Model.start [| "" |]
    let mutable version = 0
    // the list of documents is the workspace's, which is made below
    let mutable listed : unit -> ProjectMeta list = fun () -> []
    let library = PlanLibrary(effects.Store, (fun () -> listed ()), fun () -> version <- version + 1)
    let caches = Caches(text, PlanPictures.guarded effects.Pictures (fun () -> model.Allowed), library)
    let toasts = Toast.Timer 2600.0f

    let notify (t: string) =
        model <- { model with Toast = ValueSome t }
        version <- version + 1

    /// Another place changed the document: the caret, the selection and a comment being written stay on their text.  A revision that waits was read against a text that is no more.
    let remoted (review: Review) =
        let lines = review.Lines
        let buffer = model.Text.Buffer
        let carry = Editing.carry (Diff.splices buffer.Lines lines)
        caches.Source.Reflow lines
        let waiting = model.Answer.IsSome
        model <-
            { model with
                Text = { model.Text with Buffer = { Lines = lines; Anchor = carry buffer.Anchor; Caret = carry buffer.Caret }; Goal = ValueNone }
                Panel = Panel.carried carry model.Panel
                Answer = None }
        version <- version + 1
        if waiting then notify "Changed in another tab: paste the answer again"

    let documents =
        Workspace<Review>(
            PlanDocuments.kind effects.Now, effects.Store, effects.Now, effects.Join,
            (fun (review: Review) ->
                library.Forget()
                model <- Model.opened review.Lines model
                version <- version + 1),
            remoted,
            notify)

    do
        listed <- fun () -> documents.Documents
        documents.Start()

    let review () = documents.Document

    /// The document as it goes to paper or to Word: gives `write` its title and the elements of its text, with what it embeds.
    let paper (write: string -> Element -> unit) =
        let name, _, content = Outputs.render Markdown (review ()).Snapshot
        let title = if name.EndsWith ".md" then name.Substring(0, name.Length - 3) else name
        library.Whole((review ()).Name, MarkdownElement.read content, write title)

    let reviser () =
        let seconds = effects.Now () / 1000L
        let pad (v: int64) = (if v < 10L then "0" else "") + string v
        { Author = "Plan editor"
          Date = Dates.iso (int (seconds / 86400L)) + "T" + pad (seconds / 3600L % 24L) + ":" + pad (seconds / 60L % 60L) + ":" + pad (seconds % 60L) + "Z" }

    let field () : Field voption =
        match model.Ui.Focus with
        | Some Panel.Box when model.Panel.Composer.IsSome && model.Area = Write -> ValueSome Box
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

    /// The document's editor changed: a splice of it goes into the review — typed ones join into one step to undo, the others (`label`) are steps of their own.
    let edited (label: string voption) (next: Editing, splice: Splice voption) =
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
            match model.Panel.Composer with
            | Some c -> ValueSome c.Text
            | None -> ValueNone

    let change (label: string voption) (where: Field) (edit: Buffer -> Keyed) =
        match where with
        | Document -> edited label (Editing.apply model.Text (edit model.Text.Buffer))
        | Box -> model <- { model with Panel = Panel.edit caches.Panel edit model.Panel }

    /// The document was changed from outside the editor (undo, a comment, a revision).
    let refresh () = show (Editing.follow (review ()).Lines model.Text)

    let place (p: Pos) (extend: bool) (b: Buffer) = Buffer.moveTo p extend b

    let reveal (c: Comment) =
        match c.Passage with
        | Some r ->
            (review ()).Seal()
            show { model.Text with Buffer = place r.From false model.Text.Buffer; Goal = ValueNone }
        | None -> ()

    let reveal (p: Pos) =
        (review ()).Seal()
        show { model.Text with Buffer = place p false model.Text.Buffer; Goal = ValueNone }

    /// What the comments column asks of the editor around it.
    let asked (effect: PanelEffect) =
        match effect with
        | Writing -> model <- { model with Area = Write; Palette = None }
        | Reveal p -> reveal p
        | FocusBox -> model <- { model with Ui = focus Panel.Box }
        | FocusText -> model <- { model with Ui = focus "source" }
        | Say t -> notify t

    let panel (msg: PanelMsg) =
        let next, wanted = Panel.update caches.Panel (review ()) effects.Now msg model.Panel
        model <- { model with Panel = next }
        List.iter asked wanted

    let answered (answer: string) =
        match Response.read (review ()).Snapshot answer with
        // what had the focus gives it up: Enter is the dialog's
        | Ok r -> model <- { model with Answer = Some r; Area = Write; Palette = None; Ui = { model.Ui with Focus = None } }
        | Error e -> notify e

    let apply (r: Response) (requestedOnly: bool) =
        Response.apply (review ()) requestedOnly (effects.Now()) r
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

    /// Where the Word file a document came from is kept.
    let wordKey (name: string) = "word/" + name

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
    member _.Review : Review = review ()
    member _.Documents = documents.Documents
    member _.SaveState = documents.State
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
        | LoadPictures ->
            let waiting = PlanPictures.waiting model.Allowed (caches.Shown((review ()).Name, model.Text.Buffer.Lines))
            model <- { model with Allowed = Set.union model.Allowed (Set.ofList waiting) }
        | Follow link ->
            match Names.find link (caches.Elements.Get model.Text.Buffer.Lines) with
            | Some { Origin = ValueSome o } ->
                this.Dispatch(Place({ Line = o.Line; Col = 0 }, false, true))
                model <- { model with PreviewScroll = max 0.0f (caches.Preview.YOf o.Line - 12.0f) }
            | _ -> notify ("Nothing here is named " + link)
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
        | Comments m -> panel m
        | Cancel ->
            if model.Help then model <- { model with Help = false }
            elif model.Answer.IsSome then model <- { model with Answer = None }
            elif model.Panel.Composer.IsSome then model <- { model with Panel = { model.Panel with Composer = None }; Ui = focus "source" }
            elif model.Drawer then model <- { model with Drawer = false }
            elif model.Area <> Write then model <- { model with Area = Write }
            else model <- { model with Panel = { model.Panel with Selected = 0 } }
        | NewDocument ->
            PlanDocuments.add documents "Plan" "# New plan\n\n"
            model <- { model with Area = Write; Ui = focus "source" }
        | OpenDocument id ->
            documents.Open id
            model <- { model with Area = Write; Ui = focus "source" }
        | RemoveDocument id ->
            documents.Remove id
            notify "Document deleted"
        | ImportFile ->
            let endings = String.concat "," (importEndings :: List.map fst documentReaders)
            effects.Pick endings (fun name content ->
                match readerOf name with
                | Some read -> this.Dispatch(ImportedDocument(name, content, read content))
                | None -> this.Dispatch(Imported(name, textOf content)))
        | Imported(name, content) ->
            PlanDocuments.add documents (titleOf name) content
            model <- { model with Area = Write; Ui = focus "source" }
            notify ("Opened " + name)
        | ImportedDocument(name, content, result) ->
            match result with
            | Ok document ->
                PlanDocuments.import documents (titleOf name) document
                // a Word file is kept, so that the revision can go back into it
                if name.ToLowerInvariant().EndsWith ".docx" then
                    effects.Store.Save (wordKey (review ()).Name) (Base64.encode content) (function
                        | Ok() -> ()
                        | Error e -> notify ("The Word file is not kept: " + e))
                model <- { model with Area = Write; Ui = focus "source" }
                notify (
                    match document.Remarks.Length with
                    | 0 -> "Imported " + name
                    | 1 -> "Imported " + name + " with 1 comment"
                    | n -> "Imported " + name + " with " + string n + " comments")
            | Error e -> notify (name + " could not be read: " + e)
        | DownloadDocument -> this.Dispatch(SaveOutput Markdown)
        | DownloadPdf ->
          paper (fun title document ->
            let pdf = PdfWrite.renderArranged DocumentDiagram.arrange (fun _ _ _ -> ValueNone) title (Flow.Setting.numbered Flow.Setting.a4) PdfWrite.inlined document
            effects.Download (title + ".pdf") "application/pdf" pdf
            notify ("Downloaded " + title + ".pdf"))
        | DownloadWeb ->
          paper (fun title document ->
            effects.Download (title + ".html") "text/html" (System.Text.Encoding.UTF8.GetBytes(HtmlWrite.page title document))
            notify ("Downloaded " + title + ".html"))
        | DownloadWord ->
          paper (fun title document ->
            let file = title + ".docx"
            let give (bytes: byte[]) (how: string) =
                effects.Download file "application/vnd.openxmlformats-officedocument.wordprocessingml.document" bytes
                notify ("Downloaded " + file + how)
            effects.Store.Load (wordKey (review ()).Name) (fun kept ->
                let original = match kept with Ok(Some text) -> Base64.decode text | _ -> None
                match original |> Option.map (fun o -> DocxWrite.revise (reviser ()) o document) with
                | Some(Ok bytes) -> give bytes " with the changes tracked"
                | _ -> give (DocxWrite.write title PdfWrite.inlined document) ""))
        | CopyOutput output ->
            let _, _, content = Outputs.render output (review ()).Snapshot
            effects.Copy content
            notify (Outputs.title output + " copied")
        | SaveOutput output ->
            let name, mime, content = Outputs.render output (review ()).Snapshot
            effects.Download name mime (System.Text.Encoding.UTF8.GetBytes content)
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
                match where with
                | Box ->
                    match model.Panel.Composer with
                    | Some { Target = Title } when key = "Enter" -> this.Dispatch(Comments Submit)
                    | _ ->
                        match Panel.key caches.Panel model.Ui.Shift key model.Panel with
                        | Some next -> model <- { model with Panel = next }
                        | None -> command ()
                | Document ->
                    let page = max 1 (int (caches.SourceHeight / caches.Source.RowHeight) - 1)
                    match Editing.key caches.Source page model.Ui.Shift key model.Text with
                    | Some result -> edited ValueNone result
                    | None -> command ()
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
    member _.Tick(nowMs: float) = documents.Tick nowMs

    /// Save now (the page is being left).
    member _.Flush() = documents.Flush()

    /// The scene of the current state for a window of `size`; `time` (milliseconds) drives the caret and the life of a toast.
    member this.Build(time: float32, size: Vec2) : Scene =
        if toasts.Expired(model.Toast, time) then model <- { model with Toast = ValueNone }
        let screen =
            { Ui = this.Ui time; Model = model; Review = review (); Caches = caches
              Documents = documents.Documents; Current = documents.Current; State = documents.State }
        View.view screen size (fun () ->
            let _, _, content = Outputs.render model.Output (review ()).Snapshot
            content)
