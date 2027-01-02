/// Headless session test of the plan editor: a scripted session runs through the real hit tester and key path, the scenes are rendered by the software renderer, and the review and the model
/// are checked after each step.  Exit code 1 when a check fails.  `dotnet run --project tests/PlanEditor.Session -- [out-dir]` writes the screenshots to out-dir.
module FSharp.Wasm.PlanEditor.Session.Program

open System
open System.IO
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.Render
open FSharp.Graphics.Host
open FSharp.Gui
open FSharp.Gui.Review
open FSharp.Wasm.Edit
open FSharp.Wasm.Review
open FSharp.Wasm.Server
open FSharp.Wasm.Store
open FSharp.Wasm.PlanEditor

let private white = Color.rgba 255uy 255uy 255uy 255uy

[<EntryPoint>]
let main argv =
    let out = if argv.Length > 0 then argv.[0] else Path.Combine(Path.GetTempPath(), "plan-editor-shots")
    Directory.CreateDirectory out |> ignore
    let fonts = FontLocator.loadDefault ()
    let text = GlyphAuraTextEngine fonts :> ITextEngine
    let mutable failures = 0
    let check (what: string) (ok: bool) =
        printfn "check %-92s %s" what (if ok then "ok" else "FAILED")
        if not ok then failures <- failures + 1

    // what the editor asks of its host, recorded
    let memory = Effects.memory ()
    let mutable downloaded : (string * string) list = []
    let mutable clipboard = ""
    let mutable chosen = "", ""
    // a file that is not text, when one was chosen
    let mutable chosenBytes : byte[] option = None
    let picked () = chosenBytes |> Option.defaultWith (fun () -> System.Text.Encoding.UTF8.GetBytes(snd chosen))
    let effects =
        { memory with
            Download = fun name _ content -> downloaded <- (name, System.Text.Encoding.UTF8.GetString content) :: downloaded
            Pick = fun _ k -> k (fst chosen) (picked ())
            Copy = fun t -> clipboard <- t
            Read = fun k -> k clipboard }

    let w, h = 1280, 800
    let win = Vec2.create (float32 w) (float32 h)
    let app = App(text, effects)
    let stage = Stage(text, float32 w, float32 h)
    let mutable t = 0.0f
    let save (name: string) (buf: byte[]) (len: int) =
        let r = SoftwareRenderer(w, h, fonts)
        match CommandReader.run r buf len with
        | Decoded n ->
            File.WriteAllBytes(Path.Combine(out, name + ".png"), Png.encode w h (r.ToRgba8 white))
            printfn "%-26s %7d bytes  %5d cmds" name len n
        | Malformed(off, msg) ->
            failures <- failures + 1
            eprintfn "%s: MALFORMED at %d: %s" name off msg
    let frame (name: string option) =
        app.Tick(float t)
        let struct (buf, len) = stage.Frame(app.Build(t, win))
        name |> Option.iter (fun n -> save n buf len)
        t <- t + 100.0f
    let shot name = frame (Some name)
    let move (p: Vec2) = frame None; stage.Input(PointerMove p) |> ignore
    let press (p: Vec2) = frame None; stage.Input(PointerDown(p, 0)) |> ignore
    let release (p: Vec2) = frame None; stage.Input(PointerUp(p, 0)) |> ignore
    let click (p: Vec2) = move p; press p; release p
    let key (k: string) = frame None; stage.Input(KeyDown k) |> ignore
    let typed (s: string) = frame None; stage.Input(TextInput s) |> ignore
    let chord (c: string) = frame None; app.Dispatch(Chord c)
    let controls () = frame None; SemanticTree.collect stage.Resolved
    let has (id: string) = controls () |> Array.exists (fun n -> n.Info.Id = id)
    let rectOf (id: string) : Rect =
        match controls () |> Array.tryFind (fun n -> n.Info.Id = id) with
        | Some n -> n.Bounds
        | None -> failwithf "no control %s; there are %s" id (String.Join(", ", controls () |> Array.map (fun n -> n.Info.Id)))
    let clickControl (id: string) =
        let r = rectOf id
        click (Vec2.create (r.X + r.W * 0.5f) (r.Y + r.H * 0.5f))
    let m () = app.Model
    let review () = app.Review
    let lines () = (review ()).Lines
    let lineOf (needle: string) = lines () |> Array.findIndex (fun l -> l.Contains needle)
    /// Select `word` in the line that holds `needle`, through the keys and the pointer's messages.
    let selectWord (needle: string) (word: string) =
        let line = lineOf needle
        let col = (lines ()).[line].IndexOf word
        app.Dispatch(Place({ Line = line; Col = col }, false, false))
        app.Dispatch(Place({ Line = line; Col = col + word.Length }, true, false))

    // ---- the first picture ----------------------------------------------------------------------
    shot "plan-1-welcome"
    check "a first start makes the welcome document" ((review ()).Name = "Welcome" && app.Documents.Length = 1)
    check "the source, the preview, the comments and the toolbar are on the screen" ([ "source"; "preview"; "comments"; "tools" ] |> List.forall has)

    // ---- typing ---------------------------------------------------------------------------------
    app.Dispatch(NewDocument)
    frame None
    check "a new document is the one that is open" ((review ()).Name = "Plan" && app.Documents.Length = 2)
    app.Dispatch(Comments(Jump 0))
    chord "Ctrl+A"
    typed "# Release plan"
    for line in [ ""; ""; "## Goals"; ""; "Ship the compiler in March and announce it."; ""; "## Steps"; ""; "- [ ] freeze the branch"; "- [ ] write the notes" ] |> List.tail do
        key "Enter"
        // a list goes on by itself: its prefix is not typed again
        let started = (lines ()).[(m ()).Text.Buffer.Caret.Line]
        typed (if started <> "" && line.StartsWith started then line.Substring started.Length else line)
    check "what is typed is in the review, lists continued" (lines () |> Array.contains "- [ ] write the notes" && lines () |> Array.contains "Ship the compiler in March and announce it.")
    let before = lines ()
    typed "!"
    chord "Ctrl+Z"
    key "Undo"
    check "undo takes the typing back" (lines () <> before)
    key "Redo"
    key "Up"
    key "Down"
    key "End"
    shot "plan-2-typed"

    // ---- commenting -----------------------------------------------------------------------------
    selectWord "Ship the compiler" "in March"
    chord "Ctrl+M"
    check "a chord opens the box on the selection, and the box has the focus" ((m ()).Panel.Composer.IsSome && (m ()).Ui.Focus = Some "composer")
    typed "Give a date and say who announces."
    shot "plan-3-composing"
    chord "Ctrl+Enter"
    let first = (review ()).Comments |> List.tryHead
    check "the comment is on the passage" (first |> Option.exists (fun c -> c.Quote = "in March" && c.Body = "Give a date and say who announces." && c.Kind = Kind.Change))
    check "the box is closed and the source has the focus again" ((m ()).Panel.Composer.IsNone && (m ()).Ui.Focus = Some "source")

    selectWord "freeze the branch" "freeze the branch"
    clickControl "panel/add"
    clickControl "kind/remove"
    clickControl "composer/submit"
    check "removing needs no words" ((review ()).Comments |> List.exists (fun c -> c.Kind = Kind.Remove && c.Body = "Remove this."))

    chord "Ctrl+Shift+M"
    clickControl "kind/question"
    typed "Keep it under one page."
    clickControl "composer/submit"
    check "a comment can be on the whole document" ((review ()).Comments |> List.exists (fun c -> c.Passage.IsNone))

    // ---- the tree and the card ------------------------------------------------------------------
    let comment (needle: string) = (review ()).Comments |> List.find (fun c -> c.Body.Contains needle)
    let date = comment "Give a date"
    clickControl ("tree/c" + string date.Id)
    check "a row of the tree looks at the comment and puts the caret on its passage" ((m ()).Panel.Selected = date.Id && (m ()).Text.Buffer.Caret = date.Passage.Value.From)
    check "the card is under the tree" (has "card" && has "card/reply")
    clickControl "card/reply"
    typed "The maintainer announces it."
    chord "Ctrl+Enter"
    check "a reply is kept with its comment" ((comment "Give a date").Replies |> List.exists (fun r -> r.Body = "The maintainer announces it."))
    shot "plan-4-comments"

    // ---- the preview ----------------------------------------------------------------------------
    let preview = rectOf "preview"
    click (Vec2.create (preview.X + 60.0f) (preview.Y + 30.0f))
    check "a press in the preview places the caret in the source" ((m ()).Text.Buffer.Caret.Line = 0)
    app.Dispatch(ToggleTask(lineOf "write the notes"))
    check "a task is ticked in the source" ((lines ()).[lineOf "write the notes"].StartsWith "- [x]")
    chord "Ctrl+2"
    shot "plan-5-preview"
    check "preview only shows no source" (not (has "source") && has "preview")
    chord "Ctrl+1"
    check "source only shows no preview" (has "source" && not (has "preview"))
    chord "Ctrl+0"

    // ---- to the model and back ------------------------------------------------------------------
    chord "Ctrl+Shift+C"
    check "the bundle holds the rules, the comments and the marked text"
        (clipboard.Contains "Revise the document" && clipboard.Contains "Give a date and say who announces." && clipboard.Contains "⟦C1⟧in March⟦/C1⟧")
    chord "Ctrl+E"
    shot "plan-6-export"
    check "the export page has its forms" (has "output" && has "export/Review file")
    clickControl "export/Review file"
    clickControl "export/save"
    check "the review file is downloaded" (downloaded |> List.exists (fun (n, c) -> n = "Plan.review.json" && c.Contains "Keep it under one page."))

    let revised =
        lines ()
        |> Array.filter (fun l -> not (l.Contains "freeze the branch"))
        |> Array.map (fun l -> l.Replace("in March", "on 3 March, announced by the maintainer,").Replace("# Release plan", "# The great release plan"))
    clipboard <-
        "Done.\n<document>\n" + String.Join("\n", revised) + "\n</document>\n<answers>\nC1: dated\nC2: removed\nC3: it is short\n</answers>\n"
    chord "Ctrl+Shift+E"
    check "the plan is downloaded as a PDF with its heading as a bookmark"
        (downloaded |> List.exists (fun (n, c) -> n = "Plan.pdf" && c.StartsWith "%PDF-1.4" && c.Contains "/Type /Outlines"))
    chord "Ctrl+Shift+V"
    check "the answer waits for the person" ((m ()).Answer |> Option.exists (fun r -> not r.Unrequested.IsEmpty))
    shot "plan-7-answer"
    let text0 = lines ()
    clickControl "answer/requested"
    check "only what was asked is applied" ((lines ()).[0] = "# Release plan" && lines () |> Array.exists (fun l -> l.Contains "on 3 March") && not (lines () |> Array.exists (fun l -> l.Contains "freeze")))
    check "what was done is marked so" ((comment "Give a date").Status = Done)
    chord "Ctrl+Z"
    check "one step takes the whole revision back" (lines () = text0 && (comment "Give a date").Status = Open)
    chord "Ctrl+Y"
    chord "Ctrl+Z"
    // the keyboard answers the dialog, wherever the focus was before
    app.Dispatch(Set(fun m -> { m with Ui = { m.Ui with Focus = Some "tree/h0/toggle" } }))
    chord "Ctrl+Shift+V"
    key "Enter"
    check "Enter applies a waiting revision, also when a widget had the focus" ((m ()).Answer.IsNone && lines () <> text0)

    // ---- palette, help, documents ---------------------------------------------------------------
    chord "Ctrl+K"
    typed "preview only"
    shot "plan-8-palette"
    key "Enter"
    check "the palette runs a command" ((m ()).Mode = Preview && (m ()).Palette.IsNone)
    chord "Ctrl+0"
    key "F1"
    shot "plan-9-help"
    check "F1 shows the keys" ((m ()).Help && has "dialog/Keyboard shortcuts")
    key "Escape"
    check "Escape closes them" (not (m ()).Help)

    chosen <- "notes.md", "# Meeting\n\n| who | what |\n|---|---|\n| S | compiler |\n\n```fsharp\nlet x = 1\n```\n\n> quoted\n"
    chord "Ctrl+O"
    check "an opened file is a new document with its name" ((review ()).Name = "notes" && app.Documents.Length = 3)
    shot "plan-10-file"
    app.Dispatch(Set(fun m -> { m with Area = Documents }))
    shot "plan-11-documents"
    let release = app.Documents |> List.find (fun d -> d.Name = "Plan")
    clickControl ("documents/" + release.Id)
    clickControl "docs/open"
    check "a document is opened again as it was saved" ((review ()).Name = "Plan" && (review ()).Comments.Length = 3)

    // ---- a Word document with comments -----------------------------------------------------------
    let fixture = Path.Combine(AppContext.BaseDirectory, "review.docx")
    chosen <- "review.docx", ""
    chosenBytes <- Some(File.ReadAllBytes fixture)
    chord "Ctrl+O"
    let imported = review ()
    check "a Word document is a new one, as Markdown" (imported.Name = "review" && imported.Lines.[0] = "# Rollout" && imported.Lines |> Array.contains "We ship the editor **next month** to the team.")
    check "with its comments, signed because two people wrote" (imported.Comments |> List.map (fun c -> c.Body) = [ "Ann: Name the date."; "Bob: One day is enough." ])
    check "each on the passage it was on" (imported.Comments |> List.map (fun c -> c.Quote) = [ "next month"; "two days" ])
    shot "plan-12-word"
    app.Dispatch(DownloadWord)
    check "unchanged, it goes back out as the very file it was" (downloaded |> List.exists (fun (n, c) -> n = "review.docx" && c = System.Text.Encoding.UTF8.GetString(File.ReadAllBytes fixture)))
    app.Dispatch(DownloadWeb)
    check "the plan as a web page of its own" (downloaded |> List.head |> fun (n, c) -> n = "review.html" && c.StartsWith "<!doctype html>" && c.Contains "<h1 id=\"rollout\">Rollout</h1>")
    key "End"
    typed " plan"
    app.Dispatch(DownloadWord)
    check "changed, the change is tracked in the file it came from" (downloaded |> List.head |> fun (n, c) -> n = "review.docx" && c.Contains "<w:ins " && c.Contains "w:author=\"Plan editor\"")
    chosen <- "broken.docx", ""
    chosenBytes <- Some [| 1uy; 2uy; 3uy |]
    chord "Ctrl+O"
    check "a damaged file is said to be one, and nothing changes" ((review ()).Name = "review" && app.Model.Toast <> ValueNone)
    chosen <- "review.pdf", ""
    chosenBytes <- Some(File.ReadAllBytes(Path.ChangeExtension(fixture, ".pdf")))
    chord "Ctrl+O"
    let pdf = review ()
    check "a PDF is a new one too, its layout read back into Markdown" (pdf.Lines.[0] = "# Rollout" && pdf.Lines |> Array.contains "We ship the editor **next month** to the team." && pdf.Lines |> Array.contains "- write the guide")
    check "its highlights and strike-outs are comments of their kind, on their words" (pdf.Comments |> List.map (fun c -> c.Kind, c.Body, c.Quote) = [ Kind.Change, "Ann: Name the date.", "next month"; Kind.Remove, "Bob: Remove this.", "two days" ])
    shot "plan-13-pdf"
    chosenBytes <- None
    app.Dispatch(OpenDocument release.Id)

    // ---- a second start over the same store -----------------------------------------------------
    for _ in 1 .. 12 do frame None
    let again = App(text, effects)
    check "a second start opens the same document with its comments" (again.Review.Name = "Plan" && again.Review.Comments.Length = 3 && again.Review.Lines = lines ())
    check "and knows all the documents" (again.Documents.Length = 5)

    // ---- two places with one document open, over a channel that delivers later ------------------------
    let shared = Store.memory ()
    let members = System.Collections.Generic.List<string * int * (byte[] -> unit)>()
    let posted = System.Collections.Generic.Queue<string * int * byte[]>()
    let mutable joins = 0
    let channel (name: string) (hear: byte[] -> unit) : Link =
        joins <- joins + 1
        let me = joins
        members.Add((name, me, hear))
        { Post = fun data -> posted.Enqueue((name, me, data))
          Close = fun () -> members.RemoveAll(fun (_, i, _) -> i = me) |> ignore }
    let mutable clock = 1767225600000L
    let tab () =
        App(text, { Effects.memory () with Store = shared; Join = channel; Now = (fun () -> clock <- clock + 997L; clock) })
    let deliver (apps: App list) =
        for a in apps do a.Tick 0.0
        while posted.Count > 0 do
            let name, from, data = posted.Dequeue()
            for n, i, hear in List.ofSeq members do
                if n = name && i <> from then hear data
    let typeAt (a: App) (p: Pos) (s: string) =
        a.Dispatch(Set(fun m -> { m with Ui = { m.Ui with Focus = Some "source" } }))
        a.Dispatch(Place(p, false, false))
        a.Dispatch(Typed s)
    let left = tab ()
    left.Tick 0.0   // the first frame of a browser, which writes the new document when the page is left
    left.Flush()
    typeAt left { Line = 0; Col = 0 } "# unsaved "
    let right = tab ()
    deliver [ left; right ]
    check "a second tab takes over what the first has not saved yet" (right.Review.Lines = left.Review.Lines && right.Review.Lines.[0].StartsWith "# unsaved")
    typeAt right { Line = 2; Col = 0 } "right. "
    typeAt left { Line = 0; Col = 2 } "left "
    deliver [ left; right ]
    check "what each types reaches the other" (right.Review.Lines = left.Review.Lines && left.Review.Lines.[2].StartsWith "right." && left.Review.Lines.[0].StartsWith "# left")
    // the caret of one stays on its text while the other types in front of it
    right.Dispatch(Place({ Line = 2; Col = 3 }, false, false))
    typeAt left { Line = 2; Col = 0 } ">> "
    left.Dispatch(Place({ Line = 0; Col = 0 }, false, false))
    left.Dispatch(Typed "\n")
    deliver [ left; right ]
    check "a caret stays on its text" (right.Model.Text.Buffer.Caret = { Line = 3; Col = 6 })
    left.Dispatch(Comments(Compose(OnPassage(Some { From = { Line = 3; Col = 0 }; To = { Line = 3; Col = 2 } }))))
    left.Dispatch(Typed "drop the arrows")
    left.Dispatch(Comments Submit)
    deliver [ left; right ]
    check "a comment arrives with its passage" (right.Review.Comments.Length = left.Review.Comments.Length && right.Review.Comments.Head.Body = "drop the arrows")
    right.Dispatch Undo
    deliver [ left; right ]
    check "undo takes back one's own step only, everywhere" (right.Review.Lines = left.Review.Lines && left.Review.Comments.Length = 1)
    let third = tab ()
    deliver [ left; right; third ]
    check "a third tab joins the two" (third.Review.Lines = left.Review.Lines && third.Review.Comments.Length = 1)
    typeAt third { Line = 0; Col = 0 } "from the third"
    deliver [ left; right; third ]
    check "and is heard by both" (left.Review.Lines = third.Review.Lines && right.Review.Lines = third.Review.Lines)
    right.Dispatch NewDocument
    deliver [ left; right; third ]
    let elsewhere = right.Review.Lines
    typeAt left { Line = 0; Col = 0 } "only here "
    deliver [ left; right; third ]
    check "another document is not touched" (right.Review.Lines = elsewhere && third.Review.Lines = left.Review.Lines)
    check "and both documents stay listed" (left.Documents.Length <= right.Documents.Length && right.Documents.Length = 2)

    // ── pictures and links: what is local is shown, what is elsewhere is asked for first; a link to a heading goes there ──
    check "a data picture and one beside the editor are local, others are not"
        ([ "data:image/png;base64,AA=="; "img/a.png"; "./a.png" ] |> List.forall PlanPictures.isLocal
         && [ "https://x.org/a.png"; "//x.org/a.png"; "/\\x.org/a.png"; "\\\\x.org\\a.png"; " //x.org/a"; "javascript:alert(1)"; "data:text/html,x" ] |> List.exists PlanPictures.isLocal |> not)
    let pictured = App(TextEngine.approximate, Effects.memory ())
    let lines = Array.append [| "See [the end](#the-end) ![far](https://x.org/a.png)"; "" |] (Array.append (Array.create 60 "filler\n") [| ""; "## The end" |])
    pictured.Dispatch(InsertText "")
    pictured.Dispatch(Set(fun m -> { m with Ui = { m.Ui with Focus = Some "source" } }))
    pictured.Dispatch(Chord "Ctrl+A")
    pictured.Dispatch(InsertText(String.concat "\n" lines))
    pictured.Build(0.0f, Vec2.create 1400.0f 800.0f) |> ignore
    let allowed () = pictured.Model.Allowed
    check "a picture from elsewhere waits" (allowed().IsEmpty && (EditorCommands.find "view.pictures").Enabled pictured.Model)
    pictured.Dispatch(Follow "#the-end")
    check "a link to a heading goes there" (pictured.Model.Text.Buffer.Lines.[pictured.Model.Text.Buffer.Caret.Line] = "## The end" && pictured.Model.PreviewScroll > 100.0f)
    pictured.Dispatch LoadPictures
    check "asked for, it is allowed" (allowed().Contains "https://x.org/a.png" && not ((EditorCommands.find "view.pictures").Enabled pictured.Model))

    // a plan embeds a section of another: shown and exported with it, the text keeps the name, and an edit of the other is seen
    let downloads = Collections.Generic.Dictionary<string, string>()
    let embedding =
        App(text, { Effects.memory () with Download = fun name _ bytes -> downloads.[name] <- Text.Encoding.UTF8.GetString bytes })
    // the host ticks with every frame: this is how a plan gets into the store
    let settle () =
        embedding.Tick 0.0
        embedding.Tick 10000.0
    let preview () =
        embedding.Build(0.0f, Vec2.create 1400.0f 800.0f) |> ignore
        embedding.Caches.Preview.Fragments |> Array.map (fun f -> f.Text) |> String.concat ""
    let write (lines: string) =
        embedding.Dispatch(Set(fun m -> { m with Ui = { m.Ui with Focus = Some "source" } }))
        embedding.Dispatch(Chord "Ctrl+A")
        embedding.Dispatch(InsertText lines)
    embedding.Dispatch(Imported("Rollout.md", "# Rollout\n\n## Timeline\n\nFirst of May.\n\n## Risks\n\nNone."))
    settle ()
    let rollout = embedding.Documents |> List.find (fun d -> d.Name = "Rollout")
    embedding.Dispatch(Imported("Summary.md", "See\n\n::: embed of=Rollout#timeline\n:::\n\n::: embed of=#mine\n:::\n\n## Mine\n\nown"))
    let summary = embedding.Documents |> List.find (fun d -> d.Name = "Summary")
    let shown = preview ()
    check "an embedded section of another plan is shown" (shown.Contains "First of May." && not (shown.Contains "None."))
    check "the text keeps the name" (embedding.Review.Lines |> Array.exists ((=) "::: embed of=Rollout#timeline") && not (embedding.Review.Lines |> Array.exists (fun l -> l.Contains "May")))
    embedding.Dispatch DownloadWeb
    check "and it goes out with the web page" (downloads.["Summary.html"].Contains "First of May.")
    write (String.concat "\n" embedding.Review.Lines |> fun t -> t.Replace("own", "changed"))
    check "a part of the same plan follows what is typed" ((preview ()).Split([| "changed" |], StringSplitOptions.None).Length > 2)
    embedding.Dispatch(OpenDocument rollout.Id)
    write "# Rollout\n\n## Timeline\n\nFirst of June."
    settle ()
    embedding.Dispatch(OpenDocument summary.Id)
    check "an edit of the other plan is seen" ((preview ()).Contains "First of June.")

    printfn "%s; screenshots in %s" (if failures = 0 then "all checks passed" else sprintf "%d checks FAILED" failures) out
    if failures = 0 then 0 else 1
