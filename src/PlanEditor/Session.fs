/// The documents of the person and the one that is open: a `Review` over the data layer, kept in a `Store` by itself.
namespace FSharp.Wasm.PlanEditor

open FSharp.Wasm.Edit
open FSharp.Wasm.Markdown
open FSharp.Wasm.Review
open FSharp.Wasm.Store

module private Welcome =

    let text =
        String.concat "\n"
            [ "# Welcome to the plan editor"
              ""
              "Write or open a **Markdown** plan.  Select a passage and press `Ctrl+M` to say what should be changed there."
              ""
              "## How it works"
              ""
              "1. Every comment is an instruction: change, remove, add, question or keep."
              "2. `Ctrl+Shift+C` copies the instructions and the marked text for an AI."
              "3. Paste its answer with `Ctrl+Shift+V`: you see what it did to every comment, and what nobody asked for."
              ""
              "- [ ] Comment on this list"
              "- [ ] Export the review"
              "" ]

/// `changed` is told when the open document is another one (it was loaded, made or removed), and `failed` what went wrong with the store.
type Session(store: Store, now: unit -> int64, changed: Review -> unit, failed: string -> unit) =
    let actor = 1
    let mutable index = Projects.empty
    let mutable review = Review(actor, "Plan", "")
    let mutable saver : Autosaver option = None

    let report (what: string) (r: Result<unit, string>) =
        match r with
        | Ok() -> ()
        | Error e -> failed (what + ": " + e)

    let saveIndex () = Projects.save store index (report "The list of documents was not saved")

    let title (lines: string[]) =
        match Outline.headings (Parser.parseLines lines) with
        | h :: _ -> h.Title
        | [] -> ""

    /// What the list says of the open document.
    let describe () =
        match Projects.find index.Current index with
        | Some meta ->
            index <- Projects.upsert { meta with Name = review.Name; Info = title review.Lines; Size = review.Comments.Length; Modified = now () } index
            saveIndex ()
        | None -> ()

    let encode () =
        describe ()
        Codec.encode review.Snapshot

    let flush () = saver |> Option.iter (fun s -> s.Flush encode)

    let bind (id: string) (next: Review) (saved: bool) =
        review <- next
        index <- { index with Current = id }
        // a document that is not in the store yet starts one version behind, so that the first frame writes it
        saver <- Some(Autosaver(store, Projects.key id, 700.0, 5000.0, (if saved then next.Version else next.Version - 1)))
        saveIndex ()
        changed next

    let create (name: string) (lines: string[]) (comments: Comment list) =
        flush ()
        let id = Projects.nextId index.Items
        let name = Projects.numbered name index.Items
        let time = now ()
        index <- Projects.upsert { Id = id; Name = name; Info = title lines; Size = comments.Length; Created = time; Modified = time } index
        bind id (Review(actor, { Name = name; Lines = lines; Comments = comments })) false

    let load (id: string) (otherwise: unit -> unit) =
        store.Load (Projects.key id) (fun r ->
            match r with
            | Ok(Some text) ->
                match Codec.decode text with
                | Ok snapshot -> bind id (Review(actor, snapshot)) true
                | Error e ->
                    failed ("The document could not be read: " + e)
                    otherwise ()
            | Ok None -> otherwise ()
            | Error e ->
                failed ("The document could not be loaded: " + e)
                otherwise ())

    let welcome () = create "Welcome" (Lines.ofText Welcome.text) []

    /// Read the list of documents and open the one that was open.
    member _.Start() =
        Projects.load store (fun r ->
            match r with
            | Ok p ->
                index <- p
                match Projects.find p.Current p |> Option.orElse (List.tryHead (Projects.visible "" p)) with
                | Some meta -> load meta.Id welcome
                | None -> welcome ()
            | Error e ->
                failed ("The list of documents could not be read: " + e)
                welcome ())

    member _.Review : Review = review
    member _.Current : string = index.Current
    member _.Documents : ProjectMeta list = Projects.visible "" index
    member _.State : SaveState = match saver with Some s -> s.State | None -> Clean

    member _.Open(id: string) =
        if id <> index.Current then
            flush ()
            load id ignore

    /// A new document: empty, or the text of a file, or a review that was handed out whole.
    member _.New(name: string, text: string) =
        match Codec.decode text with
        | Ok s -> create s.Name s.Lines s.Comments
        | Error _ -> create name (Lines.ofText text) []

    member this.Remove(id: string) =
        store.Remove (Projects.key id) (report "The document was not removed")
        let was = index.Current
        index <- Projects.remove id index
        saveIndex ()
        if id = was then
            saver <- None
            match List.tryHead (Projects.visible "" index) with
            | Some meta -> load meta.Id welcome
            | None -> welcome ()

    /// Call it on every frame: it saves when the document has been quiet.
    member _.Tick(nowMs: float) = saver |> Option.iter (fun s -> s.Observe(review.Version, nowMs, encode))

    /// Save now (the page is being left).
    member _.Flush() = flush ()
