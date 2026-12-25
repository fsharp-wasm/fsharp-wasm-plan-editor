/// The documents of the person and the one that is open: a `Review` over the data layer, kept in a `Store` by itself, and kept in step with whoever else has it open (Ghost patches, see Replica).
namespace FSharp.Wasm.PlanEditor

open FSharp.Wasm.Edit
open FSharp.Wasm.Markdown
open FSharp.Wasm.Review
open FSharp.Wasm.Server
open FSharp.Wasm.Store
// after Store, which has a `Document` of its own
open FSharp.Wasm.Documents

/// A way to the others that have one document open: what one posts they hear, later and in its order.
type Link =
    { Post: byte[] -> unit
      Close: unit -> unit }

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

/// `changed` is told when the open document is another one (it was loaded, made, removed, or taken over from another place), `remoted` when another place changed it, and `failed` what went
/// wrong.  `join` opens the way to the others of a name.
type Session(store: Store, now: unit -> int64, join: string -> (byte[] -> unit) -> Link, changed: Review -> unit, remoted: Review -> unit, failed: string -> unit) =
    /// who this place is among those of a document: another one takes a free number when it comes later
    let mutable actor = 1 + int (now () % 1023L)
    let mutable index = Projects.empty
    let mutable review = Review(actor, "Plan", "")
    let mutable saver : Autosaver option = None
    let mutable replica : Replica option = None
    let mutable link : Link option = None
    /// counts the ways opened: what is still under way on an earlier one is not for this document
    let mutable opened = 0

    let report (what: string) (r: Result<unit, string>) =
        match r with
        | Ok() -> ()
        | Error e -> failed (what + ": " + e)

    let saveIndex () = Projects.save store index (report "The list of documents was not saved")

    /// The list as the store has it now (another tab may have written it), with the document that is open here.
    let fresh (answer: Projects -> unit) =
        Projects.load store (fun r ->
            match r with
            | Ok disk when not disk.Items.IsEmpty -> answer { disk with Current = index.Current }
            | _ -> answer index)

    let title (lines: string[]) =
        match Outline.headings (Parser.parseLines lines) with
        | h :: _ -> h.Title
        | [] -> ""

    /// What the list says of the open document.
    let describe () =
        fresh (fun list ->
            match Projects.find list.Current list with
            | Some meta ->
                index <- Projects.upsert { meta with Name = review.Name; Info = title review.Lines; Size = review.Comments.Length; Modified = now () } list
                saveIndex ()
            | None -> index <- list)

    let encode () =
        describe ()
        Codec.encode review.Snapshot

    let flush () = saver |> Option.iter (fun s -> s.Flush encode)

    let publish () =
        match replica with
        | Some r -> report "Not shared with the other tabs" (r.Publish())
        | None -> ()

    let replicaOf (document: Review) (start: string) (way: Link) (history: byte[] list) =
        Replica(actor, start, { Steps = (fun () -> document.Steps); Since = document.Since; Receive = document.Receive }, way.Post, history)

    let edited (next: Review) =
        next.Doc.UseWallClock now
        next

    let autosave (id: string) (next: Review) (saved: bool) =
        // a document that is not in the store yet starts one version behind, so that the first frame writes it
        saver <- Some(Autosaver(store, Projects.key id, 700.0, 5000.0, (if saved then next.Version else next.Version - 1)))

    let leave () =
        opened <- opened + 1
        link |> Option.iter (fun l -> l.Close())
        link <- None
        replica <- None

    /// Another place had the document already: it becomes what they have (their start, and their patches since).
    let adopt (way: Link) (start: string) (history: byte[] list) (taken: int list) =
        match Codec.decode start with
        | Ok snapshot ->
            actor <- Replica.Free(actor, taken)
            let next = edited (Review(actor, snapshot))
            replica <- Some(replicaOf next start way history)
            review <- next
            autosave index.Current next false
            changed next
        | Error e -> failed ("The document of the other tab could not be read: " + e)

    let share (id: string) (start: string) =
        leave ()
        let generation = opened
        let mutable way : Link option = None
        let hear (message: byte[]) =
            match replica, way with
            | Some r, Some w when generation = opened ->
                match r.Receive message with
                | Changed -> remoted review
                | Adopt(theirs, history, taken) -> adopt w theirs history taken
                | Quiet -> ()
            | _ -> ()
        let joined = join ("plan-editor/" + id) hear
        way <- Some joined
        link <- way
        let r = replicaOf review start joined []
        replica <- Some r
        r.Join()

    let bind (id: string) (snapshot: Snapshot) (saved: bool) =
        // every place grows a document from its text, so that all name its nodes alike
        let start = Codec.encode snapshot
        let canonical = match Codec.decode start with Ok s -> s | Error _ -> snapshot
        let next = edited (Review(actor, canonical))
        review <- next
        index <- { index with Current = id }
        autosave id next saved
        saveIndex ()
        share id start
        changed next

    let create (name: string) (lines: string[]) (comments: Comment list) =
        flush ()
        fresh (fun list ->
            let id = Projects.nextId list.Items
            let name = Projects.numbered name list.Items
            let time = now ()
            index <- Projects.upsert { Id = id; Name = name; Info = title lines; Size = comments.Length; Created = time; Modified = time } list
            bind id { Name = name; Lines = lines; Comments = comments } false)

    let load (id: string) (otherwise: unit -> unit) =
        store.Load (Projects.key id) (fun r ->
            match r with
            | Ok(Some text) ->
                match Codec.decode text with
                | Ok snapshot -> bind id snapshot true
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
            publish ()
            load id ignore

    /// A new document: empty, or the text of a file, or a review that was handed out whole.
    member _.New(name: string, text: string) =
        match Codec.decode text with
        | Ok s -> create s.Name s.Lines s.Comments
        | Error _ -> create name (Lines.ofText text) []

    /// A new document from a Word or PDF document: its text as Markdown, its comments as comments on the same passages, with replies and what was done.
    member _.Import(name: string, document: Document) =
        let taken = Review(actor, name, Lines.toText document.Lines)
        // who wrote what is said when more than one person did
        let several = document.Remarks |> List.map (fun r -> r.Note.Author) |> List.distinct |> List.length > 1
        let signed (note: Note) = if note.Author = "" then note.Body else note.Author + ": " + note.Body
        for r in document.Remarks do
            let body = if several then signed r.Note else r.Note.Body
            let kind =
                match r.Wish with
                | Wish.Change -> Kind.Change
                | Wish.Remove -> Kind.Remove
                | Wish.Add -> Kind.Add
            let id = taken.Add(Some { From = r.From; To = r.To }, kind, body, You, r.Note.Created)
            for reply in r.Replies do taken.Reply(id, You, signed reply, reply.Created)
            if r.Done then taken.SetStatus(id, Done)
        create name taken.Lines taken.Comments

    member this.Remove(id: string) =
        store.Remove (Projects.key id) (report "The document was not removed")
        fresh (fun list ->
            let was = index.Current
            index <- Projects.remove id list
            saveIndex ()
            if id = was then
                saver <- None
                leave ()
                match List.tryHead (Projects.visible "" index) with
                | Some meta -> load meta.Id welcome
                | None -> welcome ())

    /// Call it on every frame: what was done goes to the others, and the document is saved when it has been quiet.
    member _.Tick(nowMs: float) =
        publish ()
        saver |> Option.iter (fun s -> s.Observe(review.Version, nowMs, encode))

    /// Send and save now (the page is being left).
    member _.Flush() =
        publish ()
        flush ()
