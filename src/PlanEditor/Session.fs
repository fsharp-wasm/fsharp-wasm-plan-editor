/// The plan editor's kind of document for the workspace: a `Review` over the data layer, kept as the review file.
namespace FSharp.Wasm.PlanEditor

open FSharp.Wasm.Edit
open FSharp.Wasm.Markdown
open FSharp.Wasm.Review
open FSharp.Wasm.Server
open FSharp.Wasm.Documents

module PlanDocuments =

    let private welcome =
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

    let private encode (name: string) (lines: string[]) (comments: Comment list) : string =
        Codec.encode { Name = name; Lines = lines; Comments = comments }

    let private title (lines: string[]) =
        match Outline.headings (Parser.parseLines lines) with
        | h :: _ -> h.Title
        | [] -> ""

    let kind (now: unit -> int64) : DocumentKind<Review> =
        { Room = "plan-editor"
          Open =
            fun actor text ->
                Codec.decode text
                |> Result.map (fun snapshot ->
                    let review = Review(actor, snapshot)
                    review.Doc.UseWallClock now
                    review)
          Blank = fun actor -> Review(actor, "Plan", "")
          Encode = fun r -> Codec.encode r.Snapshot
          Version = fun r -> r.Version
          Replicated = fun r -> { Steps = (fun () -> r.Steps); Since = r.Since; Receive = r.Receive }
          Describe = fun r -> r.Name, title r.Lines, r.Comments.Length
          Welcome = "Welcome", fun name -> encode name (Lines.ofText welcome) [] }

    /// A new document: empty, or the text of a file, or a review that was handed out whole.
    let add (documents: Workspace<Review>) (name: string) (text: string) =
        match Codec.decode text with
        | Ok s -> documents.Create(s.Name, fun name -> encode name s.Lines s.Comments)
        | Error _ -> documents.Create(name, fun name -> encode name (Lines.ofText text) [])

    /// A new document from a Word or PDF document, with its comments.
    let import (documents: Workspace<Review>) (name: string) (document: Document) =
        let taken = Reviews.ofDocument 1 name document
        documents.Create(name, fun name -> encode name taken.Lines taken.Comments)
