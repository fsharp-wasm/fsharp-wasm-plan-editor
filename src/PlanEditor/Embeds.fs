/// The plans a plan embeds (`::: embed of=Name#heading`): read from the store when first asked for, and kept until another plan is opened.
namespace FSharp.Wasm.PlanEditor

open FSharp.Wasm.Info
open FSharp.Wasm.Review
open FSharp.Wasm.Store

/// `plans` is the list of documents, `arrived` is told when one that was asked for has been read (a store may answer later).
type PlanLibrary(store: Store, plans: unit -> ProjectMeta list, arrived: unit -> unit) =
    let mutable read : Map<string, Element voption> = Map.empty
    let mutable generation = 0

    /// `document` with its embeds filled from what has been read, and the names still to read.
    let look (key: string) (document: Element) : Element * string list =
        let mutable missing = Set.empty
        let resolve (name: string) =
            match Map.tryFind name read with
            | Some found -> found
            | None ->
                missing <- missing.Add name
                ValueNone
        let shown = EmbedElement.expand resolve key document
        shown, Set.toList missing

    let load (name: string) (next: unit -> unit) =
        let answer (found: Element voption) =
            read <- Map.add name found read
            generation <- generation + 1
            arrived ()
            next ()
        match plans () |> List.tryFind (fun p -> p.Name = name) with
        | None -> answer ValueNone
        | Some plan ->
            store.Load (Projects.key plan.Id) (fun loaded ->
                match loaded with
                | Ok(Some text) ->
                    match Codec.decode text with
                    | Ok s -> answer (ValueSome(MarkdownElement.read (String.concat "\n" s.Lines)))
                    | Error _ -> answer ValueNone
                | _ -> answer ValueNone)

    /// Changes when what `Shown` gives for the same document may have.
    member _.Generation : int = generation

    /// Another plan is open: one that was read may have been the one that was edited since.
    member _.Forget() : unit =
        read <- Map.empty
        generation <- generation + 1

    /// Give `whole` the plan `key` with everything it embeds, once that is read: at once when it is.
    member this.Whole(key: string, document: Element, whole: Element -> unit) : unit =
        match look key document with
        | shown, [] -> whole shown
        | _, missing ->
            let mutable left = missing.Length
            for name in missing do
                load name (fun () ->
                    left <- left - 1
                    if left = 0 then this.Whole(key, document, whole))

    /// The plan as it can be shown now; what is not read yet is asked for.
    member this.Shown(key: string, document: Element) : Element =
        let mutable whole = ValueNone
        this.Whole(key, document, fun shown -> whole <- ValueSome shown)
        match whole with
        | ValueSome shown -> shown
        | ValueNone -> fst (look key document)
