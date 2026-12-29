/// Which pictures a plan shows without being asked.  A picture from elsewhere tells its server that, when and from where the plan is read, and a model that writes a plan can be talked into putting
/// what it has read into such an address; so it is fetched only when the person asks for it.
module FSharp.Wasm.PlanEditor.PlanPictures

open System
open FSharp.Graphics.Core
open FSharp.Wasm.Info

/// What the plan carries itself (a `data:` picture), or what lies beside the editor (a relative address: no scheme, and nothing a browser could read as another host).
let isLocal (source: string) : bool =
    source.StartsWith "data:image/"
    || (source.Length > 0 && (Char.IsLetterOrDigit source.[0] || source.[0] = '.' || source.[0] = '_') && not (source.Contains ":") && not (source.Contains "\\"))

/// The addresses of elsewhere that a document shows and that are not allowed.
let waiting (allowed: Set<string>) (document: Element) : string list =
    Element.fold (fun found e ->
        if e.Kind = Kind.Image then
            let source = Element.str "src" e
            if isLocal source || allowed.Contains source || List.contains source found then found else source :: found
        else found) [] document
    |> List.rev

/// The host's pictures, for what is local or allowed.
let guarded (host: IPictures) (allowed: unit -> Set<string>) : IPictures =
    { new IPictures with
        member _.Size(source) = if isLocal source || (allowed ()).Contains source then host.Size source else ValueNone
        // allowing is as if pictures had arrived: the page is set again
        member _.Arrived = host.Arrived + (allowed ()).Count }
