/// What the views share: what they are given and what is kept between frames.
namespace FSharp.Wasm.PlanEditor

open FSharp.Graphics.Core
open FSharp.Gui
open FSharp.Gui.Review
open FSharp.Wasm.Edit
open FSharp.Wasm.Info
open FSharp.Wasm.Review
open FSharp.Wasm.Store

/// The layouts that are kept from frame to frame, and the sizes the editors were last drawn with (what a key needs to keep the caret in sight).
type Caches(text: ITextEngine, pictures: IPictures) =
    let panel = PanelCaches text
    let elements = MarkdownElement.Reader()
    member val Source = TextFlow text
    member val Output = TextFlow text
    member val Preview = DocumentPage(text, pictures)
    member _.Panel = panel
    /// the elements of the preview, for the lines of the source
    member val Elements = Latest<string[], Element>(fun lines -> elements.Read(lines, panel.Parsed.Get lines))
    member val Lines = Latest<string, string[]>(Lines.ofText)
    member val SourceHeight = 400.0f with get, set
    member val PreviewHeight = 400.0f with get, set

/// What a view draws from.
type Screen =
    { Ui: Ui<Msg>
      Model: Model
      Review: Review
      Caches: Caches
      Documents: ProjectMeta list
      Current: string
      State: SaveState }

module Screen =

    let send (s: Screen) (msg: Msg) : unit = s.Ui.Send msg
    let set (s: Screen) (change: Model -> Model) : unit = s.Ui.Send(Set change)
