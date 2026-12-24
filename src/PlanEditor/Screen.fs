/// What the views share: what they are given, what is kept between frames, and the small pieces.
namespace FSharp.Wasm.PlanEditor

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Gui
open FSharp.Wasm.Edit
open FSharp.Wasm.Markdown
open FSharp.Wasm.Review
open FSharp.Wasm.Store

/// The last answer of a function, for as long as it is asked the same.
type Memo<'k, 'v when 'k: equality>(f: 'k -> 'v) =
    let mutable last : ('k * 'v) voption = ValueNone

    member _.Get(key: 'k) : 'v =
        match last with
        | ValueSome(k, v) when k = key -> v
        | _ ->
            let v = f key
            last <- ValueSome(key, v)
            v

/// The layouts that are kept from frame to frame, and the sizes the editors were last drawn with (what a key needs to keep the caret in sight).
type Caches(text: ITextEngine) =
    member val Source = TextFlow text
    member val Box = TextFlow text
    member val Output = TextFlow text
    member val Preview = MarkdownPage text
    member val Card = MarkdownPage text
    member val Parsed = Memo<string[], Node list>(Parser.parseLines)
    member val Lines = Memo<string, string[]>(Lines.ofText)
    member val CardNodes = Memo<string, string[] * Node list>(fun s -> let lines = Lines.ofText s in lines, Parser.parseLines lines)
    member val SourceHeight = 400.0f with get, set
    member val PreviewHeight = 400.0f with get, set
    member val TreeCount = 10 with get, set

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

    let kindColor (th: Theme) (k: Kind) : Color =
        match k with
        | Kind.Change -> th.Indicator
        | Kind.Remove -> th.Danger
        | Kind.Add -> th.Success
        | Kind.Question -> hex 0xF59E0B
        | Kind.Keep -> th.TextMuted

    /// The text cut to fit, with an ellipsis; never inside a surrogate pair.
    let ellipsis (ui: Ui<Msg>) (px: float32) (width: float32) (s: string) : string =
        if Ui.textWidth ui px s <= width then s
        else
            let rec cut (n: int) =
                let n = if n > 0 && Char.IsHighSurrogate s.[n - 1] then n - 1 else n
                let t = s.Substring(0, max 0 n) + "…"
                if n <= 0 || Ui.textWidth ui px t <= width then t else cut (n - max 1 (n / 8))
            cut (s.Length - 1)

    let label (ui: Ui<Msg>) (px: float32) (color: Color) (s: string) : Scene = Text(s, Ui.textStyle ui px color)

    /// Buttons from the left, going on to the next line where the width ends: the scene and its height.
    let buttons (ui: Ui<Msg>) (width: float32) (items: (string * Button.Variant * string * Msg) list) : Scene * float32 =
        // tighter than a form's: a row of actions stays one row in a narrow column
        let ui = { ui with Theme = { ui.Theme with PadX = min ui.Theme.PadX 11.0f } }
        let th = ui.Theme
        let gap = 6.0f
        let h = th.ControlHeight
        let placed, _, y =
            items
            |> List.fold (fun (acc, x, y) (id, variant, text, msg) ->
                let w = Ui.textWidth ui th.FontSize text + th.PadX * 2.0f
                let x, y = if x > 0.0f && x + w > width then 0.0f, y + h + gap else x, y
                let button = Button.view ui id { Button.make text (fun () -> ui.Send msg) with Variant = variant }
                shift x y button :: acc, x + w + gap, y) ([], 0.0f, 0.0f)
        Group(List.rev placed), (if items.IsEmpty then 0.0f else y + h)

    /// A box in the middle of the window, over a backdrop that closes it.
    let dialog (ui: Ui<Msg>) (window: Vec2) (name: string) (width: float32) (height: float32) (onClose: unit -> unit) (content: float32 -> Scene) : Scene =
        let th = ui.Theme
        let w = min width (window.X - 24.0f)
        let h = min height (window.Y - 24.0f)
        Group [ Reactive((fun e -> match e with PointerDown _ -> onClose (); true | _ -> false), rectangle { bounds 0.0f 0.0f window.X window.Y; fill (rgba 0 0 0 140) })
                shift ((window.X - w) * 0.5f) ((window.Y - h) * 0.5f)
                    (Semantic(Semantics.create ("dialog/" + name) Role.Region name,
                              Group [ Reactive((fun e -> match e with PointerDown _ -> true | _ -> false),
                                               rectangle { bounds 0.0f 0.0f w h; radius 12.0f; fill th.Surface; stroke th.Border 1.0f; shadow 0 14 40 (rgba 0 0 0 190) })
                                      Clip(Rect.create 0.0f 0.0f w h, content w) ])) ]
