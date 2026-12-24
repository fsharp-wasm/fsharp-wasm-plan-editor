/// The module that becomes PlanEditor.wasm: the exports are what runtime/gfx.js (`mount`) calls.
///   start()                         bind the canvas and open the documents
///   onResize(w, h, ratio)           CSS size of the canvas and the device pixel ratio
///   onPointer(kind, x, y, button)   kind 0 down, 1 up, 2 move, 3 leave
///   onWheel(dx, dy)
///   onChord()                       a chord of the editor (Ctrl+M, Ctrl+Shift+C ...), fetched with Gfx.pendingKey
///   onKey(kind)                     kind 0 down, 1 up; the key name is fetched with Gfx.pendingKey
///   onText()                        what the person typed, as the platform made it, fetched with Gfx.pendingKey
///   onLeave()                       the page is hidden or closed: what waits to be saved is saved
///   frame(nowMs)                    save when quiet; build, resolve and draw when something changed
module FSharp.Wasm.PlanEditor.Browser.Main

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.Canvas
open FSharp.Wasm.Server
open FSharp.Wasm.Store
open FSharp.Wasm.PlanEditor

/// The tabs of this origin that have a document open: a `BroadcastChannel`, the bytes as hexadecimal text.
let private tabs (name: string) (hear: byte[] -> unit) : Link =
    let channel = Browser.Channel.join name (fun text -> Hex.decode text |> Option.iter hear)
    { Post = fun data -> channel.Post(Hex.encode data)
      Close = channel.Close }

let private effects () : Effects =
    { // `localStorage` answers before the call returns, so that what is saved while the page is left is saved
      Store = Store.prefixed "fsharp-wasm.plan-editor/" Browser.Stores.local
      Now = fun () -> int64 (Browser.Timing.now ())
      Download = Browser.Files.download
      Pick = Browser.Files.pickBytes
      Copy = fun t -> Browser.Clipboard.writeText t ignore ignore
      Read = fun k -> Browser.Clipboard.readText k (fun _ -> k "")
      Join = tabs }

/// All mutable state of the page, in one object.
type Page() =
    let text = CanvasTextEngine() :> ITextEngine
    let host = CanvasHost text
    let app = App(text, effects ())
    let mutable seen = -1

    member _.Resize(w: float32, h: float32, r: float32) = host.Resize(w, h, r)
    member _.Input(evt: InputEvent) = host.Input evt
    member _.Chord(name: string) = app.Dispatch(Chord name)
    member _.Leave() = app.Flush()
    member _.Frame(nowMs: float) =
        app.Tick nowMs
        // a chord, a file or the clipboard changes the app without an event of the canvas
        if app.Version <> seen then
            seen <- app.Version
            host.Invalidate()
        host.Frame(nowMs, app.Animating, 0.0f, fun time size -> app.Build(time, size))

/// Made by `start`, not as the module is loaded: opening the documents calls back into the module, which needs the instance to exist.
let mutable private made : Page option = None

let private page () : Page =
    match made with
    | Some p -> p
    | None ->
        let p = Page()
        made <- Some p
        p

[<CompiledName("start")>]
let start () : unit =
    Gfx.init "gfx"
    page () |> ignore

[<CompiledName("onResize")>]
let onResize (w: float) (h: float) (ratio: float) : unit = (page ()).Resize(float32 w, float32 h, float32 ratio)

[<CompiledName("onPointer")>]
let onPointer (kind: int) (x: float) (y: float) (button: int) : unit =
    let p = Vec2.create (float32 x) (float32 y)
    let evt =
        match kind with
        | 0 -> PointerDown(p, button)
        | 1 -> PointerUp(p, button)
        | 2 -> PointerMove p
        | _ -> PointerLeave p
    (page ()).Input evt |> ignore

[<CompiledName("onWheel")>]
let onWheel (dx: float) (dy: float) : unit = (page ()).Input(Scroll(Vec2.create (float32 dx) (float32 dy))) |> ignore

[<CompiledName("onKey")>]
let onKey (kind: int) : unit =
    let key = Gfx.pendingKey ()
    (page ()).Input(if kind = 0 then KeyDown key else KeyUp key) |> ignore

[<CompiledName("onText")>]
let onText () : unit = (page ()).Input(TextInput(Gfx.pendingKey ())) |> ignore

[<CompiledName("onChord")>]
let onChord () : unit = (page ()).Chord(Gfx.pendingKey ())

[<CompiledName("onLeave")>]
let onLeave () : unit = (page ()).Leave()

[<CompiledName("frame")>]
let frame (nowMs: float) : unit = (page ()).Frame nowMs
