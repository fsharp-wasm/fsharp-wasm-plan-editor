/// The whole window: the shell, the toolbar, the panes, and what lies over them.
namespace FSharp.Wasm.PlanEditor

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Graphics.Icons
open FSharp.Gui
open FSharp.Wasm.Edit
open FSharp.Wasm.Icons
open FSharp.Wasm.Review
open FSharp.Wasm.Store

module View =

    /// The toolbar, as ids of commands; "" is a separator.
    let private tools =
        [ "doc.new"; "doc.open"; "doc.save"; ""; "edit.undo"; "edit.redo"; ""; "comment.add"; "comment.whole"; ""; "view.both"; "view.source"; "view.preview"; "view.tree"; ""
          "ai.copy"; "ai.export"; "ai.apply"; ""; "app.palette"; "app.help" ]

    /// Where the whole bar does not fit, these: the rest is in the palette.
    let private fewTools = [ "doc.open"; "edit.undo"; "comment.add"; "view.source"; "view.preview"; "ai.copy"; "ai.apply"; "app.palette" ]

    let private entriesOf (s: Screen) (ids: string list) : Toolbar.Entry list =
        [ for id in ids ->
            if id = "" then Toolbar.Separator
            else
                let c = EditorCommands.find id
                let enabled =
                    match id with
                    | "edit.undo" -> s.Review.CanUndo
                    | "edit.redo" -> s.Review.CanRedo
                    | _ -> c.Enabled s.Model
                let draw (color: Color) = match c.Icon with Some icon -> icon Toolbar.iconSize color | None -> Empty
                Toolbar.item id c.Title draw enabled (fun () -> Screen.send s (c.Run s.Model)) ]

    let private entries (s: Screen) (width: float32) : Toolbar.Entry list =
        let all = entriesOf s tools
        if Toolbar.width s.Ui all + 16.0f <= width then all else entriesOf s fewTools

    /// The passages of the listed comments, the looked-at one and the one that is being written.
    let private marks (s: Screen) : TextMark list =
        let th = s.Ui.Theme
        [ for c in s.Review.Comments do
            match c.Passage with
            | Some r when c.Id = s.Model.Selected || not (Model.visible s.Model.Filter [ c ]).IsEmpty ->
                yield { Id = "c" + string c.Id; From = r.From; To = r.To; Color = Screen.kindColor th c.Kind; Strong = (c.Id = s.Model.Selected) }
            | _ -> ()
          match s.Model.Composer with
          | Some { Target = OnPassage(Some r); Kind = k } -> yield { Id = "new"; From = r.From; To = r.To; Color = Screen.kindColor th k; Strong = true }
          | _ -> () ]

    let private mark (s: Screen) (id: string) =
        if id.StartsWith "c" then Screen.send s (Select(int (id.Substring 1)))

    let private source (s: Screen) (dim: Vec2) : Scene =
        let ui = s.Ui
        s.Caches.SourceHeight <- dim.Y
        let lines = s.Model.Text.Buffer.Lines
        CodeEditor.view ui "source" "Markdown source"
            { CodeEditor.make s.Caches.Source s.Model.Text.Buffer with
                Width = dim.X; Height = dim.Y; Scroll = s.Model.Text.Scroll; Active = Ui.isFocused ui "source"
                Spans = MarkdownTint.spans ui.Theme (s.Caches.Parsed.Get lines) lines
                Marks = marks s
                OnScroll = fun v -> Screen.send s (ScrollSource v)
                OnPlace = fun p extend -> Screen.send s (Place(p, extend, false))
                OnSelect = fun a z -> Screen.send s (PickRange(a, z))
                OnMark = mark s }

    let private preview (s: Screen) (dim: Vec2) : Scene =
        let ui = s.Ui
        s.Caches.PreviewHeight <- dim.Y
        let lines = s.Model.Text.Buffer.Lines
        Group [ rectangle { bounds 0.0f 0.0f dim.X dim.Y; fill ui.Theme.Surface }
                MarkdownView.view ui "preview" "Preview"
                    { MarkdownView.make s.Caches.Preview (s.Caches.Parsed.Get lines) lines with
                        Width = dim.X; Height = dim.Y; Scroll = s.Model.PreviewScroll; Marks = marks s; Selection = Buffer.range s.Model.Text.Buffer
                        OnScroll = fun v -> Screen.set s (fun m -> { m with PreviewScroll = v })
                        OnPlace = fun p extend -> Screen.send s (Place(p, extend, true))
                        OnMark = mark s
                        OnTask = fun line -> Screen.send s (ToggleTask line) } ]

    let private editors (s: Screen) (dim: Vec2) : Scene =
        // two panes need room for two: a narrow place shows the source
        let mode = if s.Model.Mode = Both && dim.X < 520.0f then Source else s.Model.Mode
        match mode with
        | Source -> source s dim
        | Preview -> preview s dim
        | Both ->
            SplitPane.view s.Ui "split" "Source and preview"
                { Width = dim.X; Height = dim.Y; Ratio = s.Model.Split; Min = 240.0f
                  OnRatio = fun r -> Screen.set s (fun m -> { m with Split = r })
                  First = source s; Second = preview s }

    let private barHeight (ui: Ui<Msg>) = Toolbar.toolSize ui + 10.0f

    let private write (s: Screen) (dim: Vec2) : Scene =
        let ui = s.Ui
        let th = ui.Theme
        let bar = entries s dim.X
        let top = barHeight ui
        let body = Vec2.create dim.X (max 0.0f (dim.Y - top))
        let lit =
            Group
                [ for e, x, w in Toolbar.layout ui bar do
                    match e with
                    | Toolbar.Item t when (EditorCommands.find t.Id).Active s.Model ->
                        yield rectangle { bounds (x + 6.0f) (Toolbar.toolSize ui - 2.0f) (w - 12.0f) 2.0f; fill th.Indicator }
                    | _ -> () ]
        let panes =
            if dim.X < 720.0f then
                let upper = Scalar.floor (body.Y * 0.55f)
                Group [ editors s (Vec2.create body.X upper); shift 0.0f upper (Panels.view s body.X (body.Y - upper)) ]
            else
                SplitPane.view ui "side" "Text and comments"
                    { Width = body.X; Height = body.Y; Ratio = s.Model.Side; Min = 280.0f
                      OnRatio = fun r -> Screen.set s (fun m -> { m with Side = r })
                      First = editors s
                      Second = fun sz -> Panels.view s sz.X sz.Y }
        Group [ shift 8.0f 5.0f (Group [ Toolbar.view ui "tools" "Editor" bar; lit ])
                rectangle { bounds 0.0f (top - 1.0f) dim.X 1.0f; fill th.Border }
                shift 0.0f top panes ]

    let private saveChip (state: SaveState) : Shell.Chip =
        match state with
        | Clean
        | Saved -> { Text = "Saved"; Tone = Shell.Good }
        | Waiting
        | Saving -> { Text = "Saving…"; Tone = Shell.Info }
        | Failed _ -> { Text = "Not saved"; Tone = Shell.Alert }

    let private frame (s: Screen) : Shell.Frame =
        let ui = s.Ui
        let th = ui.Theme
        let m = s.Model
        let open' = s.Review.Comments |> List.filter (fun c -> c.Status = Open) |> List.length
        let item (id: string) (title: string) (icon: FSharp.Wasm.Icons.Icon) (badge: Shell.Badge option) : Shell.NavItem =
            { Id = id; Title = title; Icon = IconScene.view 22.0f th.Text icon; Hint = ""; Badge = badge }
        let area = match m.Area with Write -> "write" | Documents -> "documents" | Export -> "export"
        let go (id: string) =
            Screen.set s (fun m -> { m with Area = (match id with "documents" -> Documents | "export" -> Export | _ -> Write) })
        let caret = m.Text.Buffer.Caret
        { Shell.make "Plan Editor"
              [ item "write" "Write" Lucide.pencil (if open' > 0 then Some { Count = open'; Tone = Shell.Info } else None)
                item "documents" "Documents" Lucide.folder None
                item "export" "Export" Lucide.download None ]
              area go
          with
            Subtitle = s.Review.Name
            Brand = IconScene.view 26.0f th.Indicator Lucide.listTree
            Header = [ saveChip s.State ]
            Left =
                [ { Text = "Line " + string (caret.Line + 1) + ", column " + string (caret.Col + 1); Tone = Shell.Neutral }
                  { Text = string s.Review.Lines.Length + " lines"; Tone = Shell.Neutral } ]
            Right = [ { Text = "Ctrl+K commands · F1 keys"; Tone = Shell.Neutral } ]
            Collapsed = m.Collapsed
            Announce = (match m.Toast with ValueSome t -> t | ValueNone -> "")
            DrawerOpen = m.Drawer
            OnDrawer = fun v -> Screen.set s (fun m -> { m with Drawer = v }) }

    let private toast (s: Screen) (window: Vec2) : Scene =
        match s.Model.Toast with
        | ValueNone -> Empty
        | ValueSome text ->
            let ui = s.Ui
            let th = ui.Theme
            let beside = Shell.menuSize + 12.0f
            let text = Screen.ellipsis ui th.FontSize (window.X - beside - 44.0f) text
            let w = Ui.textWidth ui th.FontSize text + 32.0f
            // in the header: a toast takes the pointer from what it lies on, and nothing there is to be pressed but the menu of a phone
            shift (Scalar.max' beside ((window.X - w) * 0.5f)) ((Shell.headerHeight - 38.0f) * 0.5f)
                (Group [ rectangle { bounds 0.0f 0.0f w 38.0f; radius 19.0f; fill th.SurfaceRaised; stroke th.Border 1.0f; shadow 0 8 24 (rgba 0 0 0 150) }
                         shift 16.0f 11.0f (Screen.label ui th.FontSize th.Text text) ])

    /// `output` is the text the export page shows, asked for only when it does.
    let view (s: Screen) (window: Vec2) (output: unit -> string) : Scene =
        let ui = s.Ui
        let m = s.Model
        let frame = frame s
        let area = Shell.content frame window
        let dim = Vec2.create area.W area.H
        let page =
            match m.Area with
            | Write -> write s dim
            | Documents -> Areas.documents s dim.X dim.Y
            | Export -> Areas.export s (output ()) dim.X dim.Y
        let tooltip =
            match m.Area, m.Palette with
            | Write, None -> shift (area.X + 8.0f) (area.Y + 5.0f) (Toolbar.tooltip ui "tools" (area.W - 16.0f) (fun id -> Commands.shortcut (EditorCommands.find id)) (entries s area.W))
            | _ -> Empty
        let palette =
            match m.Palette with
            | Some p ->
                Palette.view ui EditorCommands.all m p window
                    { Palette.look "Type a command…" with Search = Some(fun size color -> IconScene.view size color Lucide.search) }
                    (fun () -> Screen.set s (fun m -> { m with Palette = None; Ui = { m.Ui with Focus = Some "source" } }))
                    (Screen.send s)
            | None -> Empty
        let typing = m.Ui.Focus = Some "source" || m.Ui.Focus = Some "composer"
        Ui.rootClaiming (fun k -> k = "Tab" && typing && m.Palette.IsNone) ui (Key >> Screen.send s) (Typed >> Screen.send s)
            (Group [ Shell.view ui "app" frame window page
                     tooltip
                     (match m.Answer with Some r -> Areas.answer s window r | None -> Empty)
                     (if m.Help then Areas.help s window else Empty)
                     palette
                     toast s window ])
