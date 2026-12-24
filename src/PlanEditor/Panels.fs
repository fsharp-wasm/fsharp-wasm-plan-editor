/// The comments beside the text: the box they are written in, the tree of them, and the one that is looked at.
namespace FSharp.Wasm.PlanEditor

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Gui
open FSharp.Wasm.Data
open FSharp.Wasm.Edit
open FSharp.Wasm.Review
open FSharp.Wasm.Markdown

module Panels =

    let private Pad = 12.0f
    let private BoxHeight = 104.0f

    let private lineSpan (r: Passage) : string =
        if r.From.Line = r.To.Line then "line " + string (r.From.Line + 1)
        else "lines " + string (r.From.Line + 1) + "–" + string (r.To.Line + 1)

    let private heading (review: Review) (target: Target) : string =
        let number (id: int) = match review.TryComment id with Some c -> Export.label c | None -> ""
        match target with
        | OnPassage(Some r) -> "Comment on " + lineSpan r
        | OnPassage None -> "Comment on the whole document"
        | Change id -> "Edit " + number id
        | Respond id -> "Reply to " + number id
        | Title -> "Rename the document"

    let private action (target: Target) : string =
        match target with
        | OnPassage _ -> "Add comment"
        | Change _ -> "Save"
        | Respond _ -> "Reply"
        | Title -> "Rename"

    let private composer (s: Screen) (width: float32) (c: Composer) : Scene * float32 =
        let ui = s.Ui
        let th = ui.Theme
        let inner = width - Pad * 2.0f
        let kinds, kindsHeight =
            match c.Target with
            | OnPassage _ | Change _ ->
                Screen.buttons ui inner
                    [ for k in Kind.all ->
                        "kind/" + Kind.name k, (if k = c.Kind then Button.Primary else Button.Secondary), Kind.name k,
                        Set(fun m -> { m with Composer = m.Composer |> Option.map (fun c -> { c with Kind = k }); Ui = { m.Ui with Focus = Some "composer" } }) ]
            | Respond _ | Title -> Empty, 0.0f
        let flow = s.Caches.Box
        let box =
            CodeEditor.view ui "composer" (heading s.Review c.Target)
                { CodeEditor.make flow c.Text.Buffer with
                    Width = inner; Height = BoxHeight; Font = th.Font; Numbers = false; Scroll = c.Text.Scroll
                    Active = Ui.isFocused ui "composer"
                    OnScroll = fun v -> Screen.set s (fun m -> { m with Composer = m.Composer |> Option.map (fun c -> { c with Text = { c.Text with Scroll = v } }) })
                    OnPlace = fun p extend -> Screen.send s (ComposePlace(p, extend))
                    OnSelect = fun a z -> Screen.send s (ComposeSelect(a, z)) }
        let placeholder =
            if Editing.text c.Text <> "" then Empty
            else
                let hint =
                    match c.Target, c.Kind with
                    | Respond _, _ -> "Your answer"
                    | Title, _ -> "Name of the document"
                    | _, Kind.Remove -> "Why it should go (optional)"
                    | _, Kind.Keep -> "Why it must stay (optional)"
                    | _, Kind.Question -> "What do you want to know?"
                    | _ -> "What should be changed here?"
                shift 16.0f 11.0f (Screen.label ui 13.0f th.TextMuted hint)
        let actions, actionsHeight =
            Screen.buttons ui inner
                [ "composer/submit", Button.Primary, action c.Target, Submit
                  "composer/cancel", Button.Ghost, "Cancel", Cancel ]
        let top = 24.0f
        let boxTop = top + (if kindsHeight > 0.0f then kindsHeight + 8.0f else 0.0f)
        let height = boxTop + BoxHeight + 8.0f + actionsHeight
        shift Pad 0.0f
            (Group [ Screen.label ui th.FontSize th.Text (heading s.Review c.Target)
                     shift 0.0f top kinds
                     shift 0.0f boxTop (Group [ box; placeholder; rectangle { bounds 0.0f 0.0f inner BoxHeight; radius 4.0f; stroke th.Border 1.0f; fill Color.Transparent } ])
                     shift 0.0f (boxTop + BoxHeight + 8.0f) actions ]),
        height

    let private oneLine (t: string) : string = t.Replace("\n", " ")

    let private commentNode (ui: Ui<Msg>) (width: float32) (depth: int) (c: Comment) : Tree.Node =
        let px = ui.Theme.FontSize
        let detail = match c.Status with Open -> Kind.name c.Kind | other -> Status.name other
        let room = width - 72.0f - float32 depth * 18.0f - Ui.textWidth ui px detail
        { Id = "c" + string c.Id
          Label = Screen.ellipsis ui px room (Export.label c + "  " + oneLine (if c.Body = "" then c.Quote else c.Body))
          Detail = detail
          Children =
            c.Replies
            |> List.mapi (fun i r ->
                Tree.leaf ("c" + string c.Id + "." + string i) (Screen.ellipsis ui px (room - 40.0f) (Author.name r.Author + ": " + oneLine r.Body))) }

    /// The tree of what is listed: under the headings of the text, or in the order of the text.
    let roots (s: Screen) (width: float32) : Tree.Node list =
        let ui = s.Ui
        let listed = Model.visible s.Model.Filter s.Review.Comments
        if not s.Model.ByHeading then listed |> List.map (commentNode ui width 0)
        else
            let rec section (depth: int) (x: Section) : Tree.Node =
                { Id = "h" + string x.Line
                  Label = Screen.ellipsis ui ui.Theme.FontSize (width - 90.0f - float32 depth * 18.0f) x.Title
                  Detail = ""
                  Children = (x.Comments |> List.map (commentNode ui width (depth + 1))) @ (x.Sections |> List.map (section (depth + 1))) }
            let snapshot = { s.Review.Snapshot with Comments = listed }
            let top = Sections.tree (Outline.headings (s.Caches.Parsed.Get snapshot.Lines)) snapshot
            (top.Comments |> List.map (commentNode ui width 0)) @ (top.Sections |> List.map (section 0))

    /// A heading starts open, the replies of a comment closed.
    let isOpen (m: Model) (id: string) : bool = id.StartsWith "h" <> m.Toggled.Contains id

    let private dot (s: Screen) : Tree.Node -> Color -> Scene =
        fun node _ ->
            match s.Review.Comments |> List.tryFind (fun c -> "c" + string c.Id = node.Id) with
            | Some c -> rectangle { bounds 4.0f 4.0f 8.0f 8.0f; radius 4.0f; fill (Screen.kindColor s.Ui.Theme c.Kind) }
            | None -> Empty

    let private tree (s: Screen) (width: float32) (height: float32) : Scene =
        let ui = s.Ui
        let th = ui.Theme
        let nodes = roots s width
        if nodes.IsEmpty then
            let what =
                if s.Review.Comments.IsEmpty then [ "No comments yet."; "Select a passage and press Ctrl+M."; "Ctrl+Shift+M comments the whole document." ]
                else [ "Nothing to show." ]
            Group(what |> List.mapi (fun i t -> shift Pad (8.0f + float32 i * 22.0f) (Screen.label ui th.FontSize th.TextMuted t)))
        else
            let count = max 1 (int (height / Tree.rowHeight ui))
            s.Caches.TreeCount <- count
            let rows = Tree.rows (isOpen s.Model) nodes
            let first = max 0 (min (rows.Length - count) s.Model.TreeFirst)
            let selected = "c" + string s.Model.Selected
            let props =
                { Tree.make nodes selected (isOpen s.Model)
                    (fun id ->
                        let number = id.Substring 1
                        if id.StartsWith "h" then Screen.send s (Jump(int number))
                        else Screen.send s (Select(int (number.Split('.').[0]))))
                    (fun id -> Screen.set s (fun m -> { m with Toggled = (if m.Toggled.Contains id then m.Toggled.Remove id else m.Toggled.Add id) }))
                  with First = first; Count = count; Width = width; Icon = dot s }
            Reactive(
                (fun e ->
                    match e with
                    | Scroll d when d.Y <> 0.0f ->
                        let step = max 1 (int (abs d.Y * 3.0f))
                        let next = max 0 (min (rows.Length - count) (if d.Y > 0.0f then first - step else first + step))
                        Screen.set s (fun m -> { m with TreeFirst = next })
                        true
                    | _ -> false),
                Group [ rectangle { bounds 0.0f 0.0f width height; fill th.Surface }
                        Tree.view ui "tree" "Comments" props ])

    let private fence (quote: string) : string =
        let rec grow (n: int) =
            let f = String.replicate n "`"
            if quote.Contains f then grow (n + 1) else f
        grow 3

    /// The comment as a small document: what it says, the passage it was made on, and the answers.
    let private cardText (lines: string[]) (c: Comment) : string =
        [ yield "**" + Export.label c + "** · " + Kind.name c.Kind + " · " + Status.name c.Status + " · " + Author.name c.Author + " · " + Dates.stamp c.Created
          if c.Body <> "" then
              yield ""
              yield c.Body
          match Anchor.state lines c with
          | Edited ->
              yield ""
              yield "*The passage was changed since it was commented.*"
          | Lost ->
              yield ""
              yield "*The passage is gone.*"
          | _ -> ()
          if c.Quote <> "" then
              let f = fence c.Quote
              yield ""
              yield f
              yield c.Quote
              yield f
          for r in c.Replies do
              yield ""
              yield "---"
              yield ""
              yield "**" + Author.name r.Author + "** · " + Dates.stamp r.Created
              yield ""
              yield r.Body ]
        |> String.concat "\n"

    let private card (s: Screen) (width: float32) (height: float32) (c: Comment) : Scene =
        let ui = s.Ui
        let th = ui.Theme
        let actions, actionsHeight =
            Screen.buttons ui (width - Pad * 2.0f)
                [ "card/done", Button.Primary, (if c.Status = Open then "Done" else "Reopen"), SetStatus(c.Id, (if c.Status = Open then Done else Open))
                  "card/reply", Button.Secondary, "Reply", Compose(Respond c.Id)
                  "card/edit", Button.Secondary, "Edit", Compose(Change c.Id)
                  if c.Status = Open then "card/dismiss", Button.Ghost, "Dismiss", SetStatus(c.Id, Dismissed)
                  "card/delete", Button.Ghost, "Delete", Delete c.Id ]
        let body = max 0.0f (height - actionsHeight - 16.0f)
        let lines, nodes = s.Caches.CardNodes.Get(cardText s.Review.Lines c)
        let view =
            MarkdownView.view ui "card" ("Comment " + Export.label c)
                { MarkdownView.make s.Caches.Card nodes lines with
                    Width = width; Height = body; Scroll = s.Model.CardScroll; Size = 13.0f
                    OnScroll = fun v -> Screen.set s (fun m -> { m with CardScroll = v }) }
        Group [ rectangle { bounds 0.0f 0.0f width 1.0f; fill th.Border }
                shift 0.0f 1.0f view
                shift Pad (body + 8.0f) actions ]

    let private header (s: Screen) (width: float32) : Scene * float32 =
        let ui = s.Ui
        let th = ui.Theme
        let open' = s.Review.Comments |> List.filter (fun c -> c.Status = Open) |> List.length
        let filter, next =
            match s.Model.Filter with
            | Pending -> "Open", Everything
            | Everything -> "All", Resolved
            | Resolved -> "Resolved", Pending
        let actions, actionsHeight =
            Screen.buttons ui (width - Pad * 2.0f)
                [ "panel/add", Button.Primary, "+ Comment", (EditorCommands.find "comment.add").Run s.Model
                  "panel/filter", Button.Secondary, filter, Set(fun m -> { m with Filter = next; TreeFirst = 0 })
                  "panel/order", Button.Secondary, (if s.Model.ByHeading then "By heading" else "In order"), Set(fun m -> { m with ByHeading = not m.ByHeading; TreeFirst = 0 }) ]
        Group [ shift Pad 10.0f (Screen.label ui 15.0f th.Text ("Comments · " + string open' + " open"))
                shift Pad 36.0f actions ],
        36.0f + actionsHeight + 10.0f

    let view (s: Screen) (width: float32) (height: float32) : Scene =
        let th = s.Ui.Theme
        let head, headHeight = header s width
        let box, boxHeight =
            match s.Model.Composer with
            | Some c ->
                let scene, h = composer s width c
                scene, h + 12.0f
            | None -> Empty, 0.0f
        let top = headHeight + boxHeight
        let room = max 0.0f (height - top)
        let looked = s.Review.TryComment s.Model.Selected |> Option.filter (fun _ -> s.Model.Composer.IsNone)
        let treeHeight = if looked.IsSome then Scalar.floor (room * 0.45f) else room
        Semantic(Semantics.create "comments" Role.Region "Comments",
                 Group [ rectangle { bounds 0.0f 0.0f width height; fill th.Surface }
                         head
                         shift 0.0f headHeight box
                         shift 0.0f top (Clip(Rect.create 0.0f 0.0f width treeHeight, tree s width treeHeight))
                         match looked with
                         | Some c -> shift 0.0f (top + treeHeight) (card s width (room - treeHeight) c)
                         | None -> Empty ])
