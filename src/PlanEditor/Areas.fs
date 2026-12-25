/// The pages beside the text, and what lies over them: the documents, the export, the revision that came back, the keys.
namespace FSharp.Wasm.PlanEditor

open FSharp.Math
open FSharp.Graphics.Scene
open FSharp.Gui
open FSharp.Gui.Review
open FSharp.Wasm.Data
open FSharp.Wasm.Review

module Areas =

    let documents (s: Screen) (width: float32) (height: float32) : Scene =
        let picked = if s.Documents |> List.exists (fun d -> d.Id = s.Model.Picked) then s.Model.Picked else s.Current
        let action (id: string) (variant: Button.Variant) (text: string) (msg: Msg) = id, { Button.make text (fun () -> Screen.send s msg) with Variant = variant }
        DocumentList.view s.Ui "documents"
            { Heading = "Documents"
              Rows =
                [ for d in s.Documents ->
                    { Id = d.Id
                      Title = (if d.Info = "" || d.Info = d.Name then d.Name else d.Name + " — " + d.Info)
                      Detail = string d.Size + (if d.Size = 1 then " comment · " else " comments · ") + Dates.stamp d.Modified } ]
              Picked = picked
              Actions =
                [ action "docs/open" Button.Primary "Open" (OpenDocument picked)
                  action "docs/new" Button.Secondary "New" NewDocument
                  action "docs/file" Button.Secondary "Open file…" ImportFile
                  action "docs/remove" Button.Ghost "Delete" (RemoveDocument picked) ]
              Width = width
              Height = height
              OnPick = fun id -> Screen.set s (fun m -> { m with Picked = id })
              OnOpen = fun id -> Screen.send s (OpenDocument id) }

    /// `text` is that of the picked output.
    let export (s: Screen) (text: string) (width: float32) (height: float32) : Scene =
        ExportPage.view s.Ui
            { Picked = s.Model.Output
              Lines = s.Caches.Lines.Get text
              Flow = s.Caches.Output
              Scroll = s.Model.OutputScroll
              OnPick = fun o -> Screen.set s (fun m -> { m with Output = o; OutputScroll = 0.0f })
              OnScroll = fun v -> Screen.set s (fun m -> { m with OutputScroll = v })
              OnCopy = fun () -> Screen.send s (CopyOutput s.Model.Output)
              OnSave = fun () -> Screen.send s (SaveOutput s.Model.Output)
              OnPaste = fun () -> Screen.send s PasteAnswer
              OnFile = fun () -> Screen.send s AnswerFile }
            width height

    let answer (s: Screen) (window: Vec2) (r: Response) : Scene =
        RevisionDialog.view s.Ui window s.Review r (fun requestedOnly -> Screen.send s (Apply requestedOnly)) (fun () -> Screen.send s Cancel)

    let help (s: Screen) (window: Vec2) : Scene =
        Shortcuts.view s.Ui window EditorCommands.groups EditorCommands.all (fun () -> Screen.set s (fun m -> { m with Help = false }))
