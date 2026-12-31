/// Everything the editor can do, once: the toolbar, the palette, the help and the keyboard are read from this list.
namespace FSharp.Wasm.PlanEditor

open FSharp.Gui
open FSharp.Gui.Review
open FSharp.Graphics.Icons
open FSharp.Wasm.Edit
open FSharp.Wasm.Icons
open FSharp.Wasm.Info
open FSharp.Wasm.Review

module EditorCommands =

    /// What a new comment is about: the selection, else the line of the caret.
    let passage (m: Model) : Passage =
        let b = m.Text.Buffer
        if Buffer.hasSelection b then
            let a, z = Buffer.range b
            { From = a; To = z }
        else
            let line = b.Caret.Line
            { From = { Line = line; Col = 0 }; To = { Line = line; Col = b.Lines.[line].Length } }

    let private icon (i: Icon) = Commands.withIcon (fun size color -> IconScene.view size color i)
    let private command id group title keys (msg: Msg) = Commands.make id group title keys (fun (_: Model) -> msg)
    let private selected (m: Model) = m.Panel.Selected <> 0
    let private toMode (id: string) (title: string) (key: string) (mode: Mode) =
        command id "View" title [ key ] (Set(fun m -> { m with Mode = mode; Area = Write })) |> Commands.whenActive (fun (m: Model) -> m.Mode = mode)

    let all : Command<Model, Msg> list =
        [ command "doc.new" "Document" "New document" [] NewDocument |> icon Lucide.filePlus
          command "doc.open" "Document" "Open a Markdown, Word or PDF file…" [ "Ctrl+O" ] ImportFile |> icon Lucide.folderOpen
          command "doc.save" "Document" "Download the Markdown" [ "Ctrl+S" ] DownloadDocument |> icon Lucide.save
          command "doc.pdf" "Document" "Download as PDF" [ "Ctrl+Shift+E" ] DownloadPdf |> icon Lucide.filePlus
          command "doc.word" "Document" "Download as Word" [] DownloadWord |> icon Lucide.fileSignature
          command "doc.web" "Document" "Download as web page" [] DownloadWeb |> icon Lucide.code
          command "doc.rename" "Document" "Rename the document" [] (Comments(Compose Title)) |> icon Lucide.pencil
          command "doc.list" "Document" "All documents" [] (Set(fun m -> { m with Area = Documents })) |> icon Lucide.folder

          command "edit.undo" "Edit" "Undo" [ "Ctrl+Z"; "Undo" ] Undo |> icon Lucide.undo2
          command "edit.redo" "Edit" "Redo" [ "Ctrl+Y"; "Redo" ] Redo |> icon Lucide.redo2
          command "edit.copy" "Edit" "Copy the selection" [ "Ctrl+C" ] CopyText |> icon Lucide.copy
          command "edit.cut" "Edit" "Cut the selection" [ "Ctrl+X" ] CutText |> icon Lucide.scissors
          command "edit.paste" "Edit" "Paste" [ "Ctrl+V" ] PasteText |> icon Lucide.clipboardPaste

          Commands.make "comment.add" "Comment" "Comment the selection, or save" [ "Ctrl+M"; "Ctrl+Enter" ] (fun (m: Model) ->
              Comments(if m.Panel.Composer.IsSome then Submit else Compose(OnPassage(Some(passage m)))))
          |> icon Lucide.plus
          command "comment.whole" "Comment" "Comment on the whole document" [ "Ctrl+Shift+M" ] (Comments(Compose(OnPassage None))) |> icon Lucide.quote
          command "comment.next" "Comment" "Next comment" [ "Ctrl+G" ] (Comments(Step 1)) |> icon Lucide.arrowDown
          command "comment.previous" "Comment" "Previous comment" [ "Ctrl+Shift+G" ] (Comments(Step -1)) |> icon Lucide.arrowUp
          Commands.make "comment.done" "Comment" "Mark the comment done or open" [ "Ctrl+D" ] (fun (m: Model) -> Comments(ToggleDone m.Panel.Selected))
          |> Commands.whenEnabled selected |> icon Lucide.check
          Commands.make "comment.delete" "Comment" "Delete the comment" [] (fun (m: Model) -> Comments(Delete m.Panel.Selected)) |> Commands.whenEnabled selected |> icon Lucide.trash2

          toMode "view.both" "Source and preview" "Ctrl+0" Both |> icon Lucide.columns2
          toMode "view.source" "Source only" "Ctrl+1" Source |> icon Lucide.code
          toMode "view.preview" "Preview only" "Ctrl+2" Preview |> icon Lucide.eye
          command "view.tree" "View" "Comments by heading or in order" [] (Set(fun m -> { m with Panel = { m.Panel with ByHeading = not m.Panel.ByHeading; TreeFirst = 0 } }))
          |> Commands.whenActive (fun m -> m.Panel.ByHeading) |> icon Lucide.listTree
          command "view.navigation" "View" "Names of the areas" [] (Set(fun m -> { m with Collapsed = not m.Collapsed }))

          command "ai.copy" "AI" "Copy the review for the AI" [ "Ctrl+Shift+C" ] (CopyOutput Bundle) |> icon Lucide.upload
          command "ai.export" "AI" "Export the review…" [ "Ctrl+E" ] (Set(fun m -> { m with Area = Export })) |> icon Lucide.download
          command "ai.apply" "AI" "Paste the AI's answer" [ "Ctrl+Shift+V" ] PasteAnswer |> icon Lucide.clipboardPaste
          command "ai.file" "AI" "Apply the AI's answer from a file…" [] AnswerFile

          command "view.pictures" "View" "Load pictures from elsewhere" [] LoadPictures
          |> Commands.whenEnabled (fun (m: Model) ->
              m.Text.Buffer.Lines |> Array.exists (fun l -> l.Contains "![")
              && not (PlanPictures.waiting m.Allowed (MarkdownElement.read (String.concat "\n" m.Text.Buffer.Lines))).IsEmpty)
          |> icon Lucide.eye

          command "app.palette" "Help" "All commands…" [ "Ctrl+K" ] (Set(fun m -> { m with Palette = Some Palette.start; Ui = { m.Ui with Focus = Some Palette.id } }))
          |> icon Lucide.command
          command "app.help" "Help" "Keyboard shortcuts" [ "F1"; "?" ] (Set(fun m -> { m with Help = not m.Help })) |> icon Lucide.circleHelp
          command "app.leave" "Help" "Close what is open" [ "Escape" ] Cancel ]

    let groups = [ "Document"; "Edit"; "Comment"; "View"; "AI"; "Help" ]

    let find (id: string) : Command<Model, Msg> = all |> List.find (fun c -> c.Id = id)

    /// The chords that move a caret or take a word belong to the text that is edited; every other chord is a command.
    let private editingChords =
        set [ for k in [ "A"; "Left"; "Right"; "Home"; "End"; "Backspace"; "Delete" ] do
                yield "Ctrl+" + k
                yield "Ctrl+Shift+" + k ]

    let isCommand (key: string) : bool =
        key = "Undo" || key = "Redo" || key = "Escape" || key = "F1" || (key.StartsWith "Ctrl+" && not (editingChords.Contains key))
