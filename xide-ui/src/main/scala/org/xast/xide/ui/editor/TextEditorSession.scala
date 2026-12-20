package org.xast.xide.ui.editor

import java.nio.file.{Files, Path}
import java.util.concurrent.{CancellationException, CompletableFuture, CompletionException}
import javax.swing.{SwingUtilities, Timer}

import scala.swing.{BorderPanel, Component}

import org.xast.xide.core.diagnostic.{Diagnostic, TextPosition, TextRange}
import org.xast.xide.core.editor.{EditorError, Intent}
import org.xast.xide.core.file.{TextFile, TextFormat}
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.discard
import org.xast.xide.plugin.{Claim, EditorHost, EditorProvider, EditorSession, LanguageSupport, TextDocument, TextEdit}
import org.xast.xide.ui.navigation.{Definition, Found, Navigator}
import org.xast.xide.ui.syntax.{SyntaxDocument, SyntaxLanguage}
import org.xast.xide.ui.utils.XideStyle

final class TextEditorSession private (
   file: Path,
   format: TextFormat,
   content: String,
   startsDirty: Boolean,
   host: EditorHost,
   language: Option[SyntaxLanguage],
   navigator: Option[Navigator],
) extends EditorSession:

   private var isDirty: Boolean = startsDirty
   private var request: Option[CompletableFuture[Found]] = None
   private val status: EditorStatus = new EditorStatus()
   private val editor: EditorComponent = new EditorComponent(
      content,
      status,
      () => setDirty(true),
      language.map(SyntaxDocument(_, XideStyle.getCurrent().theme.syntax)),
      goToDefinition,
      linkAt,
      at => navigator.flatMap(_.complete(file, editor.getContent, at)),
      language.flatMap(_.support.lineComment),
   )

   private val activity: Timer = new Timer(TextEditorSession.activityMs, _ =>
      status.setActivity(navigator.flatMap(_.status(file)))
   )

   navigator.foreach: navigator =>
      navigator.warm(file)
      activity.start()

   override val component: Component = new BorderPanel:
      layout(editor) = BorderPanel.Position.Center
      layout(status) = BorderPanel.Position.South

   override def dirty: Boolean = isDirty

   override def handle(intent: Intent): Either[EditorError, Unit] = intent match
      case Intent.Save      => TextFile.write(file, editor.getContent, format).map(_ => saved())
      case Intent.Undo      => Right(editor.dispatch(EditorAction.Undo))
      case Intent.Redo      => Right(editor.dispatch(EditorAction.Redo))
      case Intent.Cut       => Right(editor.dispatch(EditorAction.Cut))
      case Intent.Copy      => Right(editor.dispatch(EditorAction.Copy))
      case Intent.Paste     => Right(editor.dispatch(EditorAction.RequestPaste))
      case Intent.Delete    => Right(editor.dispatch(EditorAction.Delete))
      case Intent.SelectAll => Right(editor.dispatch(EditorAction.SelectAll))
      case Intent.GoToDefinition => Right(goToDefinition(editor.caret))
      case Intent.Complete => Right(editor.completeNow())

   override def showDiagnostics(source: String, found: Vector[Diagnostic]): Unit =
      editor.showDiagnostics(source, found)

   override def reveal(at: TextPosition): Unit =
      editor.reveal(at)

   override val document: Option[TextDocument] = Some(new TextDocument:
      override def content: String = editor.getContent

      override def replace(edits: Vector[TextEdit]): Unit =
         editor.dispatch(EditorAction.ReplaceAll(edits.map: edit =>
            (Position(edit.range.start.line, edit.range.start.column), Position(edit.range.end.line, edit.range.end.column), edit.text)
         ))
   )

   override def close(): Unit =
      activity.stop()
      editor.dispose()

   private def saved(): Unit =
      setDirty(false)
      navigator.foreach(_.saved(file))

   private def goToDefinition(at: TextPosition): Unit =
      navigator.flatMap(_.find(file, editor.getContent, at)) match
         case None =>
            editor.hint("Go to definition does not know this kind of file")

         case Some(found) =>
            request = Some(found)
            editor.busy(() => 
               request = None
               discard(found.cancel(true))
            )
            discard(found.whenComplete((result, error) => SwingUtilities.invokeLater(() => finished(found, result, error))))

   private def finished(found: CompletableFuture[Found], result: Found, error: Throwable): Unit =
      if request.contains(found) then
         request = None
         editor.done()

         Option(result) match
            case Some(Found(_, Vector(definition), _)) => show(definition)
            case Some(Found(_, definitions, _)) if definitions.nonEmpty =>
               editor.choose(definitions.take(TextEditorSession.choices).map(definition => TextEditorSession.label(definition) -> (() => show(definition))))
            case Some(Found(Some(name), _, _)) => editor.hint(s"Cannot find the definition of `$name`")
            case Some(Found(None, _, _)) => editor.hint("There is no name here")

            case None =>
               error match
                  case _: CancellationException => ()
                  case e: CompletionException if e.getCause.isInstanceOf[CancellationException] => ()
                  case e =>
                     Log.error("Go to definition failed", e)
                     editor.hint("Go to definition failed, see the log")

   private def linkAt(at: TextPosition): Option[CompletableFuture[Option[TextRange]]] =
      navigator.flatMap(_.find(file, editor.getContent, at)).map: found =>
         val range = found.thenApply(result => result.range.filter(_ => result.definitions.nonEmpty))
         discard(range.whenComplete((_, _) => if range.isCancelled then discard(found.cancel(false))))
         range

   private def show(definition: Definition): Unit =
      host.openFile(definition.file, Some(definition.range.start))

   private def setDirty(value: Boolean): Unit =
      if value != isDirty then
         isDirty = value
         host.dirtyChanged(value)

object TextEditorSession:

   private val choices = 30
   private val activityMs = 250
   private val versioned = """[\w.-]+-\d+\.\d+[\w.+-]*"""

   private def label(definition: Definition): String =
      val parts = (0 until definition.file.getNameCount).map(definition.file.getName(_).toString)
      val versioned = parts.lastIndexWhere(_.matches(TextEditorSession.versioned))
      val where = (if definition.library && versioned >= 0 then parts.drop(versioned) else parts.takeRight(3)).mkString("/")
      s"${definition.container.fold("")(_ + "::")}${definition.name}   $where:${definition.range.start.line + 1}"

   def open(file: Path, host: EditorHost, languages: List[LanguageSupport], navigator: Option[Navigator]): Either[EditorError, TextEditorSession] =
      lazy val language = SyntaxLanguage.forFile(languages, file)

      if Files.isDirectory(file) then
         Left(EditorError("it is a folder"))
      else if !Files.exists(file) then
         Right(new TextEditorSession(file, TextFormat.detect(""), "", startsDirty = true, host, language, navigator))
      else
         TextFile.read(file).map((text, format) =>
            new TextEditorSession(file, format, text, startsDirty = false, host, language, navigator)
         )

final class TextEditorProvider(languages: List[LanguageSupport], navigator: Option[Navigator] = None) extends EditorProvider:

   override def claim(file: Path): Claim =
      if Files.isRegularFile(file) && TextFile.isBinary(file) then 
         Claim.No 
      else 
         Claim.Edit

   override def open(file: Path, host: EditorHost): Either[EditorError, EditorSession] =
      TextEditorSession.open(file, host, languages, navigator)
