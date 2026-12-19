package org.xast.xide.ui.editor

import java.nio.file.{Files, Path}

import scala.swing.{BorderPanel, Component}

import org.xast.xide.core.diagnostic.Diagnostic
import org.xast.xide.core.editor.{EditorError, Intent}
import org.xast.xide.core.file.{TextFile, TextFormat}
import org.xast.xide.plugin.{Claim, EditorHost, EditorProvider, EditorSession, LanguageSupport}
import org.xast.xide.ui.syntax.{SyntaxDocument, SyntaxLanguage, SyntaxTheme}
import org.xast.xide.ui.utils.XideStyle

final class TextEditorSession private (
   file: Path,
   format: TextFormat,
   content: String,
   startsDirty: Boolean,
   host: EditorHost,
   language: Option[SyntaxLanguage],
) extends EditorSession:

   private var isDirty: Boolean = startsDirty
   private val status: EditorStatus = new EditorStatus()
   private val editor: EditorComponent = new EditorComponent(
      content,
      status,
      () => setDirty(true),
      language.map(SyntaxDocument(_, SyntaxTheme.forDarkTheme(XideStyle.getCurrent().isDarkTheme))),
   )

   override val component: Component = new BorderPanel:
      layout(editor) = BorderPanel.Position.Center
      layout(status) = BorderPanel.Position.South

   override def dirty: Boolean = isDirty

   override def handle(intent: Intent): Either[EditorError, Unit] = intent match
      case Intent.Save      => TextFile.write(file, editor.getContent, format).map(_ => setDirty(false))
      case Intent.Undo      => Right(editor.dispatch(EditorAction.Undo))
      case Intent.Redo      => Right(editor.dispatch(EditorAction.Redo))
      case Intent.Cut       => Right(editor.dispatch(EditorAction.Cut))
      case Intent.Copy      => Right(editor.dispatch(EditorAction.Copy))
      case Intent.Paste     => Right(editor.dispatch(EditorAction.RequestPaste))
      case Intent.Delete    => Right(editor.dispatch(EditorAction.Delete))
      case Intent.SelectAll => Right(editor.dispatch(EditorAction.SelectAll))

   override def showDiagnostics(source: String, found: Vector[Diagnostic]): Unit =
      editor.showDiagnostics(source, found)

   override def close(): Unit =
      editor.dispose()

   private def setDirty(value: Boolean): Unit =
      if value != isDirty then
         isDirty = value
         host.dirtyChanged(value)

object TextEditorSession:

   def open(file: Path, host: EditorHost, languages: List[LanguageSupport]): Either[EditorError, TextEditorSession] =
      lazy val language = SyntaxLanguage.forFile(languages, file)

      if Files.isDirectory(file) then
         Left(EditorError("it is a folder"))
      else if !Files.exists(file) then
         Right(new TextEditorSession(file, TextFormat.detect(""), "", startsDirty = true, host, language))
      else
         TextFile.read(file).map((text, format) =>
            new TextEditorSession(file, format, text, startsDirty = false, host, language)
         )

final class TextEditorProvider(languages: List[LanguageSupport]) extends EditorProvider:

   override def claim(file: Path): Claim =
      if Files.isRegularFile(file) && TextFile.isBinary(file) then 
         Claim.No 
      else 
         Claim.Edit

   override def open(file: Path, host: EditorHost): Either[EditorError, EditorSession] =
      TextEditorSession.open(file, host, languages)
