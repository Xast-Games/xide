package org.xast.xide.ui.app

import java.nio.file.{Files, Path}

import scala.swing.{Component, Label}

import org.xast.xide.core.app.TabId
import org.xast.xide.core.editor.{EditorError, Intent}
import org.xast.xide.plugin.{Claim, EditorHost, EditorProvider, EditorProviders, EditorSession}
import org.xast.xide.ui.editor.{BinaryFileProvider, TextEditorProvider}

class EditorSessionsTest extends munit.FunSuite:

   private final class Named(val name: String) extends EditorSession:
      override def component: Component = Label(name)
      override def dirty: Boolean = false
      override def handle(intent: Intent): Either[EditorError, Unit] = Right(())
      override def close(): Unit = ()

   private def provider(name: String, claim: Claim): EditorProvider =
      val answer = claim
      new EditorProvider:
         override def claim(file: Path): Claim = answer
         override def open(file: Path, host: EditorHost): Either[EditorError, EditorSession] = Right(Named(name))

   private val host: EditorHost = new EditorHost:
      override def dirtyChanged(dirty: Boolean): Unit = ()
      override def openFile(file: Path, at: Option[org.xast.xide.core.diagnostic.TextPosition]): Unit = ()

   private val dir = FunFixture[Path](
      setup    = _ => Files.createTempDirectory("xide"),
      teardown = _ => (),
   )

   dir.test("text goes to the text editor, binary files to the binary screen"): dir =>
      val text = Files.writeString(dir.resolve("main.rs"), "fn main() {}\n")
      val glb = Files.write(dir.resolve("model.glb"), Array[Byte](0x67, 0x6c, 0x54, 0x46, 0x02, 0x00, 0x00, 0x00))
      val texts = TextEditorProvider(Nil)
      val fallbacks = List(texts, BinaryFileProvider)

      assertEquals(EditorProviders.choose(fallbacks, text), Some(texts))
      assertEquals(EditorProviders.choose(fallbacks, glb), Some(BinaryFileProvider))
      assertEquals(EditorProviders.choose(fallbacks, dir.resolve("new.txt")), Some(texts))
      assertEquals(EditorProviders.choose(fallbacks, dir), Some(texts))

   test("a plugin that claims the file wins over the fallbacks"):
      val sessions = EditorSessions(List(provider("plugin", Claim.Preview)), List(provider("text", Claim.Edit)))
      val opened = sessions.open(TabId(1), Path.of("a.glb"), host)

      assertEquals(opened.map(_.asInstanceOf[Named].name), Right("plugin"))
      assert(sessions.get(TabId(1)).isDefined)

   test("nobody claims the file, so it is not opened"):
      val sessions = EditorSessions(List(provider("plugin", Claim.No)), List(provider("text", Claim.No)))

      assertEquals(sessions.open(TabId(1), Path.of("a.bin"), host).map(_ => ()), Left(EditorError("no editor can open it")))
      assert(sessions.get(TabId(1)).isEmpty)
