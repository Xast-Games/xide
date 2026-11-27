package org.xast.xide.rust_file_plugin

import java.nio.file.Path

import org.xast.xide.core.editor.EditorError
import org.xast.xide.plugin.{Claim, Contribution, EditorHost, EditorProvider, EditorSession, PluginId, XidePlugin}
import org.xast.xide.ui.editor.TextEditorSession

class RustFilePlugin extends XidePlugin:

   override def id: PluginId = PluginId("rust-file")

   override def name: String = "Rust"

   override def contributions: List[Contribution] = List(Contribution.FileType(RustFiles))

object RustFiles extends EditorProvider:

   override def claim(file: Path): Claim =
      if Option(file.getFileName).exists(_.toString.endsWith(".rs")) then Claim.Edit else Claim.No

   override def open(file: Path, host: EditorHost): Either[EditorError, EditorSession] =
      TextEditorSession.open(file, host)
