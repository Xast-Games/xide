package org.xast.xide.plugin

import java.nio.file.Path

import org.xast.xide.core.editor.EditorError

class GoodPlugin extends XidePlugin:
   override def id: PluginId = PluginId("good")
   override def name: String = "Good"
   override def contributions: List[Contribution] = Nil

class SameIdPlugin extends GoodPlugin

class BrokenPlugin extends XidePlugin:
   throw IllegalStateException("broken")

   override def id: PluginId = PluginId("broken")
   override def name: String = "Broken"
   override def contributions: List[Contribution] = Nil

class BrokenContributionsPlugin extends GoodPlugin:
   override def id: PluginId = PluginId("broken-contributions")
   override def contributions: List[Contribution] = throw IllegalStateException("broken")

class OtherPlugin extends GoodPlugin:
   override def id: PluginId = PluginId("other")

final class FixedProvider(answer: Path => Claim) extends EditorProvider:
   override def claim(file: Path): Claim = answer(file)
   override def open(file: Path, host: EditorHost): Either[EditorError, EditorSession] =
      Left(EditorError("not needed"))
