package org.xast.xide.ui.app

import java.nio.file.Path

import scala.collection.mutable
import scala.util.control.NonFatal

import org.xast.xide.core.app.TabId
import org.xast.xide.core.editor.EditorError
import org.xast.xide.core.log.Log
import org.xast.xide.plugin.{EditorHost, EditorProvider, EditorProviders, EditorSession}

final class EditorSessions(
   providers: List[EditorProvider],
   fallbacks: List[EditorProvider],
):

   private val sessions: mutable.Map[TabId, EditorSession] = mutable.Map.empty

   def open(id: TabId, file: Path, host: EditorHost): Either[EditorError, EditorSession] =
      val provider = EditorProviders.choose(providers, file)
         .orElse(EditorProviders.choose(fallbacks, file))

      provider.toRight(EditorError("no editor can open it")).flatMap: provider =>
         provider.open(file, host).map: session =>
            sessions(id) = session
            session

   def get(id: TabId): Option[EditorSession] =
      sessions.get(id)

   def close(id: TabId): Unit =
      sessions.remove(id).foreach: session =>
         try
            session.close()
         catch
            case NonFatal(e) => Log.error(s"Cannot close editor ${session.getClass.getName}", e)
