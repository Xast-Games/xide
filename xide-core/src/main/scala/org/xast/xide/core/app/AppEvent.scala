package org.xast.xide.core.app

import java.nio.file.Path

import org.xast.xide.core.config.{ConfigField, XideConfig}
import org.xast.xide.core.diagnostic.{Diagnostic, ProblemOrigin, TextPosition}
import org.xast.xide.core.editor.{EditorError, Intent}

enum AppEvent:
   case FileChosen(file: Path, exists: Boolean)
   case FolderChosen(dir: Path)
   case RecentCleared

   case OpenFile(file: Path, at: Option[TextPosition] = None)
   case SessionOpened(id: TabId, onDisk: Boolean)
   case SessionOpenFailed(id: TabId, error: EditorError)
   case DirtyChanged(id: TabId, dirty: Boolean)

   case TabSelected(id: TabId)
   case TabMoved(id: TabId, to: Int)
   case ToolClicked(id: ToolId)
   case ToolShown(id: ToolId)
   case BottomPanelShown(shown: Boolean)
   case CloseTab(id: TabId)
   case UnsavedAnswered(id: TabId, answer: Answer)

   case SaveAll
   case IntentRequested(intent: Intent)
   case IntentFinished(id: TabId, intent: Intent, result: Either[EditorError, Unit])

   case CheckFinished(origin: ProblemOrigin, result: Either[String, Map[Path, Vector[Diagnostic]]])

   case SettingChanged(section: String, key: String, field: Option[ConfigField])
   case ConfigLoaded(config: XideConfig)

   case QuitRequested

enum Answer:
   case Save
   case Discard
   case Cancel
