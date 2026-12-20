package org.xast.xide.search_plugin

import java.nio.file.Path

enum SearchEvent:
   case QueryEdited(text: String)
   case ReplacementEdited(text: String)
   case IncludeEdited(text: String)
   case ExcludeEdited(text: String)
   case CaseToggled
   case WordToggled
   case RegexToggled
   case ReplacingToggled
   case FilteringToggled
   case FolderChanged(folder: Option[Path])
   case SearchRequested
   case Found(run: Int, batch: Vector[FileMatches])
   case Finished(run: Int, limited: Boolean)
   case ReplaceConfirmed
