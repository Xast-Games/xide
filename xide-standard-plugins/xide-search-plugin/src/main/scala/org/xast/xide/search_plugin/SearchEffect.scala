package org.xast.xide.search_plugin

import java.nio.file.Path
import java.util.regex.Pattern

enum SearchEffect:
   case Debounce
   case Start(run: Int, folder: Path, pattern: Pattern, files: FileFilter)
   case Cancel
   case Replace(files: Vector[Path], pattern: Pattern, replacement: String, regex: Boolean)
