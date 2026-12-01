package org.xast.xide.ui.syntax

import java.lang.foreign.{Arena, SymbolLookup}
import java.util.Optional

import io.github.treesitter.jtreesitter.NativeLibraryLookup

import org.xast.xide.core.log.Log

final class TreeSitterLookup extends NativeLibraryLookup:

   override def get(arena: Arena): SymbolLookup =
      NativeLibrary.load("tree-sitter", classOf[TreeSitterLookup].getClassLoader, arena) match
         case Right(lookup) =>
            lookup

         case Left(problem) =>
            Log.error(s"Cannot load tree-sitter: $problem")
            _ => Optional.empty()
