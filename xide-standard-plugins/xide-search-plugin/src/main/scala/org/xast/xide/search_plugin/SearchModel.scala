package org.xast.xide.search_plugin

import java.nio.file.Path

final case class SearchModel(
   folder: Option[Path] = None,
   query: SearchQuery = SearchQuery(""),
   replacement: String = "",
   replacing: Boolean = false,
   filtering: Boolean = false,
   run: Int = 0,
   status: SearchStatus = SearchStatus.Idle,
   found: Vector[FileMatches] = Vector.empty,
   matches: Int = 0,
):

   def effective: SearchQuery =
      if filtering then query else query.copy(include = "", exclude = "")

   def canReplace: Boolean = status match
      case SearchStatus.Done(_) => matches > 0
      case _                    => false

   def summary: String = status match
      case SearchStatus.Idle             => " "
      case SearchStatus.NoFolder         => "Open a folder to search its files"
      case SearchStatus.Invalid(error)   => error
      case SearchStatus.Running if matches == 0 => "Searching…"
      case SearchStatus.Done(_) if matches == 0 => "No results"
      case SearchStatus.Running          => counts
      case SearchStatus.Done(limited)    => if limited then s"$counts, stopped at ${Searcher.maxMatches}" else counts

   def counts: String =
      s"${SearchModel.count(matches, "result")} in ${SearchModel.count(found.size, "file")}"

enum SearchStatus:
   case Idle
   case NoFolder
   case Running
   case Invalid(error: String)
   case Done(limited: Boolean)

object SearchModel:

   def count(amount: Int, noun: String): String =
      val plural = if noun.endsWith("ch") then s"${noun}es" else s"${noun}s"
      s"$amount ${if amount == 1 then noun else plural}"
