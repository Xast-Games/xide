package org.xast.xide.search_plugin

import org.xast.xide.search_plugin.SearchEvent.*

object SearchLogic:

   def update(model: SearchModel, event: SearchEvent): (SearchModel, List[SearchEffect]) = event match
      case QueryEdited(text) =>
         (model.copy(query = model.query.copy(text = text)), List(SearchEffect.Debounce))

      case ReplacementEdited(text) =>
         (model.copy(replacement = text), Nil)

      case IncludeEdited(text) =>
         (model.copy(query = model.query.copy(include = text)), if model.filtering then List(SearchEffect.Debounce) else Nil)

      case ExcludeEdited(text) =>
         (model.copy(query = model.query.copy(exclude = text)), if model.filtering then List(SearchEffect.Debounce) else Nil)

      case CaseToggled =>
         search(model.copy(query = model.query.copy(matchCase = !model.query.matchCase)))

      case WordToggled =>
         search(model.copy(query = model.query.copy(wholeWord = !model.query.wholeWord)))

      case RegexToggled =>
         search(model.copy(query = model.query.copy(regex = !model.query.regex)))

      case ReplacingToggled =>
         (model.copy(replacing = !model.replacing), Nil)

      case FilteringToggled =>
         search(model.copy(filtering = !model.filtering))

      case FolderChanged(folder) =>
         search(model.copy(folder = folder))

      case SearchRequested =>
         search(model)

      case Found(run, batch) if run == model.run && model.status == SearchStatus.Running =>
         (model.copy(found = model.found ++ batch, matches = model.matches + batch.iterator.map(_.matches.size).sum), Nil)

      case Finished(run, limited) if run == model.run && model.status == SearchStatus.Running =>
         (model.copy(status = SearchStatus.Done(limited)), Nil)

      case ReplaceConfirmed if model.canReplace =>
         model.effective.pattern match
            case Right(pattern) =>
               val replacement = model.effective.replacement(model.replacement)
               val effect = SearchEffect.Replace(model.found.map(_.file), pattern, replacement, model.query.regex)
               (model.copy(status = SearchStatus.Running), List(effect))

            case Left(_) => (model, Nil)

      case Found(_, _) | Finished(_, _) | ReplaceConfirmed =>
         (model, Nil)

   private def search(model: SearchModel): (SearchModel, List[SearchEffect]) =
      val cleared = model.copy(run = model.run + 1, found = Vector.empty, matches = 0)
      val query = model.effective

      (query.pattern, model.folder) match
         case _ if query.text.isEmpty =>
            (cleared.copy(status = SearchStatus.Idle), List(SearchEffect.Cancel))

         case (Left(error), _) =>
            (cleared.copy(status = SearchStatus.Invalid(error)), List(SearchEffect.Cancel))

         case (Right(_), None) =>
            (cleared.copy(status = SearchStatus.NoFolder), List(SearchEffect.Cancel))

         case (Right(pattern), Some(folder)) =>
            (cleared.copy(status = SearchStatus.Running), List(SearchEffect.Start(cleared.run, folder, pattern, query.files)))
