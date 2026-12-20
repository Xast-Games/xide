package org.xast.xide.search_plugin

import java.awt.Insets

import scala.swing.{BorderPanel, Dialog, GridBagPanel, Label, Swing, TextField}
import scala.swing.event.{ButtonClicked, Key, KeyPressed, ValueChanged}

import org.xast.xide.core.diagnostic.TextPosition
import org.xast.xide.core.utils.{LucideIcon, discard}
import org.xast.xide.plugin.XideHost
import org.xast.xide.ui.components.{PanelStyle, ToolPanel}

final class SearchPanel(host: XideHost) extends ToolPanel("Search"):

   private val query = PanelStyle.field("Search")
   private val replace = PanelStyle.field("Replace")
   private val include = PanelStyle.field("Include, e.g. *.rs, src/**")
   private val exclude = PanelStyle.field("Exclude, e.g. target, *.lock")

   private val matchCase = PanelStyle.toggle(LucideIcon.CaseSensitive, "Match case")
   private val wholeWord = PanelStyle.toggle(LucideIcon.WholeWord, "Match whole word")
   private val regex = PanelStyle.toggle(LucideIcon.Regex, "Use regular expression")
   private val replacing = PanelStyle.toggle(LucideIcon.Replace, "Replace")
   private val filtering = PanelStyle.toggle(LucideIcon.ListFilter, "Filter files")
   private val replaceAll = PanelStyle.button(LucideIcon.ReplaceAll, "Replace all")

   private val summary = new Label(" "):
      foreground          = PanelStyle.dim
      font                = PanelStyle.uiFont(13f)
      horizontalAlignment = scala.swing.Alignment.Left
      border              = Swing.EmptyBorder(0, 8, 0, 0)

   private val results = ResultsView(() => host.workspace.directory, (file, line) => host.openFile(file, Some(TextPosition(line.line, line.column))))
   private val runner = SearchRunner(host, dispatch)
   private var model = SearchModel()

   query.peer.putClientProperty("JTextField.trailingComponent", PanelStyle.buttons(matchCase, wholeWord, regex).peer)
   replace.peer.putClientProperty("JTextField.trailingComponent", PanelStyle.buttons(replaceAll).peer)

   actions(replacing, filtering)
   content = new BorderPanel:
      opaque = false
      layout(form) = BorderPanel.Position.North
      layout(PanelStyle.scroll(results)) = BorderPanel.Position.Center

   listenTo(query, replace, include, exclude, matchCase, wholeWord, regex, replacing, filtering, replaceAll)
   listenTo(query.keys, include.keys, exclude.keys, replace.keys)

   reactions += {
      case ValueChanged(`query`)   => dispatch(SearchEvent.QueryEdited(query.text))
      case ValueChanged(`replace`) => dispatch(SearchEvent.ReplacementEdited(replace.text))
      case ValueChanged(`include`) => dispatch(SearchEvent.IncludeEdited(include.text))
      case ValueChanged(`exclude`) => dispatch(SearchEvent.ExcludeEdited(exclude.text))

      case ButtonClicked(`matchCase`)  => dispatch(SearchEvent.CaseToggled)
      case ButtonClicked(`wholeWord`)  => dispatch(SearchEvent.WordToggled)
      case ButtonClicked(`regex`)      => dispatch(SearchEvent.RegexToggled)
      case ButtonClicked(`replacing`)  => dispatch(SearchEvent.ReplacingToggled)
      case ButtonClicked(`filtering`)  => dispatch(SearchEvent.FilteringToggled)
      case ButtonClicked(`replaceAll`) => confirmReplace()

      case KeyPressed(`replace`, Key.Enter, _, _) => confirmReplace()
      case KeyPressed(_, Key.Enter, _, _)         => dispatch(SearchEvent.SearchRequested)
   }

   dispatch(SearchEvent.FolderChanged(host.workspace.directory))
   discard(host.onWorkspaceChanged(workspace => dispatch(SearchEvent.FolderChanged(workspace.directory))))

   def focusQuery(): Unit =
      query.selectAll()
      discard(query.requestFocusInWindow())

   private def dispatch(event: SearchEvent): Unit =
      val (next, effects) = SearchLogic.update(model, event)
      val previous = model

      model = next
      render(previous, next)
      effects.foreach(runner.run)

   private def render(previous: SearchModel, next: SearchModel): Unit =
      sync(query, next.query.text)
      sync(replace, next.replacement)
      sync(include, next.query.include)
      sync(exclude, next.query.exclude)

      matchCase.selected = next.query.matchCase
      wholeWord.selected = next.query.wholeWord
      regex.selected     = next.query.regex
      replacing.selected = next.replacing
      filtering.selected = next.filtering

      if previous.replacing != next.replacing || previous.filtering != next.filtering then
         replace.visible = next.replacing
         include.visible = next.filtering
         exclude.visible = next.filtering
         revalidate()

      val invalid = next.status match
         case SearchStatus.Invalid(_) => "error"
         case _                       => null
      query.peer.putClientProperty("JComponent.outline", invalid)

      summary.text       = next.summary
      replaceAll.enabled = next.canReplace

      if previous.run != next.run then
         results.clear()
         results.add(next.found)
      else if previous.found.size != next.found.size then
         results.add(next.found.drop(previous.found.size))

   private def confirmReplace(): Unit =
      if model.canReplace then
         val question = s"Replace ${SearchModel.count(model.matches, "match")} in ${SearchModel.count(model.found.size, "file")} with “${model.replacement}”?"
         val answer = Dialog.showConfirmation(this, question, "Replace all", Dialog.Options.OkCancel)
         if answer == Dialog.Result.Ok then dispatch(SearchEvent.ReplaceConfirmed)

   private def form: GridBagPanel =
      new GridBagPanel:
         opaque = false

         List(query, replace, include, exclude, summary).zipWithIndex.foreach: (component, row) =>
            val constraints = Constraints()
            constraints.gridx   = 0
            constraints.gridy   = row
            constraints.weightx = 1.0
            constraints.fill    = GridBagPanel.Fill.Horizontal
            constraints.insets  = Insets(6, 0, if row == 4 then 6 else 0, 0)
            layout(component)   = constraints

   private def sync(input: TextField, text: String): Unit =
      if input.text != text then input.text = text
