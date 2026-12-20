package org.xast.xide.search_plugin

import java.awt.{Color, Dimension, Font, Insets}
import javax.swing.UIManager

import scala.swing.{BorderPanel, Dialog, FlowPanel, GridBagPanel, Label, ScrollPane, Swing, TextField, ToggleButton, Button, AbstractButton}
import scala.swing.event.{ButtonClicked, Key, KeyPressed, ValueChanged}

import org.xast.xide.core.diagnostic.TextPosition
import org.xast.xide.core.utils.{LucideIcon, discard}
import org.xast.xide.plugin.XideHost
import org.xast.xide.ui.utils.XideStyle

final class SearchPanel(host: XideHost) extends BorderPanel:

   private val style = XideStyle.getCurrent()
   private val tint = if style.isDarkTheme then Color(0xc5c8ce) else Color(0x3b3f45)
   private val dim = if style.isDarkTheme then Color(0x8a8f98) else Color(0x6a6f78)
   private val accent = Option(UIManager.getColor("Component.accentColor")).getOrElse(tint)

   private val query = field("Search")
   private val replace = field("Replace")
   private val include = field("Include, e.g. *.rs, src/**")
   private val exclude = field("Exclude, e.g. target, *.lock")

   private val matchCase = toggle(LucideIcon.CaseSensitive, "Match case")
   private val wholeWord = toggle(LucideIcon.WholeWord, "Match whole word")
   private val regex = toggle(LucideIcon.Regex, "Use regular expression")
   private val replacing = toggle(LucideIcon.Replace, "Replace")
   private val filtering = toggle(LucideIcon.ListFilter, "Filter files")
   private val replaceAll = new Button:
      styled(this, LucideIcon.ReplaceAll, "Replace all")

   private val summary = new Label(" "):
      foreground          = dim
      font                = style.uiFont.deriveFont(13f)
      horizontalAlignment = scala.swing.Alignment.Left
      border              = Swing.EmptyBorder(0, 8, 0, 0)

   private val results = ResultsView(() => host.workspace.directory, (file, line) => host.openFile(file, Some(TextPosition(line.line, line.column))))
   private val runner = SearchRunner(host, dispatch)
   private var model = SearchModel()

   query.peer.putClientProperty("JTextField.trailingComponent", buttons(matchCase, wholeWord, regex).peer)
   replace.peer.putClientProperty("JTextField.trailingComponent", buttons(replaceAll).peer)

   opaque = false
   border = Swing.EmptyBorder(16, 12, 8, 8)
   layout(header) = BorderPanel.Position.North
   layout(new ScrollPane(results):
      border                   = Swing.EmptyBorder
      opaque                   = false
      peer.getViewport.setOpaque(false)
      horizontalScrollBarPolicy = ScrollPane.BarPolicy.Never
   ) = BorderPanel.Position.Center
   minimumSize = Dimension(240, 0)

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

   private def header: GridBagPanel =
      val title = new BorderPanel:
         opaque        = false
         preferredSize = Dimension(0, 28)
         layout(new Label("SEARCH"):
            font   = style.uiFont.deriveFont(Font.BOLD)
            border = Swing.EmptyBorder(0, 8, 0, 0)
         ) = BorderPanel.Position.West
         layout(buttons(replacing, filtering)) = BorderPanel.Position.East

      new GridBagPanel:
         opaque = false

         List(title, query, replace, include, exclude, summary).zipWithIndex.foreach: (component, row) =>
            val constraints = Constraints()
            constraints.gridx   = 0
            constraints.gridy   = row
            constraints.weightx = 1.0
            constraints.fill    = GridBagPanel.Fill.Horizontal
            constraints.insets  = Insets(if row == 0 then 0 else 6, 0, if row == 5 then 6 else 0, 0)
            layout(component)   = constraints

   private def sync(input: TextField, text: String): Unit =
      if input.text != text then input.text = text

   private def field(placeholder: String): TextField =
      val fill = hex(style.shiftAccent(-0.3f))

      new TextField:
         font = style.uiFont.deriveFont(15f)
         peer.setMargin(Insets(6, 8, 6, 4))
         peer.putClientProperty("JTextField.placeholderText", placeholder)
         peer.putClientProperty("FlatLaf.style",
            s"arc: 12; borderWidth: 1; focusWidth: 0; innerFocusWidth: 0; borderColor: $fill; " +
            s"focusedBorderColor: ${hex(accent)}; background: $fill")

   private def buttons(contents: AbstractButton*): FlowPanel =
      new FlowPanel(FlowPanel.Alignment.Right)(contents*):
         opaque = false
         hGap   = 2
         vGap   = 0

   private def toggle(lucide: LucideIcon, hint: String): ToggleButton =
      new ToggleButton:
         styled(this, lucide, hint)

   private def styled(button: AbstractButton, lucide: LucideIcon, hint: String): Unit =
      button.icon      = lucide.icon(16, tint)
      button.tooltip   = hint
      button.focusable = false
      button.margin    = Insets(3, 3, 3, 3)
      button.peer.putClientProperty("JButton.buttonType", "toolBarButton")
      button.peer.putClientProperty("FlatLaf.style", "arc: 8")

   private def hex(color: Color): String =
      f"#${color.getRGB & 0xffffff}%06x"
