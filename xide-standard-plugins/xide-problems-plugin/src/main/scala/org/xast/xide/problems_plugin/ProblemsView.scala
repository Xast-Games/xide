package org.xast.xide.problems_plugin

import java.awt.Color
import java.nio.file.Path

import scala.swing.{BorderPanel, Component, Label, ListView, ScrollPane, Swing}
import scala.swing.event.MouseClicked

import org.xast.xide.core.diagnostic.{Diagnostic, Problems, Severity}
import org.xast.xide.core.utils.LucideIcon
import org.xast.xide.plugin.XideHost
import org.xast.xide.ui.components.CenteredLabel
import org.xast.xide.ui.editor.EditorRenderer
import org.xast.xide.ui.utils.XideStyle

final class ProblemsView(host: XideHost) extends BorderPanel:

   private val list = new ListView[Problem]:
      font     = XideStyle.getCurrent().uiFont
      renderer = ProblemRenderer(() => host.workspace.directory)

   private val scroll = new ScrollPane(list):
      border = Swing.EmptyBorder

   private val empty = CenteredLabel("No problems", 200, 14f)

   listenTo(list.mouse.clicks)

   reactions += {
      case e: MouseClicked =>
         Option(list.peer.locationToIndex(e.point))
            .filter(index => index >= 0 && list.peer.getCellBounds(index, index).contains(e.point))
            .map(list.listData)
            .foreach(problem => host.openFile(problem.file, Some(problem.diagnostic.range.start)))
   }

   show(host.problems)

   val _ = host.onProblemsChanged(show)

   private def show(problems: Problems): Unit =
      val rows = Problem.all(problems)
      list.listData = rows

      layout(if rows.isEmpty then empty else scroll) = BorderPanel.Position.Center
      revalidate()
      repaint()

final case class Problem(file: Path, diagnostic: Diagnostic)

object Problem:

   def all(problems: Problems): Vector[Problem] =
      problems.found.values.toVector
         .flatMap(_.toVector.flatMap((file, found) => found.map(Problem(file, _))))
         .distinct
         .sortBy(problem => (problem.diagnostic.severity.ordinal, problem.file.toString, problem.diagnostic.range.start.line, problem.diagnostic.range.start.column))

private final class ProblemRenderer(workspace: () => Option[Path]) extends ListView.Renderer[Problem]:

   private val label = new Label:
      border = Swing.EmptyBorder(3, 8, 3, 8)
      horizontalAlignment = scala.swing.Alignment.Left

   override def componentFor(list: ListView[? <: Problem], selected: Boolean, focused: Boolean, problem: Problem, index: Int): Component =
      val start = problem.diagnostic.range.start
      val where = s"${shown(problem.file)}:${start.line + 1}:${start.column + 1}"

      label.font       = list.font
      label.opaque     = selected
      label.background = list.selectionBackground
      label.foreground = if selected then list.selectionForeground else list.foreground
      label.icon       = ProblemRenderer.iconOf(problem.diagnostic.severity).icon(ProblemRenderer.iconSize, EditorRenderer.severityColor(problem.diagnostic.severity))
      label.text       = s"<html>${escape(problem.diagnostic.message)} &nbsp;<font color='${ProblemRenderer.hex(ProblemRenderer.dim)}'>${escape(where)}</font></html>"
      label

   private def shown(file: Path): String =
      workspace().filter(file.startsWith).fold(file.toString)(_.relativize(file).toString)

   private def escape(text: String): String =
      text.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")

private object ProblemRenderer:

   private val iconSize = 14
   private val dim = Color(0x8a8f98)

   private def iconOf(severity: Severity): LucideIcon = severity match
      case Severity.Error   => LucideIcon.CircleX
      case Severity.Warning => LucideIcon.TriangleAlert
      case Severity.Info    => LucideIcon.Info

   private def hex(color: Color): String =
      f"#${color.getRGB & 0xffffff}%06x"
