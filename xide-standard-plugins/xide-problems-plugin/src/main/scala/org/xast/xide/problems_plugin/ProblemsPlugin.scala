package org.xast.xide.problems_plugin

import org.xast.xide.core.diagnostic.Severity
import org.xast.xide.plugin.{BottomTab, Contribution, PluginId, Subscription, TabLabel, XideHost, XidePlugin}

class ProblemsPlugin extends XidePlugin:

   override def id: PluginId = PluginId("problems")

   override def name: String = "Problems"

   override def contributions: List[Contribution] = List(
      Contribution.BottomPanel(BottomTab("Problems", host => ProblemsView(host), Some(ProblemsLabel)))
   )

object ProblemsLabel extends TabLabel:

   private val limit = 99

   override def text(host: XideHost): String =
      s"Problems (${count(host.problems.count(Severity.Error))})"

   override def onChange(host: XideHost, listener: () => Unit): Subscription =
      host.onProblemsChanged(_ => listener())

   def count(errors: Int): String =
      if errors > limit then s"$limit+" else errors.toString
