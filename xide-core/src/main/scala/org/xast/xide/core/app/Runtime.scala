package org.xast.xide.core.app

import javax.swing.SwingUtilities

import scala.collection.mutable
import scala.util.control.NonFatal

import org.xast.xide.core.log.Log

trait UiThread:
   def isCurrent: Boolean
   def post(task: () => Unit): Unit

object SwingThread extends UiThread:

   override def isCurrent: Boolean = 
      SwingUtilities.isEventDispatchThread

   override def post(task: () => Unit): Unit = 
      SwingUtilities.invokeLater(() => task())

final class Runtime[Model, Msg, Effect](
   initial: (Model, List[Effect]),
   update: (Model, Msg) => (Model, List[Effect]),
   render: (Model, Model) => Unit,
   runEffect: (Effect, Msg => Unit) => Unit,
   effectFailed: (Effect, Throwable) => Option[Msg],
   thread: UiThread = SwingThread,
):

   private var current: Model = initial._1
   private val queue: mutable.Queue[Msg] = mutable.Queue.empty
   private var running: Boolean = false

   def model: Model = current

   def start(): Unit =
      onThread(() => drain(initial._2))

   def dispatch(msg: Msg): Unit =
      onThread { () =>
         queue.enqueue(msg)

         if !running then
            drain(List.empty)
      }

   private def onThread(task: () => Unit): Unit =
      if thread.isCurrent then
         task()
      else
         thread.post(task)

   private def drain(effects: List[Effect]): Unit =
      running = true

      try
         effects.foreach(run)

         while queue.nonEmpty do
            step()
      finally
         running = false

   private def step(): Unit =
      val prev = current
      val effects = mutable.ListBuffer.empty[Effect]

      while queue.nonEmpty do
         val msg = queue.dequeue()

         guard(s"Cannot handle $msg"):
            val (next, newEffects) = update(current, msg)
            current = next
            effects ++= newEffects

      if current != prev then
         guard("Cannot render"):
            render(prev, current)

      effects.foreach(run)

   private def run(effect: Effect): Unit =
      try
         runEffect(effect, dispatch)
      catch
         case NonFatal(e) =>
            Log.error(s"Cannot run $effect", e)
            effectFailed(effect, e).foreach(dispatch)

   private def guard(message: String)(body: => Unit): Unit =
      try
         body
      catch
         case NonFatal(e) => Log.error(message, e)
