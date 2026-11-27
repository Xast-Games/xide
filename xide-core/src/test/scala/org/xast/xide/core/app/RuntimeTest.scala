package org.xast.xide.core.app

import scala.collection.mutable

class RuntimeTest extends munit.FunSuite:

   private object SameThread extends UiThread:
      override def isCurrent: Boolean = true
      override def post(task: () => Unit): Unit = task()

   private final class Posting extends UiThread:
      var current: Boolean = false
      val tasks: mutable.Queue[() => Unit] = mutable.Queue.empty

      override def isCurrent: Boolean = current
      override def post(task: () => Unit): Unit = tasks.enqueue(task): Unit

      def runAll(): Unit =
         current = true
         while tasks.nonEmpty do tasks.dequeue()()
         current = false

   private final class Harness(
      start: List[String] = Nil,
      thread: UiThread = SameThread,
      onEffect: (String, String => Unit) => Unit = (_, _) => (),
      onRender: (List[String], List[String]) => Unit = (_, _) => (),
      onFailure: String => Option[String] = _ => None,
   ):
      val log: mutable.ListBuffer[String] = mutable.ListBuffer.empty

      val runtime: Runtime[List[String], String, String] = Runtime(
         initial = (Nil, start),

         update = (model, msg) =>
            log += s"update $msg"

            msg match
               case "boom"  => throw RuntimeException("update failed")
               case "noop"  => (model, Nil)
               case "quiet" => (model :+ msg, Nil)
               case _       => (model :+ msg, List(msg)),

         render = (prev, next) =>
            log += s"render ${prev.size}->${next.size}"
            onRender(prev, next),

         runEffect = (effect, dispatch) =>
            log += s"effect $effect"
            onEffect(effect, dispatch),

         effectFailed = (effect, _) => onFailure(effect),
         thread = thread,
      )

   test("update, then render, then effects"):
      val h = Harness()
      h.runtime.dispatch("a")
      assertEquals(h.log.toList, List("update a", "render 0->1", "effect a"))
      assertEquals(h.runtime.model, List("a"))

   test("an unchanged model is not rendered"):
      val h = Harness()
      h.runtime.dispatch("noop")
      assertEquals(h.log.toList, List("update noop"))

   test("messages from effects wait and are rendered together"):
      val h = Harness(onEffect = (effect, dispatch) =>
         if effect == "a" then
            dispatch("quiet")
            dispatch("quiet")
      )
      h.runtime.dispatch("a")
      assertEquals(
         h.log.toList,
         List("update a", "render 0->1", "effect a", "update quiet", "update quiet", "render 1->3"),
      )

   test("all effects of a step run before the next update"):
      val h = Harness(
         start = List("first", "second"),
         onEffect = (effect, dispatch) => if effect == "first" then dispatch("quiet"),
      )
      h.runtime.start()
      assertEquals(h.log.toList, List("effect first", "effect second", "update quiet", "render 0->1"))

   test("a failed update, render or effect does not stop the runtime"):
      val h = Harness(
         onEffect = (effect, _) => if effect == "bad" then throw RuntimeException("effect failed"),
         onRender = (_, next) => if next.size == 1 then throw RuntimeException("render failed"),
      )
      List("boom", "bad", "a").foreach(h.runtime.dispatch)
      assertEquals(h.runtime.model, List("bad", "a"))
      assertEquals(h.log.last, "effect a")

   test("a failed effect answers with a message"):
      val h = Harness(
         onEffect = (_, _) => throw RuntimeException("effect failed"),
         onFailure = _ => Some("quiet"),
      )
      h.runtime.dispatch("a")
      assertEquals(h.runtime.model, List("a", "quiet"))

   test("messages from another thread are posted"):
      val thread = Posting()
      val h = Harness(thread = thread)
      h.runtime.dispatch("a")
      assertEquals(h.runtime.model, Nil)

      thread.runAll()
      assertEquals(h.runtime.model, List("a"))

   test("ten thousand nested messages do not overflow"):
      var left = 10_000
      val h = Harness(onEffect = (_, dispatch) =>
         if left > 0 then
            left -= 1
            dispatch("a")
      )
      h.runtime.dispatch("a")
      assertEquals(h.runtime.model.size, 10_001)
