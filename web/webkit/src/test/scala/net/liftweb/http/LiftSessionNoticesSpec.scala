/*
 * Copyright 2011-2026 Lift Committers and Contributors
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package net.liftweb.http

import java.util.{Collections, IdentityHashMap}
import java.util.concurrent.{CountDownLatch, TimeUnit}

import scala.xml.{NodeSeq, Text}

import org.specs2.mutable.Specification

import net.liftweb.common.{Box, Empty, Full}
import net.liftweb.mockweb.MockWeb

/**
 * Regression specs for lift/framework#775: LiftSession pending notice updates must be atomic.
 *
 * A notice harvested by one request must never be erased by a concurrent request's full-page
 * render clear, and a notice harvested twice (e.g. handleRedirect followed by the servlet
 * dispatch finally) must only be stored once.
 */
class LiftSessionNoticesSpec extends Specification {
  sequential

  private type Notice = (NoticeType.Value, NodeSeq, Box[String])

  private def newSession(): LiftSession =
    new LiftSession("/context-path", "notices-spec-session", Empty)

  private def notice(text: String): Notice =
    (NoticeType.Notice, Text(text), Empty)

  private def pendingTexts(session: LiftSession): List[String] =
    session.pendingNotices.map(_._2.text)

  "LiftSession pending notices" should {

    "keep a notice harvested between a request seeding and its render clear (seed -> harvest -> clear)" in {
      val session = newSession()
      val old = notice("old")
      val harvested = notice("harvested")
      session.noticesPending(List(old))

      // Request starts: seeds its S.oldNotices snapshot from pending.
      val seeded = session.pendingNotices

      val harvestDone = new CountDownLatch(1)
      val harvester = new Thread(() => {
        session.noticesPending(List(harvested))
        harvestDone.countDown()
      })
      harvester.start()
      try {
        harvestDone.await(10, TimeUnit.SECONDS) must beTrue
      } finally {
        harvester.join(10000L)
      }

      // The first request finishes its full-page render and clears what it held.
      session.noticesDisplayed(seeded)

      val pending = session.pendingNotices
      pending.length === 1
      (pending.head eq harvested) must beTrue
    }

    "leave only the harvested notice when the render clear finishes before the harvest (seed -> clear -> harvest)" in {
      val session = newSession()
      val old = notice("old")
      val harvested = notice("harvested")
      session.noticesPending(List(old))

      val seeded = session.pendingNotices
      session.noticesDisplayed(seeded)

      val harvestDone = new CountDownLatch(1)
      val harvester = new Thread(() => {
        session.noticesPending(List(harvested))
        harvestDone.countDown()
      })
      harvester.start()
      try {
        harvestDone.await(10, TimeUnit.SECONDS) must beTrue
      } finally {
        harvester.join(10000L)
      }

      val pending = session.pendingNotices
      pending.length === 1
      (pending.head eq harvested) must beTrue
    }

    "order a harvest as new notices first, then old notices" in {
      val session = newSession()
      val old1 = notice("old1")
      val old2 = notice("old2")
      val new1 = notice("new1")
      val new2 = notice("new2")

      session.noticesPending(List(old1, old2))
      session.noticesPending(List(new1, new2))

      val pending = session.pendingNotices
      pending.length === 4
      (pending(0) eq new1) must beTrue
      (pending(1) eq new2) must beTrue
      (pending(2) eq old1) must beTrue
      (pending(3) eq old2) must beTrue
    }

    "store each notice once when the same harvest batch is applied twice (redirect shortcut double harvest)" in {
      val session = newSession()
      val n1 = notice("n1")
      val n2 = notice("n2")
      val batch = List(n1, n2)

      // handleRedirect (1145-style) followed by the servlet dispatch finally (509-style),
      // both harvesting the same S.getNotices list.
      session.noticesPending(batch)
      session.noticesPending(batch)

      val pending = session.pendingNotices
      pending.length === 2
      (pending(0) eq n1) must beTrue
      (pending(1) eq n2) must beTrue
    }

    "not re-add a notice consumed between two harvests in the same request" in {
      val session = newSession()
      val (harvestedNotice, afterFirst, afterConsume, afterSecond) =
        MockWeb.testS("http://test/harvest-between", Full(session)) {
          S.notice(Text("consumed-between"))
          val n = S.getNotices.head
          S.harvestNotices(session)
          val afterFirst = session.pendingNotices

          // Another request renders and consumes the notice while this request is still open.
          session.noticesDisplayed(List(n))
          val afterConsume = session.pendingNotices

          // This request harvests again (e.g. handleRedirect then the servlet dispatch finally).
          S.harvestNotices(session)
          (n, afterFirst, afterConsume, session.pendingNotices)
        }

      afterFirst.length === 1
      (afterFirst.head eq harvestedNotice) must beTrue
      afterConsume must beEmpty
      afterSecond must beEmpty
    }

    "store one pending occurrence when the same request harvests twice with nothing in between" in {
      val session = newSession()
      val pending =
        MockWeb.testS("http://test/double-harvest", Full(session)) {
          S.notice(Text("once"))
          S.harvestNotices(session)
          S.harvestNotices(session)
          session.pendingNotices
        }

      pending.length === 1
      pending.head._2.text === "once"
    }

    "harvest notices created after an earlier harvest in the same request" in {
      val session = newSession()
      val pendingTexts =
        MockWeb.testS("http://test/harvest-later", Full(session)) {
          S.notice(Text("first"))
          S.harvestNotices(session)
          S.notice(Text("second"))
          S.harvestNotices(session)
          session.pendingNotices.map(_._2.text)
        }

      pendingTexts === List("second", "first")
    }

    "treat value-equal but distinct notice instances independently by reference identity" in {
      val session = newSession()
      val a: Notice = (NoticeType.Notice, Text("same"), Empty)
      val b: Notice = (NoticeType.Notice, Text("same"), Empty)

      (a == b) must beTrue
      (a eq b) must beFalse

      session.noticesPending(List(a, b))
      session.pendingNotices.length === 2

      // Consuming a removes only the instance that was displayed, leaving the value-equal twin.
      session.noticesDisplayed(List(a))
      val pending = session.pendingNotices
      pending.length === 1
      (pending.head eq b) must beTrue
    }

    "preserve duplicates within one added batch and ignore re-harvesting an already-pending instance" in {
      val a = notice("same-instance")

      val session = newSession()
      session.noticesPending(List(a, a))
      session.pendingNotices.length === 2

      // Re-harvesting the same instance while it is still pending is a no-op.
      session.noticesPending(List(a))
      val pending = session.pendingNotices
      pending.length === 2
      pending.forall(_ eq a) must beTrue
    }

    "keep old seeded notices across ordinary non-rendering dispatch and when doNotices is false" in {
      val session = newSession()
      val old = notice("old")
      session.noticesPending(List(old))

      // Request seeds its S.oldNotices snapshot; then an ordinary non-rendering dispatch
      // harvests S.getNotices (empty here) in its finally block.
      val seeded = session.pendingNotices
      seeded.length === 1
      session.noticesPending(Nil)

      val afterOrdinaryDispatch = session.pendingNotices
      afterOrdinaryDispatch.length === 1
      (afterOrdinaryDispatch.head eq old) must beTrue

      // A redirect shortcut with doNotices = false performs no harvest at all.
      val noNoticesRedirect = new ResponseShortcutException(PlainTextResponse("ok"), false)
      session.handleRedirect(noNoticesRedirect, Req.nil)

      val afterDoNoticesFalse = session.pendingNotices
      afterDoNoticesFalse.length === 1
      (afterDoNoticesFalse.head eq old) must beTrue
    }

    "consume pending notices on a full-page render even without any Msgs snippet" in {
      val session = newSession()
      val old = notice("old")
      session.noticesPending(List(old))

      val renderedTexts = MockWeb.testS("http://test/render", Full(session)) {
        // What processRequest does at request start, then a snippet adds a request-local notice.
        S.oldNotices(session.pendingNotices)
        S.notice(Text("new-in-render"))

        // What processTemplate does at render completion; no Msgs/Msg snippet ran.
        val shown = S.getAllNotices
        session.noticesDisplayed(shown)
        shown.map(_._2.text)
      }

      renderedTexts === List("new-in-render", "old")
      session.pendingNotices must beEmpty
    }

    "never erase a concurrently harvested notice when two overlapping renders complete" in {
      val session = newSession()
      val original = notice("original")
      session.noticesPending(List(original))

      // Both overlapping renders seed the same pending notice; both may display it (accepted).
      val render1Seed = session.pendingNotices
      val render2Seed = session.pendingNotices
      (render1Seed.head eq original) must beTrue
      (render2Seed.head eq original) must beTrue

      val harvested = notice("harvested")
      val harvestDone = new CountDownLatch(1)
      val harvester = new Thread(() => {
        session.noticesPending(List(harvested))
        harvestDone.countDown()
      })
      harvester.start()
      try {
        harvestDone.await(10, TimeUnit.SECONDS) must beTrue
      } finally {
        harvester.join(10000L)
      }

      val render1Shown = notice("r1") :: render1Seed
      val render2Shown = notice("r2") :: render2Seed
      session.noticesDisplayed(render1Shown)
      session.noticesDisplayed(render2Shown)

      val pending = session.pendingNotices
      pending.length === 1
      (pending.head eq harvested) must beTrue
    }

    "clear everything with clearNotices()" in {
      val session = newSession()
      session.noticesPending(List(notice("a"), notice("b")))
      session.pendingNotices.length === 2

      session.clearNotices()
      session.pendingNotices must beEmpty
    }

    "deliver a notice produced by a redirect shortcut on the next real processRequest" in {
      val session = newSession()
      var nextPageNotices: List[String] = Nil

      val dispatcher: LiftRules.DispatchPF = {
        case Req("redirect" :: Nil, _, _) => () => {
          S.notice(Text("redirect-notice"))
          S.redirectTo("/next")
        }
        case Req("next" :: Nil, _, _) => () => {
          nextPageNotices = S.getAllNotices.map(_._2.text)
          Full(PlainTextResponse("ok"))
        }
      }
      session.highLevelSessionDispatcher += ("notices-spec" -> dispatcher)

      val firstResponse = MockWeb.testS("http://test/redirect", Full(session)) {
        val req = S.request.openOrThrowException("no request")
        session.processRequest(req, Empty)
      }
      firstResponse must beLike { case Full(_: RedirectResponse) => ok }

      // The redirect shortcut harvests in both handleRedirect and the dispatch finally;
      // the notice must be pending exactly once.
      pendingTexts(session) === List("redirect-notice")

      // The next request seeds the pending notice and does not render; the notice must arrive.
      MockWeb.testS("http://test/next", Full(session)) {
        val req = S.request.openOrThrowException("no request")
        session.processRequest(req, Empty)
      }
      nextPageNotices === List("redirect-notice")

      // A non-rendering dispatch must not consume the seeded notice.
      pendingTexts(session) === List("redirect-notice")
    }

    "never lose a harvested notice under bounded concurrent render/harvest interleavings" in {
      val session = newSession()
      val threadCount = 4
      val iterations = 50
      val harvestsPerThread = iterations / 2
      val allNotices: Array[Notice] =
        Array.tabulate(threadCount * harvestsPerThread)(i => notice("n" + i))

      val displayed: java.util.Set[Notice] =
        Collections.synchronizedSet(Collections.newSetFromMap(new IdentityHashMap[Notice, java.lang.Boolean]()))

      val start = new CountDownLatch(1)
      val done = new CountDownLatch(threadCount)
      val threads = (0 until threadCount).map { t =>
        new Thread(() => {
          start.await()
          var i = 0
          while (i < iterations) {
            if (i % 2 == 0) {
              val n = allNotices(t * harvestsPerThread + i / 2)
              session.noticesPending(List(n))
            } else {
              val seed = session.pendingNotices
              seed.foreach(s => displayed.add(s))
              session.noticesDisplayed(seed)
            }
            i += 1
          }
          done.countDown()
        })
      }

      threads.foreach(_.start())
      start.countDown()
      try {
        done.await(30, TimeUnit.SECONDS) must beTrue
      } finally {
        threads.foreach(_.join(10000L))
      }

      val pending = session.pendingNotices
      val lost = allNotices.filter { n =>
        !pending.exists(_ eq n) && !displayed.contains(n)
      }

      lost.toList must beEmpty
    }
  }
}
