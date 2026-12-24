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

import java.util.concurrent.atomic.AtomicReference
import java.util.concurrent.{CountDownLatch, TimeUnit}

import org.specs2.mutable.Specification

import net.liftweb.common._
import net.liftweb.mockweb.MockWeb
import net.liftweb.util.Maker

object OutOfScopeSpecSessionVar extends SessionVar[String]("session-default")
object OutOfScopeSpecRequestVar extends RequestVar[String]("request-default")
object OutOfScopeSpecTransientVar extends TransientRequestVar[String]("transient-default")

object OutOfScopeSpecFactory extends Factory {
  val probe = new FactoryMaker[String](() => "factory-default") {}
}

/** A FactoryMaker whose default vendor reads a SessionVar. */
object OutOfScopeSpecScopedDefaultFactory extends Factory {
  val probe = new FactoryMaker[String](() => OutOfScopeSpecSessionVar.is) {}
}

/**
 * Regression specs for lift/framework#1063: `LiftRules.throwOnOutOfScopeVarAccess`
 * must not fire for Lift's own out-of-scope plumbing (session creation, FactoryMaker
 * vending, stateless session vending), while still catching application variable
 * access outside a request or comet actor scope.
 */
class ThrowOnOutOfScopeVarAccessSpec extends Specification {
  sequential

  // Flipping the global @volatile flag is only safe here because lift-webkit disables
  // parallel test execution (build.sbt: `Test / parallelExecution := false`).
  private def withFlagOn[T](f: => T): T = {
    val old = LiftRules.throwOnOutOfScopeVarAccess
    LiftRules.throwOnOutOfScopeVarAccess = true
    try {
      f
    } finally {
      LiftRules.throwOnOutOfScopeVarAccess = old
    }
  }

  "LiftRules.throwOnOutOfScopeVarAccess" should {

    "let Lift construct a LiftSession" in {
      val id = withFlagOn {
        new LiftSession("/ctx", "out-of-scope-session", Empty).underlyingId
      }
      id === "out-of-scope-session"

      // withFlagOn restored the flag: out-of-scope reads return the default again.
      OutOfScopeSpecSessionVar.is === "session-default"
    }

    "let Lift create a session the way LiftServlet does" in {
      withFlagOn {
        MockWeb.testS("http://test/out-of-scope-session") {
          S.session.isDefined
        } must beTrue
      }
    }

    "let Lift vend a FactoryMaker outside any request scope" in {
      withFlagOn {
        OutOfScopeSpecFactory.probe.vend === "factory-default"
      }
    }

    "let Lift vend the stateless session and run S.statelessInit" in {
      withFlagOn {
        val vended =
          MockWeb.testReq("http://test/out-of-scope-stateless") { req =>
            LiftRules.statelessSession.vend.apply(req).underlyingId
          }
        (vended.length > 0) must beTrue

        MockWeb.testReq("http://test/out-of-scope-stateless") { req =>
          S.statelessInit(req) { "stateless-body" }
        } === "stateless-body"
      }
    }

    "still honour a session-scoped FactoryMaker override inside a request" in {
      withFlagOn {
        MockWeb.testS("http://test/out-of-scope-factory", Full(new LiftSession("/ctx", "factory-session", Empty))) {
          OutOfScopeSpecFactory.probe.session(Maker(() => "session-override"))
          OutOfScopeSpecFactory.probe.vend
        } === "session-override"
      }
    }

    "still throw when a FactoryMaker default vendor touches a variable out of scope" in {
      withFlagOn {
        OutOfScopeSpecScopedDefaultFactory.probe.vend must throwA[IllegalAccessException]
      }
    }

    "not leak the suppression out of a probe that threw" in {
      withFlagOn {
        MockWeb.testS("http://test/out-of-scope-throwing", Full(new LiftSession("/ctx", "throwing-session", Empty))) {
          OutOfScopeSpecFactory.probe.request(Maker(() => sys.error("vendor failure")))
          OutOfScopeSpecFactory.probe.vend must throwA[RuntimeException]
        }

        // After the failed probe, out-of-scope access is rejected again.
        OutOfScopeSpecSessionVar.is must throwA[IllegalAccessException]
      }
    }

    "keep the suppression thread-local while it is active" in {
      withFlagOn {
        val probeEntered = new CountDownLatch(1)
        val otherThreadChecked = new CountDownLatch(1)
        val otherThreadResult = new AtomicReference[String]("unset")
        val otherThread = new Thread(() => {
          probeEntered.await(5, TimeUnit.SECONDS)
          val result =
            try {
              OutOfScopeSpecSessionVar.is
              "no-throw"
            } catch {
              case _: IllegalAccessException => "threw"
            }
          otherThreadResult.set(result)
          otherThreadChecked.countDown()
        })
        otherThread.start()

        val thisThreadResult =
          OutOfScopeVarAccess.suppressing {
            // This thread has the suppression; another thread must not.
            probeEntered.countDown()
            val suppressedRead = OutOfScopeSpecSessionVar.is
            otherThreadChecked.await(5, TimeUnit.SECONDS) must beTrue
            suppressedRead
          }
        otherThread.join(5000L)

        thisThreadResult === "session-default"
        otherThreadResult.get === "threw"
        // And the suppression ended with the block.
        OutOfScopeSpecSessionVar.is must throwA[IllegalAccessException]
      }
    }

    "run an override maker outside the suppression" in {
      withFlagOn {
        // A RequestVar frame without a session: a saved request-scoped override is
        // visible, but a SessionVar read inside the override maker must still throw.
        RequestVarHandler(Empty, {
          OutOfScopeSpecFactory.probe.request(Maker(() => OutOfScopeSpecSessionVar.is))
          OutOfScopeSpecFactory.probe.vend must throwA[IllegalAccessException]
        })
      }
    }

    "still throw for out-of-scope SessionVar access" in {
      withFlagOn {
        OutOfScopeSpecSessionVar.is must throwA[IllegalAccessException]
        OutOfScopeSpecSessionVar.set("x") must throwA[IllegalAccessException]
      }
    }

    "still throw for out-of-scope RequestVar and TransientRequestVar access" in {
      withFlagOn {
        OutOfScopeSpecRequestVar.is must throwA[IllegalAccessException]
        OutOfScopeSpecRequestVar.set("x") must throwA[IllegalAccessException]
        OutOfScopeSpecTransientVar.is must throwA[IllegalAccessException]
      }
    }

    "allow SessionVar and RequestVar access inside a request scope" in {
      withFlagOn {
        MockWeb.testS("http://test/out-of-scope-in-scope", Full(new LiftSession("/ctx", "scope-session", Empty))) {
          OutOfScopeSpecSessionVar.set("session-value")
          OutOfScopeSpecRequestVar.set("request-value")
          (OutOfScopeSpecSessionVar.is + "/" + OutOfScopeSpecRequestVar.is) === "session-value/request-value"
        }
      }
    }
  }
}
