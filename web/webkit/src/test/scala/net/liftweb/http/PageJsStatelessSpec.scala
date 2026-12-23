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

package net.liftweb
package http

import scala.xml.{Node, NodeSeq}

import org.specs2.mutable.Specification

import common._
import net.liftweb.http.js.{JsCmds, pageScript}
import net.liftweb.http.js.JE.{JsRaw, Str}
import net.liftweb.mockweb.MockWeb
import net.liftweb.util.{Helpers, NamedPF}
import net.liftweb.http.SpecContextHelpers._

/**
 * Regression specs for lift/framework#1946: page-specific JavaScript must not
 * be emitted as an external `.../lift/page/<rv>.js` reference on stateless
 * renders, because the stateless session is discarded and the follow-up GET
 * can never be served.
 */
class PageJsStatelessSpec extends Specification {
  sequential

  private val fullTemplate: NodeSeq =
    <html>
      <head>
        <title>Page JS test</title>
      </head>
      <body>
        <div id="content">Hello</div>
      </body>
    </html>

  private val eventFullTemplate: NodeSeq =
    <html>
      <head>
        <title>Page JS test</title>
      </head>
      <body>
        <div id="content" onclick="tryme();">Hello</div>
      </body>
    </html>

  private val fragmentTemplate: NodeSeq =
    <div id="content" onclick="tryme();">Hello</div>

  private val endTagPattern = """(?i)</script(?=[\s/>]|$)""".r

  private def newRules(
    includeJsSettings: Boolean = false,
    autoIncludeAjax: Option[Boolean] = None,
    extractEvents: Boolean = false
  ): LiftRules = {
    val rules = new LiftRules()
    if (!includeJsSettings) {
      rules.javaScriptSettings.default.set(() => () => Empty)
    }
    rules.extractInlineJavaScript = extractEvents
    autoIncludeAjax.foreach { include =>
      rules.autoIncludeAjaxCalc.default.set(() => () => (_: LiftSession) => include)
    }
    rules
  }

  private def newStatelessSession(): LiftSession with StatelessSession = {
    val req = MockWeb.testReq("http://test/page") { r => r }
    LiftRules.statelessSession.vend.apply(req)
  }

  private def responseNode(response: LiftResponse): Node =
    response match {
      case xhtml: XhtmlResponse => xhtml.out
      case other                => throw new RuntimeException("Unexpected response: " + other)
    }

  private def occurrences(haystack: String, needle: String): Int = {
    var idx = 0
    var count = 0
    var continue = true
    while (continue) {
      val found = haystack.indexOf(needle, idx)
      if (found >= 0) {
        count += 1
        idx = found + needle.length
      } else {
        continue = false
      }
    }
    count
  }

  "LiftMerge page-specific JavaScript on stateless pages" should {
    "emit an inline script tag and leave pageScript empty for a stateless merge" in {
      val rules = newRules()
      withLiftRules(rules) {
        val session = newStatelessSession()
        withLiftContext(rules, session) {
          S.appendJs(JsCmds.JsCrVar("statelessAppended", JsRaw("1")))
          val result = session.merge(fullTemplate, Req.nil)
          val scripts = result \\ "script"
          val markup = result.toString

          markup.contains("/lift/page/") must beFalse
          scripts must haveLength(1)
          scripts.map(_ \@ "src").filter(_.nonEmpty) must beEmpty
          scripts.map(_ \@ "type") must contain("text/javascript")
          scripts.map(_.text).mkString must contain("var statelessAppended = 1;")
          pageScript.is.isDefined must beFalse
        }
      }
    }

    "emit inline page JS through processTemplate and not serve the page.js URL for a stateless session" in {
      val rules = newRules()
      withLiftRules(rules) {
        val session = newStatelessSession()
        var rendered: Node = <div/>
        var renderVersion = ""
        var pageScriptAfterRender: Box[JavaScriptResponse] =
          Full(JavaScriptResponse(JsCmds.Noop, Nil, Nil, 200))

        MockWeb.testS("http://test/page", Full(session)) {
          S.appendJs(JsCmds.JsCrVar("statelessRoundTrip", JsRaw("42")))
          val req = S.request.openOrThrowException("expected request")
          val response = session.processTemplate(Full(fullTemplate), req, req.path, 200)
            .openOrThrowException("expected response")
          rendered = responseNode(response)
          renderVersion = S.renderVersion
          pageScriptAfterRender = pageScript.is
        }

        val scripts = rendered \\ "script"
        rendered.toString.contains("/lift/page/") must beFalse
        scripts must haveLength(1)
        scripts.map(_ \@ "src").filter(_.nonEmpty) must beEmpty
        scripts.map(_.text).mkString must contain("var statelessRoundTrip = 42;")
        pageScriptAfterRender.isDefined must beFalse
        renderVersion.nonEmpty must beTrue

        val dispatched = MockWeb.testS(s"http://test/lift/page/$renderVersion.js", Full(session)) {
          val req = S.request.openOrThrowException("expected request")
          NamedPF.find(req, LiftRules.dispatchTable(req.request)).flatMap(pf => pf(req)())
        }
        dispatched.isDefined must beFalse
      }
    }

    "keep event attributes inline and emit appended JS without lift init by default for stateless pages" in {
      val rules = newRules(includeJsSettings = true, extractEvents = true)
      withLiftRules(rules) {
        val session = newStatelessSession()
        withLiftContext(rules, session) {
          S.appendJs(JsCmds.JsCrVar("statelessDefault", JsRaw("2")))
          val result = session.merge(eventFullTemplate, Req.nil)
          val scripts = result \\ "script"
          val scriptText = scripts.map(_.text).mkString
          val markup = result.toString
          val content = (result \\ "div").head

          scripts must haveLength(1)
          scripts.map(_ \@ "src").filter(_.nonEmpty) must beEmpty
          scriptText must contain("var statelessDefault = 2;")
          scriptText.contains("tryme()") must beFalse
          scriptText.contains("lift.onEvent") must beFalse
          markup.contains("lift.onEvent") must beFalse
          (content \@ "onclick") === "tryme();"
          markup.contains("window.lift.init") must beFalse
          markup.contains("window.lift.extend") must beFalse
          pageScript.is.isDefined must beFalse
        }
      }
    }

    "extract event handlers into inline page JS when stateless autoIncludeAjaxCalc includes lift.js" in {
      val rules = newRules(includeJsSettings = true, autoIncludeAjax = Some(true), extractEvents = true)
      withLiftRules(rules) {
        val session = newStatelessSession()
        withLiftContext(rules, session) {
          S.appendJs(JsCmds.JsCrVar("statelessExtracted", JsRaw("22")))
          val result = session.merge(eventFullTemplate, Req.nil)
          val body = (result \ "body").head
          val scripts = body \ "script"
          val scriptText = scripts.map(_.text).mkString
          val markup = result.toString
          val content = (result \\ "div").head

          scripts must haveLength(2)
          (scripts.head \@ "src") must endWith("/lift.js")
          (scripts(1) \@ "src") must beEmpty
          (content \@ "onclick") must beEmpty
          scriptText must contain("lift.onEvent")
          scriptText must contain("tryme()")
          scriptText must contain("statelessExtracted")
          occurrences(markup, "window.lift.init") === 1
          pageScript.is.isDefined must beFalse
        }
      }
    }

    "extract event handlers for a stateful render" in {
      val rules = newRules(includeJsSettings = false, extractEvents = true)
      withLiftRules(rules) {
        val session = new LiftSession("", "stateful-extract-" + Helpers.nextFuncName, Empty)
        withLiftContext(rules, session) {
          val result = session.merge(eventFullTemplate, Req.nil)
          val markup = result.toString
          val content = (result \\ "div").head
          val scripts = result \\ "script"

          scripts.exists(s => (s \@ "src").contains("/lift/page/")) must beTrue
          (content \@ "onclick") must beEmpty
          markup.contains("onclick=") must beFalse
          pageScript.is must beLike {
            case Full(response) =>
              response.js.toJsCmd must contain("lift.onEvent")
              response.js.toJsCmd must contain("tryme()")
          }
        }
      }
    }

    "emit lift.js before the inline page JS and init once when autoIncludeAjaxCalc is true" in {
      val rules = newRules(includeJsSettings = true, autoIncludeAjax = Some(true))
      withLiftRules(rules) {
        val session = newStatelessSession()
        withLiftContext(rules, session) {
          S.appendJs(JsCmds.JsCrVar("statelessWithLiftJs", JsRaw("3")))
          val result = session.merge(fullTemplate, Req.nil)
          val body = (result \ "body").head
          val scripts = body \ "script"
          val scriptText = scripts.map(_.text).mkString
          val markup = result.toString

          scripts must haveLength(2)
          (scripts.head \@ "src") must endWith("/lift.js")
          (scripts(1) \@ "src") must beEmpty
          scriptText must contain("window.lift.init")
          scriptText must contain("statelessWithLiftJs")
          occurrences(markup, "window.lift.init") === 1
          pageScript.is.isDefined must beFalse
        }
      }
    }

    "omit lift.js and init from a no-html/head/body fragment even when autoIncludeAjaxCalc is true" in {
      val rules = newRules(includeJsSettings = true, autoIncludeAjax = Some(true), extractEvents = true)
      withLiftRules(rules) {
        val session = newStatelessSession()
        withLiftContext(rules, session) {
          S.appendJs(JsCmds.JsCrVar("statelessFragment", JsRaw("4")))
          val result = session.merge(fragmentTemplate, Req.nil)
          val scripts = result \\ "script"
          val scriptText = scripts.map(_.text).mkString
          val markup = result.toString

          scripts must haveLength(1)
          scripts.map(_ \@ "src").filter(_.nonEmpty) must beEmpty
          scriptText must contain("var statelessFragment = 4;")
          scriptText.contains("lift.onEvent") must beFalse
          (result \@ "onclick") === "tryme();"
          markup.contains("lift.js") must beFalse
          markup.contains("window.lift.init") must beFalse
          markup.contains("window.lift.extend") must beFalse
          pageScript.is.isDefined must beFalse
        }
      }
    }

    "still emit appended JS inline when javaScriptSettings is Empty" in {
      val rules = newRules(includeJsSettings = false, extractEvents = true)
      withLiftRules(rules) {
        val session = newStatelessSession()
        withLiftContext(rules, session) {
          S.appendJs(JsCmds.JsCrVar("statelessNoInit", JsRaw("5")))
          val result = session.merge(fragmentTemplate, Req.nil)
          val scripts = result \\ "script"
          val scriptText = scripts.map(_.text).mkString
          val markup = result.toString

          scripts must haveLength(1)
          scripts.map(_ \@ "src").filter(_.nonEmpty) must beEmpty
          scriptText must contain("var statelessNoInit = 5;")
          scriptText.contains("lift.onEvent") must beFalse
          (result \@ "onclick") === "tryme();"
          markup.contains("window.lift.init") must beFalse
          markup.contains("window.lift.extend") must beFalse
          pageScript.is.isDefined must beFalse
        }
      }
    }

    "emit no script element when page JS is empty in a full document" in {
      val rules = newRules(includeJsSettings = false, autoIncludeAjax = Some(false))
      withLiftRules(rules) {
        val session = newStatelessSession()
        withLiftContext(rules, session) {
          val result = session.merge(fullTemplate, Req.nil)

          (result \\ "script") must beEmpty
          pageScript.is.isDefined must beFalse
        }
      }
    }

    "emit no script element when page JS is empty in a fragment" in {
      val rules = newRules(includeJsSettings = false, autoIncludeAjax = Some(false))
      withLiftRules(rules) {
        val session = newStatelessSession()
        withLiftContext(rules, session) {
          val result = session.merge(<div id="content">Hello</div>, Req.nil)

          (result \\ "script") must beEmpty
          pageScript.is.isDefined must beFalse
        }
      }
    }

    "keep the external page.js tag and serve it for a stateful processTemplate render" in {
      val rules = newRules(includeJsSettings = true)
      withLiftRules(rules) {
        val session = new LiftSession("", "stateful-" + Helpers.nextFuncName, Empty)
        var rendered: Node = <div/>
        var renderVersion = ""

        MockWeb.testS("http://test/page", Full(session)) {
          S.appendJs(JsCmds.JsCrVar("statefulPageJs", JsRaw("7")))
          val req = S.request.openOrThrowException("expected request")
          val response = session.processTemplate(Full(fullTemplate), req, req.path, 200)
            .openOrThrowException("expected response")
          rendered = responseNode(response)
          renderVersion = S.renderVersion
        }

        val scripts = rendered \\ "script"
        val expectedPath = s"/lift/page/$renderVersion.js"
        scripts.exists(s => (s \@ "src").endsWith(expectedPath)) must beTrue
        scripts.map(_.text).mkString.contains("var statefulPageJs = 7;") must beFalse

        val dispatched = MockWeb.testS(s"http://test/lift/page/$renderVersion.js", Full(session)) {
          val req = S.request.openOrThrowException("expected request")
          NamedPF.find(req, LiftRules.dispatchTable(req.request)).flatMap(pf => pf(req)())
        }
        dispatched must beLike {
          case Full(response: JavaScriptResponse) =>
            response.js.toJsCmd must contain("var statefulPageJs = 7;")
            response.js.toJsCmd must contain("window.lift.init")
        }
      }
    }

    "use the inline path for a >> Stateless page rendered under an existing stateful session" in {
      val rules = newRules(includeJsSettings = true)
      withLiftRules(rules) {
        val session = new LiftSession("", "stateful-stateless-loc-" + Helpers.nextFuncName, Empty)
        var rendered: Node = <div/>
        var pageScriptAfterRender: Box[JavaScriptResponse] =
          Full(JavaScriptResponse(JsCmds.Noop, Nil, Nil, 200))

        MockWeb.testS("http://test/page", Full(session)) {
          S.appendJs(JsCmds.JsCrVar("statelessLocPageJs", JsRaw("8")))
          val req = S.request.openOrThrowException("expected request")
          val response = session.doAsStateless {
            session.processTemplate(Full(fullTemplate), req, req.path, 200)
          }.openOrThrowException("expected response")
          rendered = responseNode(response)
          pageScriptAfterRender = pageScript.is
        }

        val scripts = rendered \\ "script"
        rendered.toString.contains("/lift/page/") must beFalse
        scripts must haveLength(1)
        scripts.map(_ \@ "src").filter(_.nonEmpty) must beEmpty
        scripts.map(_.text).mkString must contain("var statelessLocPageJs = 8;")
        pageScriptAfterRender.isDefined must beFalse
      }
    }
  }

  "JsCmds.Script" should {
    "neutralize browser-recognized script end tags regardless of case and trailing characters" in {
      val endTags = List(
        "</script>",
        "</SCRIPT>",
        "</ScRiPt>",
        "</script >",
        "</script\t>",
        "</script/>",
        "</script\n>",
        "</script"
      )
      val failures = endTags.flatMap { input =>
        val content = JsCmds.Script(JsCmds.Run(input)).text
        val expected = "<\\/" + input.drop(2)
        if (content.contains(expected) && endTagPattern.findFirstIn(content).isEmpty) {
          Nil
        } else {
          List((input, content))
        }
      }
      failures must beEmpty

      val cdataWrapped = JsCmds.Script(JsCmds.Run("</script>")).text
      cdataWrapped must contain("// <![CDATA[")
      cdataWrapped must contain("// ]]>")

      JsCmds.Script(JsCmds.Run("</scriptx>")).text must contain("</scriptx>")
      JsCmds.Script(JsCmds.Run("a < b")).text must contain("a < b")
    }

    "neutralize script end tags in stateless inline page JS" in {
      val rules = newRules()
      withLiftRules(rules) {
        val session = newStatelessSession()
        withLiftContext(rules, session) {
          S.appendJs(JsCmds.JsCrVar("v", Str("</ScRiPt><img src=x onerror=alert(1)>")))
          val result = session.merge(fullTemplate, Req.nil)
          val scripts = result \\ "script"
          val content = scripts.map(_.text).mkString
          val markup = result.toString

          scripts must haveLength(1)
          content must contain("<\\/ScRiPt>")
          endTagPattern.findFirstIn(content) must beNone
          endTagPattern.findAllIn(markup).toList must haveLength(1)
        }
      }
    }
  }
}
