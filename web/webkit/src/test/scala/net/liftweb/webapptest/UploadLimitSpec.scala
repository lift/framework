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
package webapptest

import java.io.ByteArrayInputStream
import java.util.{ArrayList, Collection}

import jakarta.servlet.http.Part

import org.specs2.mutable.Specification

import common._
import http.LiftRules
import mocks.{MockHttpServletRequest, MockServletContext}
import http.provider.{HTTPContext, HTTPProvider}
import http.provider.servlet.{HTTPRequestServlet, HTTPServletContext}

/**
 * Unit specs for the upload-limit enforcement in `HTTPRequestServlet.extractFiles`
 * (lift/framework#2060 review): an oversized declared `Content-Length` must be
 * rejected before the container is asked to parse the body, a chunked request
 * (no declared length) must still be bounded by the sum of its parts, and the
 * part-size checks must fire after parsing.
 *
 * These run against stub `HttpServletRequest`/`Part` implementations so the
 * limits can be exercised without a container; the end-to-end behavior is in
 * `UploadIngestionSpec`.
 */
class UploadLimitSpec extends Specification {
  sequential

  private object testProvider extends HTTPProvider {
    def context: HTTPContext =
      new HTTPServletContext(new MockServletContext("target/test1-1.0-SNAPSHOT"))
  }

  private class StubPart(name: String, size: Long, fileName: String, content: Array[Byte]) extends Part {
    def getInputStream: java.io.InputStream = new ByteArrayInputStream(content)
    def getContentType: String = "application/octet-stream"
    def getName: String = name
    def getSize: Long = size
    def write(fileName: String): Unit = ()
    def delete(): Unit = ()
    def getHeader(name: String): String = null
    def getHeaders(name: String): Collection[String] = new ArrayList[String]()
    def getHeaderNames: Collection[String] = new ArrayList[String]()
    def getSubmittedFileName: String = fileName
  }

  private class StubRequest(declaredLength: Long, val stubParts: Seq[Part]) extends MockHttpServletRequest {
    var partsRequested = false

    override def getContentLengthLong(): Long = declaredLength

    override def getParts(): Collection[Part] = {
      partsRequested = true
      val list = new ArrayList[Part]()
      stubParts.foreach(list.add)
      list
    }
  }

  private def adapterOn(raw: MockHttpServletRequest): HTTPRequestServlet =
    new HTTPRequestServlet(raw, testProvider)

  private def withLimits[T](maxRequest: Long, maxFile: Long)(f: => T): T = {
    val oldRequest = LiftRules.maxMimeSize
    val oldFile = LiftRules.maxMimeFileSize
    LiftRules.maxMimeSize = maxRequest
    LiftRules.maxMimeFileSize = maxFile
    try {
      f
    } finally {
      LiftRules.maxMimeSize = oldRequest
      LiftRules.maxMimeFileSize = oldFile
    }
  }

  private def filePart(name: String, size: Int): StubPart =
    new StubPart(name, size.toLong, name + ".bin", Array.fill(size)(1.toByte))

  "HTTPRequestServlet.extractFiles upload limits" should {

    "reject a declared Content-Length above maxMimeSize before getParts is called" in {
      withLimits(maxRequest = 1000L, maxFile = 1000L) {
        val raw = new StubRequest(1001L, Nil)
        adapterOn(raw).extractFiles must throwA[jakarta.servlet.ServletException]
        raw.partsRequested must beFalse
      }
    }

    "ask the container for parts when the declared Content-Length fits maxMimeSize" in {
      withLimits(maxRequest = 1000L, maxFile = 1000L) {
        val raw = new StubRequest(1000L, Nil)
        adapterOn(raw).extractFiles must_== Nil
        raw.partsRequested must beTrue
      }
    }

    "reject a chunked request (unknown length) whose parts total more than maxMimeSize" in {
      withLimits(maxRequest = 1000L, maxFile = 10000L) {
        val raw = new StubRequest(-1L, List(filePart("a", 600), filePart("b", 600)))
        adapterOn(raw).extractFiles must throwA[jakarta.servlet.ServletException]
        raw.partsRequested must beTrue
      }
    }

    "accept a chunked request (unknown length) whose parts total fits maxMimeSize" in {
      withLimits(maxRequest = 1000L, maxFile = 10000L) {
        val raw = new StubRequest(-1L, List(filePart("a", 600)))
        adapterOn(raw).extractFiles.map(_.name) must_== List("a")
      }
    }

    "reject a file part larger than maxMimeFileSize" in {
      withLimits(maxRequest = 10000L, maxFile = 100L) {
        val raw = new StubRequest(1000L, List(filePart("upfile", 101)))
        adapterOn(raw).extractFiles must throwA[jakarta.servlet.ServletException]
      }
    }

    "accept a file part within the limits" in {
      withLimits(maxRequest = 10000L, maxFile = 1000L) {
        val raw = new StubRequest(1000L, List(filePart("upfile", 2)))
        val params = adapterOn(raw).extractFiles
        params.map(_.name) must_== List("upfile")
      }
    }
  }
}
