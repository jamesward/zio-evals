package com.jamesward.zio_evals.inspector

import com.jamesward.tailwind4s.tw
import com.jamesward.zio_evals.inspector.Html.*
import com.jamesward.zio_evals.inspector.Js.native
import org.scalajs.dom

import scala.scalajs.js
import scala.scalajs.js.URIUtils.encodeURIComponent

/** The inspector's API, as the page fetches it for its file (`#app`'s `data-file`). */
object Api:

  private def file: String = Option(dom.document.getElementById("app")).fold("")(_.getAttribute("data-file"))

  /** `path`'s JSON for the page's file (and `param`'s `value`, when there's one), as `A`; or why not. */
  def get[A <: js.Any](path: String, param: String = "", value: String = "")(ok: A => Unit, failed: String => Unit): Unit =
    val query = "file=" + encodeURIComponent(file) + (if param.isEmpty then "" else "&" + param + "=" + encodeURIComponent(value))
    dom.fetch(path + "?" + query).`then`[Unit]: r =>
      r.text().`then`[Unit]: text =>
        // the API's JSON, which its server writes from the types the facades mirror
        if r.ok then ok(js.JSON.parse(text).asInstanceOf[A]) else failed(text)
      : Unit | js.Thenable[Unit]
    .`catch`[Unit](e => failed("" + e))

/**
 * The trajectory inspector's script: its file page (`#app`), and the times of its pages (`<time datetime>`, written in
 * UTC) in the browser's time zone.
 */
object Inspector:

  def main(args: Array[String]): Unit =
    times()
    Option(dom.document.getElementById("app")).foreach: app =>
      Api.get[Summary]("/api/file")(
        data =>
          val page = FilePage(app, data)
          // a link to an entry (`#e42`) opens it
          val linked = Option(js.RegExp("^#e(\\d+)$").exec(dom.window.location.hash))
            .flatMap(m => m(1).toOption).flatMap(s => Js.int(s).toOption).filter(i => i < data.entries.length)
          linked.foreach(page.open)
          page.render()
          linked.foreach(i => Option(dom.document.getElementById("e" + i)).foreach(_.scrollIntoView())),
        e => replace(app, js.Array(text("p", js.Array(cls(tw"text-red-400")), "Couldn't read the file: " + e))))

  private def times(): Unit =
    dom.document.querySelectorAll("time[datetime]").native.forEach: t =>
      val at = js.Date.parse(t.getAttribute("datetime"))
      if !at.isNaN then
        t.setAttribute("title", t.getAttribute("datetime"))
        t.textContent = Format.dateTime(at, millis = false)
