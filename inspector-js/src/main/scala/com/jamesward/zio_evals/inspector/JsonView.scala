package com.jamesward.zio_evals.inspector

import com.jamesward.tailwind4s.tw
import com.jamesward.zio_evals.inspector.Html.*

import scala.annotation.tailrec
import scala.scalajs.js

/**
 * JSON's tokens, coloured: keys, strings, numbers, literals; the rest (punctuation, space) as it is, as text. Past
 * [[Max]] characters it's left plain. JavaScript's own `RegExp` (Java's regex would add some 70 KB to the script).
 */
object JsonView:

  val Max = 500000

  private def token = js.RegExp("""("(?:\\.|[^"\\])*")(\s*:)?|(-?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?)|\b(true|false|null)\b""", "g")

  private def span(c: String, s: String): Child = text("span", js.Array(cls(c)), s)

  def highlighted(s: String): js.Array[Child] =
    if s.length > Max then js.Array(s)
    else
      // built as it goes, into one array: a page's JSON can be thousands of tokens. The RegExp moves along the text
      // itself (its `lastIndex`) as it matches.
      val out = js.Array[Child]()
      val re = token
      @tailrec
      def go(at: Int): Unit =
        val m = re.exec(s)
        if m == null then (if at < s.length then out.push(s.substring(at)))
        else
          if m.index > at then out.push(s.substring(at, m.index))
          if m(1).isDefined then
            out.push(span(if m(2).isDefined then tw"text-sky-300" else tw"text-emerald-300", m(1).get))
            if m(2).isDefined then out.push(m(2).get)
          else if m(3).isDefined then out.push(span(tw"text-amber-300", m(3).get))
          else out.push(span(tw"text-fuchsia-300", m(4).getOrElse("")))
          go(m.index + m(0).getOrElse("").length)
      go(0)
      out

  /** Whether a text is JSON (a tool's result often is), so it's highlighted too: a text that doesn't parse isn't. */
  def isJson(s: String): Boolean =
    val t = s.trim
    (t.startsWith("{") || t.startsWith("[")) &&
      (try
        js.JSON.parse(t)
        true
      catch case _: js.JavaScriptException => false)

  def pretty(json: js.Any): String = js.JSON.stringify(json, null, 2)
