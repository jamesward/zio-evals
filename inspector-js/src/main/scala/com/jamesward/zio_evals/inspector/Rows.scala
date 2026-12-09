package com.jamesward.zio_evals.inspector

import com.jamesward.tailwind4s.tw
import com.jamesward.zio_evals.inspector.Html.*
import com.jamesward.zio_evals.inspector.Js.native
import org.scalajs.dom
import org.scalajs.dom.Element

import scala.scalajs.js

/** The shown rows' span in time, for each row's offset and its bar on the timeline; `any` if a row has a time. */
final case class Timeline(from: Double, span: Double, any: Boolean)

object Timeline:
  def apply(rows: js.Array[Entry]): Timeline =
    val timed = rows.native.filter(_.start.isDefined)
    if timed.length == 0 then Timeline(0, 1, any = false)
    else
      val from = timed.native.map(_.start.get).reduce((a, b) => math.min(a, b))
      val to = timed.native.map(e => e.start.get + e.ms.getOrElse(0.0)).reduce((a, b) => math.max(a, b))
      Timeline(from, math.max(to - from, 1), any = true)

/** An entry's row, and the row below it that opens to its detail (fetched when it opens). */
object Rows:

  def apply(e: Entry, trajectory: Option[String], timeline: Timeline, opened: Boolean,
      toggle: (Int, Boolean) => Unit): js.Array[Child] =
    val cell = el("td", js.Array(attr("colspan", "8"), cls(tw"bg-slate-900")))
    val extra = el("tr", js.Array(cls(if opened then "" else tw"hidden")), js.Array(cell))
    val at = e.start.filter(_ => timeline.any).fold("")(s => Format.offset(s - timeline.from))
    val used = if !Format.tok(e.inputTokens).isEmpty || !Format.tok(e.outputTokens).isEmpty then
      Format.tok(e.inputTokens) + " / " + Format.tok(e.outputTokens) else ""
    val bar: Child = e.start.toOption.zip(e.ms.toOption.filter(_ > 0)).fold("")((s, ms) => this.bar(e, s, ms, timeline))
    val row = el("tr", js.Array(attr("id", "e" + e.i), cls(tw"cursor-pointer border-t border-slate-800/60 hover:bg-slate-900")), js.Array(
      text("td", js.Array(cls(tw"whitespace-nowrap px-1 font-mono text-xs text-slate-400"), title(Format.clock(e.start))), at),
      el("td", js.Array(cls(tw"px-1")), js.Array(text("span", js.Array(cls(Styles.badge, Styles.kind(e.kind))), e.kind))),
      text("td", js.Array(cls(tw"whitespace-nowrap truncate px-1")), e.title),
      text("td", js.Array(cls(tw"whitespace-nowrap px-1 text-right")), Format.ms(e.ms)),
      text("td", js.Array(cls(tw"whitespace-nowrap px-1 text-right text-xs")), used),
      el("td", js.Array(cls(tw"px-1")), js.Array(bar)),
      text("td", js.Array(cls(tw"truncate px-1 font-mono text-xs text-slate-500"), title(trajectory.getOrElse(""))), trajectory.getOrElse("")),
      text("td", js.Array(cls(tw"max-w-0 w-full truncate px-1 text-slate-300"), title(e.summary)), e.summary)))
    row.addEventListener("click", (_: dom.Event) =>
      val opening = extra.classList.contains("hidden")
      extra.classList.toggle("hidden")
      toggle(e.i, opening)
      if opening then Details.load(e.i, cell))
    if opened then Details.load(e.i, cell)
    js.Array(row, extra)

  // a bar over the row's span, against the shown rows' span
  private def bar(e: Entry, start: Double, ms: Double, t: Timeline): Element =
    val left = (start - t.from) / t.span * 100
    val width = math.max(ms / t.span * 100, 0.4)
    el("div", js.Array(cls(tw"relative h-2 w-40 rounded bg-slate-900")), js.Array(
      el("div", js.Array(cls(tw"absolute h-2 rounded", Styles.kind(e.kind)), attr("style", "left:" + left + "%;width:" + width + "%")))))
