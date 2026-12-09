package com.jamesward.zio_evals.inspector

import com.jamesward.tailwind4s.tw
import com.jamesward.zio_evals.inspector.Html.*
import com.jamesward.zio_evals.inspector.Js.native
import org.scalajs.dom
import org.scalajs.dom.Element

import scala.scalajs.js
import scala.scalajs.js.JSNumberOps.*

/**
 * An entry's detail, fetched when its row opens: when it ran, how long it took, its tokens, its step, and each part
 * (message, reasoning, an exchange's request and response, arguments, result, metrics, the step's ATIF).
 */
object Details:

  def load(i: Int, cell: Element): Unit =
    replace(cell, js.Array(text("span", js.Array(cls(tw"text-slate-400")), "Loading…")))
    Api.get[Detail]("/api/entry", "i", "" + i)(
      d => replace(cell, js.Array(view(d))),
      e => replace(cell, js.Array(text("span", js.Array(cls(tw"text-red-400")), e))))

  private def view(d: Detail): Element =
    val e = d.entry
    val facts = js.Array[Child]()
    e.start.foreach(s => facts.push(text("span", js.Array(), "at " + Format.dateTime(s))))
    e.ms.foreach(ms => facts.push(text("span", js.Array(), "took " + Format.ms(ms))))
    if e.inputTokens.exists(_ > 0) || e.outputTokens.exists(_ > 0) then
      facts.push(text("span", js.Array(), e.inputTokens.getOrElse(0.0).toFixed(0) + " tokens in, " +
        e.outputTokens.getOrElse(0.0).toFixed(0) + " out"))
    facts.push(text("span", js.Array(), "step " + e.step))
    el("div", js.Array(cls(tw"space-y-2 p-2")),
      js.Array[Child](el("div", js.Array(cls(tw"flex flex-wrap gap-4 text-xs text-slate-400")), facts))
        .concat(d.parts.native.map(p => part(p): Child)))

  private def part(p: Part): Element =
    val body = p.json.fold(p.text.getOrElse(""))(JsonView.pretty)
    val shown = if p.json.isDefined || JsonView.isJson(body) then JsonView.highlighted(body) else js.Array[Child](body)
    val copy = text("button", js.Array(cls(tw"text-xs text-cyan-300 hover:underline"),
      onClick(dom.window.navigator.clipboard.writeText(body))), "copy")
    // the step's whole ATIF is there to look at, not to read first
    val attrs = js.Array(cls(tw"rounded border border-slate-800"))
    if body.length <= 4000 && !p.label.endsWith("(ATIF)") then attrs.push(attr("open", ""))
    // the copy button is in the part, not its summary: a summary can't hold a control
    el("details", attrs, js.Array(
      el("summary", js.Array(cls(tw"cursor-pointer px-2 py-1 text-xs text-slate-300")), js.Array(
        p.label + " ", text("span", js.Array(cls(tw"text-slate-500")), Format.count(body.length) + " chars"))),
      el("div", js.Array(cls(tw"relative")), js.Array(
        el("div", js.Array(cls(tw"absolute top-1 right-3")), js.Array(copy)),
        el("pre", js.Array(cls(tw"max-h-[32rem] overflow-auto whitespace-pre-wrap break-words rounded bg-slate-950 p-2 font-mono text-xs")),
          shown)))))
