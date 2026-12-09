package com.jamesward.zio_evals.inspector

import com.jamesward.tailwind4s.tw
import com.jamesward.zio_evals.inspector.Html.*
import com.jamesward.zio_evals.inspector.Js.native
import org.scalajs.dom
import org.scalajs.dom.Element

import scala.scalajs.js

/**
 * The page for one file: its totals, its trajectories, and every step, tool call and result, filterable, each
 * opening to its detail ([[Details]]). The page is drawn from [[FilePage.State]], and drawn again when it changes.
 */
final class FilePage(app: Element, data: Summary):
  import FilePage.*

  // the page's one changing thing: what's shown, replaced whole on each change (never changed in place)
  private var state = State(data.totals.native.map(_.kind), None, "", js.Array(), 1500)
  private val entries = el("section")

  private def update(f: State => State, all: Boolean = true): Unit =
    state = f(state)
    if all then render() else renderEntries()

  def open(i: Int): Unit = state = state.copy(open = state.open.concat(js.Array(i)), limit = math.max(state.limit, i + 1))

  def render(): Unit =
    val sections = js.Array[Child]()
    if data.problems.length > 0 then sections.push(problems)
    sections.push(totals, trajectories, filters, entries)
    replace(app, sections)
    renderEntries()

  private def problems: Element =
    el("section", js.Array(cls(tw"rounded border border-red-900 bg-red-950/40 p-2 text-xs text-red-300")),
      js.Array[Child](text("div", js.Array(cls(tw"font-semibold")), "Not valid ATIF:"))
        .concat(data.problems.native.map(p => text("div", js.Array(cls(tw"font-mono")), p): Child)))

  private def totals: Element =
    el("section", js.Array(cls(tw"grid grid-cols-2 gap-2 md:grid-cols-3 xl:grid-cols-6")), data.totals.native.map: t =>
      val time = if t.ms > 0 then Format.ms(t.ms) + " total" else ""
      val used = if t.inputTokens > 0 || t.outputTokens > 0 then
        " · " + Format.tok(t.inputTokens) + " in / " + Format.tok(t.outputTokens) + " out" else ""
      el("div", js.Array(cls(tw"rounded border border-slate-800 bg-slate-900 p-2")), js.Array(
        el("div", js.Array(cls(tw"flex items-center gap-2")), js.Array(
          text("span", js.Array(cls(Styles.badge, Styles.kind(t.kind))), t.kind),
          text("span", js.Array(cls(tw"font-semibold")), "" + t.count))),
        text("div", js.Array(cls(tw"mt-1 text-xs text-slate-400")), time + used))): Child)

  private def trajectories: Element =
    if data.trajectories.length == 0 then text("p", js.Array(cls(tw"text-slate-400")), "No ATIF trajectories in this file.")
    else
      val head = js.Array("trajectory", "prompt", "outcome", "time", "steps", "tools", "LLM calls", "tokens in/out", "cached", "cost", "model")
      el("section", children = js.Array(
        text("h2", js.Array(cls(tw"mb-1 font-semibold text-slate-300")), "Trajectories"),
        el("table", js.Array(cls(tw"w-full")), js.Array(
          el("thead", children = js.Array(el("tr", js.Array(cls(tw"text-left text-xs text-slate-400")),
            head.native.map(h => text("th", js.Array(cls(tw"px-1")), h): Child)))),
          el("tbody", children = data.trajectories.native.map(t => trajectory(t): Child))))))

  private def trajectory(t: TrajectorySummary): Element =
    val chosen = state.trajectory.contains(t.id)
    val failed: Child = if t.failedCalls > 0 then text("span", js.Array(cls(tw"text-red-400")), " (" + t.failedCalls + " failed)") else ""
    def td(s: String) = text("td", js.Array(cls(tw"px-1")), s)
    el("tr", js.Array(cls(tw"cursor-pointer border-t border-slate-800 hover:bg-slate-900", if chosen then tw"bg-slate-800" else ""),
      onClick(update(s => s.copy(trajectory = if chosen then None else Some(t.id))))), js.Array(
      text("td", js.Array(cls(tw"px-1 font-mono text-xs text-cyan-300", if t.parent.isDefined then tw"pl-4" else "")), t.label),
      text("td", js.Array(cls(tw"max-w-xl truncate px-1"), title(t.prompt)), t.prompt),
      text("td", js.Array(cls(tw"px-1", Styles.outcome(t.outcome.toOption)), title(t.rationale.getOrElse(""))), t.outcome.getOrElse("")),
      td(Format.ms(t.wallMs)),
      td("" + t.steps),
      el("td", js.Array(cls(tw"px-1")), js.Array("" + t.toolCalls, failed)),
      td(if t.llmCalls > 0 then "" + t.llmCalls else ""),
      td(Format.tokens(t.inputTokens, t.outputTokens)),
      td(Format.tok(t.cachedTokens)),
      td(Format.usd(t.costUsd)),
      text("td", js.Array(cls(tw"px-1 text-xs text-slate-400")), t.model.getOrElse("") + " (" + t.agent + ")")))

  private def filters: Element =
    val kinds = Kind.all.native.map(_.toString).native.filter(k => data.totals.native.some(_.kind == k)).native.map: k =>
      val on = state.kinds.native.includes(k)
      text("button", js.Array(cls(Styles.badge, Styles.kind(k), if on then "" else tw"opacity-30"),
        onClick(update(s => s.copy(kinds = if on then s.kinds.native.filter(_ != k) else s.kinds.concat(js.Array(k)))))), k): Child
    val select = el("select", js.Array(attr("name", "trajectory"), attr("aria-label", "trajectory"), cls(tw"rounded bg-slate-900 px-1 py-0.5")),
      js.Array[Child](option("", "all trajectories")).concat(data.trajectories.native.map(t => option("" + t.id, t.label): Child)))
    select.addEventListener("change", (ev: dom.Event) =>
      ev.target match
        case s: dom.HTMLSelectElement => update(_.copy(trajectory = Js.int(s.value).toOption))
        case _                        => ())
    val search = el("input", js.Array(attr("type", "search"), attr("name", "search"), attr("aria-label", "search"),
      cls(tw"w-64 rounded bg-slate-900 px-2 py-0.5"), attr("placeholder", "search"), attr("value", state.text)))
    search.addEventListener("input", (ev: dom.Event) =>
      ev.target match
        case i: dom.HTMLInputElement => update(_.copy(text = i.value.toLowerCase), all = false)
        case _                       => ())
    el("section", js.Array(cls(tw"flex flex-wrap items-center gap-2")), kinds.concat(js.Array(select, search)))

  private def option(value: String, label: String): Element =
    val chosen = state.trajectory.fold(value.isEmpty)(t => "" + t == value)
    val attrs = js.Array(attr("value", value))
    if chosen then attrs.push(attr("selected", ""))
    text("option", attrs, label)

  private def renderEntries(): Unit =
    val shown = data.entries.native.filter(e => state.shows(e))
    val rows = shown.native.slice(0, state.limit)
    val label = (id: Int) => data.trajectories.native.find(_.id == id).map(_.label).toOption
    val span = Timeline(rows)
    val more: Child =
      if shown.length > rows.length then
        text("button", js.Array(cls(tw"ml-2 text-cyan-300 hover:underline"), onClick(update(s => s.copy(limit = s.limit + 1500), all = false))),
          "show " + math.min(1500, shown.length - rows.length) + " more")
      else ""
    val cols = js.Array(tw"w-20", tw"w-24", tw"w-56", tw"w-20", tw"w-28", tw"w-44", tw"w-40", "")
    val heads = js.Array("at", "kind", "what", "took", "tokens in/out", "timeline", "trajectory", "summary")
    replace(entries, js.Array(
      el("div", js.Array(cls(tw"mb-1 text-xs text-slate-400")),
        js.Array(Format.count(shown.length) + " of " + Format.count(data.entries.length) + " entries", more)),
      el("table", js.Array(cls(tw"w-full table-fixed")), js.Array(
        el("colgroup", children = cols.native.map(w => el("col", js.Array(cls(w))): Child)),
        el("thead", children = js.Array(el("tr", js.Array(cls(tw"text-left text-xs text-slate-400")),
          heads.native.map(h => text("th", js.Array(cls(tw"px-1")), h): Child)))),
        el("tbody", children = rows.native.flatMap(e => Rows(e, label(e.trajectory), span, state.open.native.includes(e.i), toggle)))))))

  private def toggle(i: Int, opened: Boolean): Unit =
    state = state.copy(open = if opened then state.open.concat(js.Array(i)) else state.open.native.filter(_ != i))
    if opened then dom.window.history.replaceState(null, "", "#e" + i)

object FilePage:

  /** What's shown: the kinds, the trajectory, the search, the rows opened, how many rows. */
  final case class State(kinds: js.Array[String], trajectory: Option[Int], text: String, open: js.Array[Int], limit: Int):
    def shows(e: Entry): Boolean =
      kinds.native.includes(e.kind) && trajectory.forall(_ == e.trajectory) &&
        (text.isEmpty || (e.title + " " + e.summary).toLowerCase.contains(text))
