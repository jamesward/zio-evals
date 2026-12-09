package com.jamesward.zio_evals.inspector

import scala.scalajs.js

// The inspector's API as the page reads it: the JSON of `TrajectoryIndex`'s `Summary` and `Detail` (an absent
// value is left out, so it's `js.UndefOr`).

/** A row's kind, as `TrajectoryIndex.Kind` names it. */
enum Kind derives CanEqual:
  case Prompt, System, Agent, Exchange, ExchangeFailed, ToolCall, ToolResult, ToolFailed

object Kind:
  /** The kinds the filters offer, in this order. */
  val all: scala.scalajs.js.Array[Kind] = scala.scalajs.js.Array(Prompt, System, Agent, Exchange, ExchangeFailed, ToolCall, ToolResult, ToolFailed)

  def of(name: String): Option[Kind] = name match
    case "Prompt"         => Some(Prompt)
    case "System"         => Some(System)
    case "Agent"          => Some(Agent)
    case "Exchange"       => Some(Exchange)
    case "ExchangeFailed" => Some(ExchangeFailed)
    case "ToolCall"       => Some(ToolCall)
    case "ToolResult"     => Some(ToolResult)
    case "ToolFailed"     => Some(ToolFailed)
    case _                => None

@js.native
trait Entry extends js.Object:
  val i: Int = js.native
  val trajectory: Int = js.native
  val step: Int = js.native
  val kind: String = js.native
  val title: String = js.native
  val start: js.UndefOr[Double] = js.native
  val ms: js.UndefOr[Double] = js.native
  val inputTokens: js.UndefOr[Double] = js.native
  val outputTokens: js.UndefOr[Double] = js.native
  val summary: String = js.native

@js.native
trait Part extends js.Object:
  val label: String = js.native
  val json: js.UndefOr[js.Any] = js.native
  val text: js.UndefOr[String] = js.native

@js.native
trait Detail extends js.Object:
  val entry: Entry = js.native
  val parts: js.Array[Part] = js.native

@js.native
trait TrajectorySummary extends js.Object:
  val id: Int = js.native
  val label: String = js.native
  val parent: js.UndefOr[Int] = js.native
  val agent: String = js.native
  val model: js.UndefOr[String] = js.native
  val prompt: String = js.native
  val outcome: js.UndefOr[String] = js.native
  val rationale: js.UndefOr[String] = js.native
  val wallMs: js.UndefOr[Double] = js.native
  val steps: Int = js.native
  val toolCalls: Int = js.native
  val failedCalls: Int = js.native
  val llmCalls: Int = js.native
  val inputTokens: js.UndefOr[Double] = js.native
  val outputTokens: js.UndefOr[Double] = js.native
  val cachedTokens: js.UndefOr[Double] = js.native
  val costUsd: js.UndefOr[Double] = js.native

@js.native
trait Total extends js.Object:
  val kind: String = js.native
  val count: Int = js.native
  val ms: Double = js.native
  val inputTokens: Double = js.native
  val outputTokens: Double = js.native

@js.native
trait Summary extends js.Object:
  val trajectories: js.Array[TrajectorySummary] = js.native
  val entries: js.Array[Entry] = js.native
  val totals: js.Array[Total] = js.native
  val problems: js.Array[String] = js.native
