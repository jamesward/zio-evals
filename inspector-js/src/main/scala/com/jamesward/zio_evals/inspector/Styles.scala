package com.jamesward.zio_evals.inspector

import com.jamesward.tailwind4s.tw

/** The classes that depend on what a row is: each checked when it compiles, and each in the inspector's stylesheet. */
object Styles:

  def kind(name: String): String = Kind.of(name) match
    case Some(Kind.Prompt)         => tw"bg-sky-700"
    case Some(Kind.Agent)          => tw"bg-fuchsia-700"
    case Some(Kind.System)         => tw"bg-slate-600"
    case Some(Kind.Exchange)       => tw"bg-indigo-700"
    case Some(Kind.ExchangeFailed) => tw"bg-rose-800"
    case Some(Kind.ToolCall)       => tw"bg-amber-700"
    case Some(Kind.ToolResult)     => tw"bg-amber-900"
    case Some(Kind.ToolFailed)     => tw"bg-red-700"
    case None                      => tw"bg-slate-500"

  def outcome(o: Option[String]): String = o match
    case Some("pass" | "passed") => tw"text-emerald-400"
    case Some("fail" | "failed") => tw"text-orange-400"
    case Some("error")           => tw"text-red-400"
    case _                       => tw"text-slate-400"

  val badge = tw"rounded px-1.5 text-xs text-white"
