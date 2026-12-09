package com.jamesward.zio_evals.inspector

import scala.scalajs.js
import scala.scalajs.js.JSNumberOps.*
import scala.scalajs.js.annotation.JSGlobal

/**
 * How the page writes durations, tokens, cost and times (in the browser's time zone), with JavaScript's own number
 * and date formatting: Scala's `f"…"` would bring Java's `Formatter` into the script, and `Long` its emulation.
 */
object Format:

  def ms(n: js.UndefOr[Double]): String =
    n.fold("")(v => if v < 1000 then v.toFixed(0) + " ms" else (v / 1000).toFixed(1) + " s")

  def tok(n: js.UndefOr[Double]): String =
    n.filter(_ != 0).fold("")(v => if v >= 10000 then (v / 1000).toFixed(1) + "k" else v.toFixed(0))

  def tokens(in: js.UndefOr[Double], out: js.UndefOr[Double]): String =
    if tok(in).isEmpty && tok(out).isEmpty then "–" else orZero(tok(in)) + " / " + orZero(tok(out))

  private def orZero(s: String) = if s.isEmpty then "0" else s

  def usd(n: js.UndefOr[Double]): String = n.fold("")(v => "$" + v.toFixed(4))

  /** Seconds since the shown rows' first: `+6.74s`. */
  def offset(ms: Double): String = "+" + (ms / 1000).toFixed(2) + "s"

  /** A count with the browser's digit grouping: `1,500`. */
  def count(n: Int): String = new NumberFormat().format(n)

  private def pad(n: Double, width: Int) =
    val s = n.toFixed(0)
    if s.length >= width then s else "000".substring(0, width - s.length) + s

  /** A clock with milliseconds: `08:50:30.733`. */
  def clock(t: js.UndefOr[Double]): String =
    t.fold(""): v =>
      val d = new js.Date(v)
      pad(d.getHours(), 2) + ":" + pad(d.getMinutes(), 2) + ":" + pad(d.getSeconds(), 2) + "." + pad(d.getMilliseconds(), 3)

  /** A date and time with the zone's name: `12/08/2026, 08:50:30.733 MST` (`millis`), `12/08/2026, 08:50:30 MST`. */
  def dateTime(t: Double, millis: Boolean = true): String =
    new DateTimeFormat(js.undefined, DateTimeOptions(if millis then 3 else js.undefined)).format(new js.Date(t))

  // JavaScript's classes and object literals of typed traits: Scala.js's `new` is how they're made
  @js.native
  @JSGlobal("Intl.NumberFormat")
  class NumberFormat() extends js.Object:
    def format(n: Double): String = js.native

  @js.native
  @JSGlobal("Intl.DateTimeFormat")
  class DateTimeFormat(locales: js.UndefOr[String], options: DateTimeOptions) extends js.Object:
    def format(d: js.Date): String = js.native

  trait DateTimeOptions extends js.Object:
    val year: String
    val month: String
    val day: String
    val hour: String
    val minute: String
    val second: String
    val hour12: Boolean
    val timeZoneName: String
    val fractionalSecondDigits: js.UndefOr[Int]

  object DateTimeOptions:
    def apply(fraction: js.UndefOr[Int]): DateTimeOptions = new DateTimeOptions:
      val year = "numeric"
      val month = "2-digit"
      val day = "2-digit"
      val hour = "2-digit"
      val minute = "2-digit"
      val second = "2-digit"
      val hour12 = false
      val timeZoneName = "short"
      val fractionalSecondDigits = fraction
