package com.jamesward.zio_evals.inspector

import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobalScope

/**
 * JavaScript's own array methods and globals, typed. The script uses these rather than Scala's collections (whose
 * classes would be most of the linked script) or Scala's string and number parsing.
 */
object Js:

  @js.native
  trait ArrayMethods[A] extends js.Object:
    def map[B](f: js.Function1[A, B]): js.Array[B] = js.native
    def flatMap[B](f: js.Function1[A, js.Array[B]]): js.Array[B] = js.native
    def filter(f: js.Function1[A, Boolean]): js.Array[A] = js.native
    def forEach(f: js.Function1[A, Unit]): Unit = js.native
    def some(f: js.Function1[A, Boolean]): Boolean = js.native
    def find(f: js.Function1[A, Boolean]): js.UndefOr[A] = js.native
    def includes(a: A): Boolean = js.native
    def slice(start: Int, end: Int): js.Array[A] = js.native
    def concat(as: js.Array[A]): js.Array[A] = js.native
    def reduce(f: js.Function2[A, A, A]): A = js.native

  @js.native
  trait NodeListMethods extends js.Object:
    def forEach(f: js.Function1[org.scalajs.dom.Element, Unit]): Unit = js.native

  // a JavaScript array is its own methods' receiver: the view costs nothing at runtime
  extension [A](as: js.Array[A]) inline def native: ArrayMethods[A] = as.asInstanceOf[ArrayMethods[A]]
  extension (nodes: org.scalajs.dom.NodeList[org.scalajs.dom.Element])
    inline def native: NodeListMethods = nodes.asInstanceOf[NodeListMethods]

  @js.native
  @JSGlobalScope
  object Globals extends js.Object:
    def parseInt(s: String, radix: Int): Double = js.native
    def isNaN(d: Double): Boolean = js.native

  /** `s` as a whole non-negative number, if it is one. */
  def int(s: String): js.UndefOr[Int] =
    val n = Globals.parseInt(s, 10)
    if Globals.isNaN(n) || ("" + n) != s then js.undefined else n.toInt
