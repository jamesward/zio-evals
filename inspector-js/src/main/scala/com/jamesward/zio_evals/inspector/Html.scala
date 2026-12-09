package com.jamesward.zio_evals.inspector

import com.jamesward.zio_evals.inspector.Js.native
import org.scalajs.dom
import org.scalajs.dom.{Element, Node}

import scala.scalajs.js

/**
 * Elements built from Scala: `el("td", js.Array(cls(tw"px-1"), title("…")), js.Array("text", child))`. Text is text
 * nodes, never HTML, so what a trajectory holds can't become markup. `js.Array(…)` links to a JavaScript array
 * literal; a Scala `…*` would bring Scala's collections into the script.
 */
object Html:

  /** What an element gets: an attribute, its class, or a listener. */
  enum Attr:
    case Plain(name: String, value: String)
    case Class(value: String)
    case On(event: String, handler: dom.Event => Unit)

  /** An element's content: a node or text. */
  type Child = Node | String

  def cls(a: String, b: String = "", c: String = ""): Attr =
    Attr.Class(js.Array(a, b, c).native.filter(s => !s.isEmpty).join(" "))
  def attr(name: String, value: String): Attr = Attr.Plain(name, value)
  def title(value: String): Attr = Attr.Plain("title", value)
  def onClick(handler: => Unit): Attr = Attr.On("click", _ => handler)

  private val none = js.Array[Attr]()

  def el(tag: String, attrs: js.Array[Attr] = none, children: js.Array[Child] = js.Array()): Element =
    val e = dom.document.createElement(tag)
    attrs.native.forEach:
      case Attr.Plain(n, v) => e.setAttribute(n, v)
      case Attr.Class(v)    => e.setAttribute("class", v)
      case Attr.On(ev, h)   => e.addEventListener(ev, h)
    append(e, children)
    e

  /** `el` with text alone. */
  def text(tag: String, attrs: js.Array[Attr], s: String): Element = el(tag, attrs, js.Array(s))

  def append(e: Element, children: js.Array[Child]): Unit =
    children.native.forEach:
      case n: Node   => e.appendChild(n)
      case s: String => e.appendChild(dom.document.createTextNode(s))

  def replace(e: Element, children: js.Array[Child]): Unit =
    e.textContent = ""
    append(e, children)
