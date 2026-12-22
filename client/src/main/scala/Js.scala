import org.scalajs.dom

import scala.scalajs.js

/**
 * The DOM's own iteration, typed. The script uses it rather than Scala's collections, whose classes would be most of
 * the linked script.
 */
object Js:

  @js.native
  trait NodeListMethods extends js.Object:
    def forEach(f: js.Function1[dom.Element, Unit]): Unit = js.native

  /** Each element the page has for `selector`. */
  def each(selector: String)(f: dom.Element => Unit): Unit =
    // a NodeList is its own methods' receiver: the view costs nothing at runtime
    dom.document.querySelectorAll(selector).asInstanceOf[NodeListMethods].forEach(e => f(e))
