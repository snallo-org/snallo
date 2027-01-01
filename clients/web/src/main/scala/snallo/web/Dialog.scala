package snallo.web

import com.raquo.laminar.api.L.*
import org.scalajs.dom

/** A box in front of the page. */
object Dialog:
  def apply(title: Signal[String], close: () => Unit, content: Modifier[HtmlElement]*): HtmlElement =
    div(
      cls := "notice",
      // Safari otherwise scrolls what is behind the box. Two fingers are for zooming.
      eventProp[dom.TouchEvent]("touchmove") --> (e => if e.touches.length == 1 && !isInScrollable(e.target) then e.preventDefault()),
      div(
        cls := "box",
        role := "dialog",
        htmlAttr("aria-modal", com.raquo.laminar.codecs.StringAsIsCodec) := "true",
        aria.label <-- title,
        tabIndex := -1,
        content,
        onMountCallback(_.thisNode.ref.focus()),
      ),
      // From the whole page, since the focus is lost when what had it is removed. Only the box in front is closed.
      inContext: box =>
        documentEvents(_.onKeyDown).filter(e => e.key == "Escape" && isInFront(box.ref)) --> (_ => close()),
    )

  /** If something in the box, or the box itself, is higher than what is shown of it. */
  private def isInScrollable(touched: dom.EventTarget): Boolean = touched match
    case e: dom.Element if !e.matches(".notice") => canScroll(e) || isInScrollable(e.parentNode)
    case _                                       => false

  private def canScroll(element: dom.Element): Boolean =
    element.scrollHeight > element.clientHeight && Set("auto", "scroll")(dom.window.getComputedStyle(element).overflowY)

  private def isInFront(box: dom.Element): Boolean = dom.document.querySelectorAll(".notice").lastOption.contains(box)
