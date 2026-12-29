package snallo.web

import com.raquo.laminar.api.L.*
import org.scalajs.dom

/** A box in front of the page. */
object Dialog:
  def apply(title: Signal[String], close: () => Unit, content: Modifier[HtmlElement]*): HtmlElement =
    div(
      cls := "notice",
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

  private def isInFront(box: dom.Element): Boolean = dom.document.querySelectorAll(".notice").lastOption.contains(box)
