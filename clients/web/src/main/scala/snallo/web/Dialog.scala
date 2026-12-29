package snallo.web

import com.raquo.laminar.api.L.*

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
      onKeyDown.filter(_.key == "Escape") --> (_ => close()),
    )
