import Js.each
import com.jamesward.tailwind4s.tw
import org.scalajs.dom

import scala.scalajs.js

/**
 * The pages' script: the listeners for what `UI` marks. Tabs (`data-tab-group`), copy buttons (`data-copy`), the
 * version selects of SkillsJars (`data-artifact-id`), and the deploy forms (`form[action="/deploy"]`).
 */
object SkillsJars:

  def main(args: Array[String]): Unit =
    each("[data-tab-group][data-tab]")(tab => tab.addEventListener("click", (_: dom.Event) => select(tab)))
    each("[data-copy]")(button => button.addEventListener("click", (_: dom.Event) => copy(button)))
    each("select[data-artifact-id]")(sel => sel.addEventListener("change", (_: dom.Event) => showVersion(sel)))
    each("form[action=\"/deploy\"]")(deploying)

  /** Selects `tab`: it gets the selected tab's classes, and its panel is the one shown. */
  private def select(tab: dom.Element): Unit =
    val group = tab.getAttribute("data-tab-group")
    val id = tab.getAttribute("data-tab")
    Option(dom.document.querySelector("[data-tab-group=\"" + group + "\"][aria-selected=\"true\"]"))
      .filter(selected => !selected.isSameNode(tab))
      .foreach: selected =>
        val selectedClass = selected.getAttribute("class")
        selected.setAttribute("class", tab.getAttribute("class"))
        selected.setAttribute("aria-selected", "false")
        tab.setAttribute("class", selectedClass)
        tab.setAttribute("aria-selected", "true")
    each("[data-panel-group=\"" + group + "\"]"): panel =>
      panel.classList.toggle(tw"hidden", panel.getAttribute("data-panel") != id)

  /** Copies the text of the button's `data-copy` element, and says so on the button for 2 s. */
  private def copy(button: dom.Element): Unit =
    Option(dom.document.getElementById(button.getAttribute("data-copy"))).foreach: el =>
      dom.window.navigator.clipboard.writeText(el.textContent).`then`[Unit]: _ =>
        val label = button.textContent
        button.textContent = "Copied!"
        dom.window.setTimeout(() => button.textContent = label, 2000)
        ()

  /** Shows the SkillsJar's snippet (`snippet-<artifactId>`) for the selected version. */
  private def showVersion(sel: dom.Element): Unit =
    val artifactId = sel.getAttribute("data-artifact-id")
    Option(dom.document.getElementById("snippet-" + artifactId)).foreach: el =>
      el.textContent = Snippet.text(
        sel.getAttribute("data-build-tool"),
        sel.getAttribute("data-group-id"),
        artifactId,
        sel.asInstanceOf[dom.HTMLSelectElement].value,
      )

  /**
   * A deploy form's button is disabled and says "Deploying..." once it's submitted, and is enabled with its own label
   * again when the page comes back from the browser's back/forward cache.
   */
  private def deploying(form: dom.Element): Unit =
    Option(form.querySelector("button[type=submit]")).map(_.asInstanceOf[dom.HTMLButtonElement]).foreach: button =>
      val label = button.textContent
      form.addEventListener("submit", (_: dom.Event) =>
        button.disabled = true
        button.textContent = "Deploying..."
      )
      dom.window.addEventListener("pageshow", (e: dom.PageTransitionEvent) =>
        if e.persisted then
          button.disabled = false
          button.textContent = label
      )
