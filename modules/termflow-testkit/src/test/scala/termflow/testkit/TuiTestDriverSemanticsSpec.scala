package termflow.testkit

import org.scalatest.funsuite.AnyFunSuite
import termflow.tui.*
import termflow.tui.TuiPrelude.*
import termflow.tui.widgets.*

class TuiTestDriverSemanticsSpec extends AnyFunSuite:

  given Theme = Theme.dark

  /** An app that always shows `root`. */
  private def driver(root: RootNode): TuiTestDriver[Unit, Unit] =
    val app = new TuiApp[Unit, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Unit, Unit]                           = Tui(())
      override def update(model: Unit, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Unit, Unit] = Tui(model)
      override def view(model: Unit): RootNode                                            = root
      override def toMsg(input: PromptLine): Result[Unit]                                 = Right(())
    val d = TuiTestDriver(app, 40, 12)
    d.init()
    d

  private val base = Layout.column(gap = 0)(Button("Save", focused = true), Button("Help"), Button("Help"))
  private val page = base.toBudgetedRootNode(40, 12)

  test("find returns the one match, findAll every element of a role"):
    val d = driver(page)
    assert(d.find(Role.Button, "Save").focused)
    assert(d.findAll(Role.Button).map(_.label) == List("Save", "Help", "Help"))
    assert(d.findAll(Role.Dialog).isEmpty)

  test("find without a match lists what is available"):
    val error = intercept[AssertionError](driver(page).find(Role.Button, "Quit"))
    assert(
      error.getMessage ==
        """No elements match Button "Quit". Available:
          |  Button "Save"
          |  Button "Help"
          |  Button "Help"""".stripMargin
    )

  test("find with several matches says how many"):
    val error = intercept[AssertionError](driver(page).find(Role.Button, "Help"))
    assert(error.getMessage.startsWith("""2 elements match Button "Help". Available:"""))

  test("find on a view without semantics says so"):
    val error = intercept[AssertionError](driver(RootNode(40, 12, Nil, None)).find(Role.Button, "Save"))
    assert(error.getMessage.endsWith("Available: none"))

  test("focused is the innermost focused element, or None"):
    val inside = page.copy(overlays = List(Dialogs.confirm("Sure?")))
    assert(driver(inside).focused.map(_.label).contains("No"))
    val noButton = page.copy(overlays = List(Dialogs.waiting("Busy", "Loading", tick = 0L)))
    assert(driver(noButton).focused.map(_.label).contains("Busy"))
    assert(driver(RootNode(40, 12, List(Button("Save")), None)).focused.isEmpty)

  test("an open modal dialog hides the page behind it from every query"):
    val d = driver(page.copy(overlays = List(Dialogs.message("Note", Nil, List(Dialogs.Choice("OK", true))))))
    assert(d.semantics.map(_.role) == List(Role.Dialog))
    assert(d.findAll(Role.Button).map(_.label) == List("OK"))
    intercept[AssertionError](d.find(Role.Button, "Save"))
