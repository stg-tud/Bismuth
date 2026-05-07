package ex2026calendar.viewmodel

import scalafx.collections.transformation.SortedBuffer
import scalafx.scene.layout.GridPane
import ex2026calendar.model.CalendarModel
import ex2026calendar.view
//import ex2026calendar.view.InvitationDialogScene
import scalafx.application.Platform
import scalafx.scene.control.TextField
import scalafx.stage.Stage

import scala.concurrent.ExecutionContext.global

class CalendarViewModel(model: CalendarModel) extends GridPane {
  val eventIds: SortedBuffer[String] = SortedBuffer(model.eventIdList, Ordering.String)

  val nameTextField: TextField = TextField()

  nameTextField.text = model.name.get()
  model.name.onChange((_, _, _) =>
    if !nameTextField.isFocused then
      nameTextField.text = model.state.name.read
  )
  nameTextField.text.onChange((op, oldVal, newVal) =>
    if !nameTextField.isFocused then
      model.changeName(newVal))
  nameTextField.focused.onChange((op, wasFocused, isNowFocused) =>
    if !isNowFocused then
      nameTextField.text = model.name.get())

//  def createInviteButtonPressed(): Unit = {
//    global.execute { () =>
//      val invitation = model.createInvitation
//      Platform.runLater { () =>
//        val scene = InvitationDialogScene(invitation, model)
//        val stage = new Stage()
//        stage.setTitle("Create Invite or Delegate Permissions")
//        stage.scene = scene
//        stage.show()
//      }
//    }
//  }
}
