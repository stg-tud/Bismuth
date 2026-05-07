package ex2026calendar

import javafx.stage.Stage
import lofi_acl.calendar.model.{CalendarModel, CalendarModelFactory}
import lofi_acl.calendar.view.CalendarView
import lofi_acl.calendar.viewmodel.CalendarViewModel
import scalafx.application.Platform
import scalafx.beans.property.BooleanProperty
import scalafx.geometry.Pos
import scalafx.scene.{Group, Scene}
import scalafx.scene.control.{Button, TextField}
import scalafx.scene.layout.{BorderPane, HBox, Priority, VBox}

import scala.concurrent.ExecutionContext.global

class MainScene(calendarModelFactory: CalendarModelFactory) extends Scene {
  var cm: CalendarModel = null
  val group: Group = Group()

  val documentIsOpen: BooleanProperty = new BooleanProperty()
  documentIsOpen.value = false

  private val createNewDocumentButton: Button = new Button("Create New Calendar Document")
  createNewDocumentButton.alignment = Pos.Center
  createNewDocumentButton.onAction() = _ => createNewDocumentButtonPressed()
  createNewDocumentButton.disable <== documentIsOpen

  private val invitationTextField = new TextField {
    promptText = "paste invitation here"
  }
  invitationTextField.disable <== documentIsOpen

  private val joinDocumentButton: Button = new Button("Join")
  joinDocumentButton.alignment = Pos.Center
  joinDocumentButton.onAction() = _ => joinDocumentButtonPressed()
  joinDocumentButton.disable <== documentIsOpen || invitationTextField.text.isEmpty

  val rootPane = new BorderPane()
  rootPane.center = VBox(
    createNewDocumentButton,
    HBox(
      invitationTextField,
      joinDocumentButton
    )
  )
  group.children.append(rootPane)
  content = group

  private def createNewDocumentButtonPressed(): Unit = {
    documentIsOpen.value = true
    global.execute { () =>
      init(calendarModelFactory.createAsRootOfTrustWithExampleData)
    }
  }


  private def joinDocumentButtonPressed(): Unit = {
    documentIsOpen.value = true
    val inviteString = invitationTextField.getText
    global.execute { () =>
      init(calendarModelFactory.createByJoining(inviteString))
    }
  }

  private def init(calendarModel: CalendarModel): Unit = {
    this.cm = calendarModel
    Platform.runLater {
      val calendarViewModel = CalendarViewModel(calendarModel)
      group.children.replaceAll(
        rootPane,
        new HBox {
          children = CalendarView(calendarViewModel)
          hgrow = Priority.Always
        }
      )
      val stage = window.get().asInstanceOf[Stage]
      stage.sizeToScene()
      stage.setTitle(s"Calendarner - replica ${calendarModel.publicId.id.take(10)}")
    }
  }
}
