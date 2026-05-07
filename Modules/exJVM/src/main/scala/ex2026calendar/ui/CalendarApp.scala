package ex2026calendar.ui

import lofi_acl.calendar.{Calendar, CalendarReplica, Role, Uid}
import rdts.base.LocalUid
import scalafx.application.{JFXApp3, Platform}
import scalafx.geometry.Insets
import scalafx.scene.Scene
import scalafx.scene.control.{Button, Label, ListView, TextField}
import scalafx.scene.layout.{BorderPane, GridPane, HBox, VBox}
import scalafx.stage.Stage
import java.time.{Instant, LocalDate, LocalDateTime, ZoneId}
import scala.concurrent.ExecutionContext.global

object CalendarApp extends JFXApp3 {
  override def start(): Unit = {
    // Create a replica with empty calendar
    val replica = new CalendarReplica(Calendar.empty)
    // Set local user Uid (we generate one)
    implicit val localUid: LocalUid = LocalUid.gen()
    // Give local user Owner role
    replica.grantRole(localUid.uid, Role.Owner)

    val stage = new JFXApp3.PrimaryStage {
      title = "Family Calendar"
      scene = new CalendarScene(replica)
      resizable = true
    }
    stage.show()
  }
}

class CalendarScene(replica: CalendarReplica)(implicit uid: LocalUid) extends Scene {
  private val nameField = new TextField {
    text = replica.nameProp.value
    onAction = _ => replica.changeName(text.value)
  }

  private val eventList = new ListView[String]()
  eventList.items = replica.eventIds
  eventList.cellFactory = (_, _) => new EventListCell(replica)

  private val addButton = new Button("Add Event")
  addButton.onAction = _ => showEventEditor(None)

  private val syncButton = new Button("Sync with Peer")
  syncButton.onAction = _ => {
    // In a real app you would get another replica via network.
    // Here we create a second replica and merge.
    val otherReplica = new CalendarReplica(Calendar.empty)
    otherReplica.receive(replica)   // push our changes to other
    replica.receive(otherReplica)   // pull back (should be no conflict)
    // After sync, refresh UI (replica already updated)
  }

  private val layout = new BorderPane() {
    top = new HBox(nameField, syncButton)
    center = eventList
    bottom = addButton
  }
  content = layout

  private def showEventEditor(eventIdOpt: Option[String]): Unit = {
    // Simple dialog: fields for title, start, end, etc.
    val dialog = new Stage()
    val titleField = new TextField()
    val startPicker = new DatePicker()
    val startTime = new TextField("00:00")
    val endPicker = new DatePicker()
    val endTime = new TextField("01:00")
    val locationField = new TextField()
    val notesField = new TextArea()

    val saveButton = new Button("Save")
    saveButton.onAction = _ => {
      val start = LocalDateTime.of(startPicker.value.getValue, java.time.LocalTime.parse(startTime.text.value))
        .atZone(ZoneId.systemDefault()).toInstant
      val end = LocalDateTime.of(endPicker.value.getValue, java.time.LocalTime.parse(endTime.text.value))
        .atZone(ZoneId.systemDefault()).toInstant
      val title = titleField.text.value
      val location = if locationField.text.value.isEmpty then None else Some(locationField.text.value)
      val notes = if notesField.text.value.isEmpty then None else Some(notesField.text.value)
      val eventId = eventIdOpt.getOrElse(java.util.UUID.randomUUID.toString)
      replica.addEvent(eventId, title, start, end, location, Set.empty, None, notes)
      dialog.close()
    }
    dialog.scene = new Scene(new VBox(titleField, startPicker, startTime, endPicker, endTime, locationField, notesField, saveButton))
    dialog.showAndWait()
  }
}

class EventListCell(replica: CalendarReplica) extends ListCell[String] {
  override def updateItem(eventId: String, empty: Boolean): Unit = {
    super.updateItem(eventId, empty)
    if empty || eventId == null then setGraphic(null)
    else {
      val props = replica.getEventProperties(eventId) // need to add this method
      val title = props._1
      val deleteButton = new Button("Delete")
      deleteButton.onAction = _ => replica.deleteEvent(eventId)
      setGraphic(new HBox(new Label(title), deleteButton))
    }
  }
}
