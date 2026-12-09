package ex2027policies.calendar.model

abstract class CalendarModelFactory {
  def createAsRootOfTrust: CalendarModel

  def createByJoining(invite: String): CalendarModel

  def createAsRootOfTrustWithExampleData: CalendarModel = {
    val model = createAsRootOfTrust

    model.changeName("University Calendar")
    model.addAppointment("Lecture", "2026-10-17", "Audimax")

    model
  }
}
