package ex2026calendar.model

abstract class CalendarModelFactory {
  def createAsRootOfTrust: CalendarModel

  def createByJoining(invite: String): CalendarModel

  def createAsRootOfTrustWithExampleData: CalendarModel = {
    val model = createAsRootOfTrust

    model.changeName("University Calendar")
    model.addEvent("Lecture", "9:00", "11:40", "Audimax")

    model
  }
}
