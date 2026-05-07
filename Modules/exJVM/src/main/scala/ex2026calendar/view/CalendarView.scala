package ex2026calendar.view

import ex2026calendar.viewmodel.CalendarViewModel
import scalafx.scene.control.Button
import scalafx.scene.layout.{GridPane, Region}

class CalendarView(viewModel: CalendarViewModel) extends GridPane {
  delegate.setMaxSize(Region.UseComputedSize, Region.UseComputedSize)

//  private val shareButton = Button()
//  shareButton.text = "Share"
//  shareButton.onAction() = _ => viewModel.createInviteButtonPressed()



}
