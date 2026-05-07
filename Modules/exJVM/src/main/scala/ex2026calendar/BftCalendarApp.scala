//package ex2026calendar
//
////TODO: you dont need bft stuff
//
//import crypto.channels.IdentityFactory
//import ex2026calendar.model.{CalendarModel, CalendarModelFactory}
////import ex2026lofi_acl.sync.bft.{BftAclOpGraph, BftInvitation, ReplicaWithBftAcl}
//import scalafx.application.{JFXApp3, Platform}
//import crypto.channels.PrivateIdentity
////import ex2026lofi_acl.sync.bft.SerializedAclOp
////import ex2026lofi_acl.calendar.Calendar.given
//
////TODO: remove JFX;
//
//object BftCalendarApp extends JFXApp3 { //TODO: use def main instead to just output and see your "progress"
//  override def start(): Unit = {
//    Platform.implicitExit = true
//    stage = new JFXApp3.PrimaryStage {
//      title = "Calendar"
//      scene = new MainScene(BftCmFactory)
//      resizable = true
//    }
//  }
//  //TODO: use for debugging; put scala object and will print a nice representation
//  //pprint.pprintln()
//
//  override def stopApp(): Unit = System.exit(0) // Workaround to ensure that Runtime shutdown hooks are executed
//
//  private object BftCmFactory extends CalendarModelFactory {
//    import ex2026calendar.Calendar.given
//
////    def createAsRootOfTrust: CalendarModel = {
////      val identity = IdentityFactory.createNewIdentity
////      val aclRoot  = BftAclOpGraph.createSelfSignedRoot(identity)
////      val replicaProvider = (new ReplicaWithBftAcl[Calendar](_, _, _)).curried(identity)(aclRoot)
////      CalendarModel(identity, replicaProvider)
////    }
////
////    override def createByJoining(invitationString: String): CalendarModel = {
////      val invitation = BftInvitation.decode(invitationString)
////      val identity   = IdentityFactory.fromIdentityKey(invitation.identityKey)
////      val replicaProvider = cal=>
////        new ReplicaWithBftAcl[Calendar](identity, invitation.aclRootOp, cal)
////      val calendarModel = CalendarModel(identity, replicaProvider)
////      calendarModel.addConnection(invitation.inviter, invitation.joinAddress)
////      calendarModel
////    }
//  }
//}

package ex2026calendar

import crypto.channels.IdentityFactory
import ex2026calendar.model.{CalendarModel, CalendarModelFactory}
import pprint.*

// This application now runs as a console app for debugging.
// It no longer uses JavaFX or BFT-related classes.
object BftCalendarApp {

  def main(args: Array[String]): Unit = {
    println("=== Calendar App (debug mode, no GUI / no BFT) ===\n")

    // Example: create a new identity and print its representation
    val identity = IdentityFactory.createNewIdentity
    println("Created identity:")
    pprintln(identity)

    // Optional: you can instantiate a simple calendar model here.
    // For now, just print a progress marker.
    println("\nProgress: Calendar model not yet implemented (BFT removed).")
    println("Ready for further debugging.")
  }

  // Dummy factory to satisfy any remaining references, but not actually used.
  // You can delete this object if nothing depends on it.
  private object BftCmFactory extends CalendarModelFactory {
    override def createAsRootOfTrust: CalendarModel =
      throw new UnsupportedOperationException("BFT removed")

    override def createByJoining(invitationString: String): CalendarModel =
      throw new UnsupportedOperationException("BFT removed")
  }
}
