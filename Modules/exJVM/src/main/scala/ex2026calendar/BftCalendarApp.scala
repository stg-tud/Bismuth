package ex2026calendar

import crypto.channels.IdentityFactory
import lofi_acl.calendar.model.{CalendarModel, CalendarModelFactory}
import lofi_acl.sync.bft.{BftAclOpGraph, BftInvitation, ReplicaWithBftAcl}
import scalafx.application.{JFXApp3, Platform}
import crypto.channels.PrivateIdentity
import lofi_acl.sync.bft.SerializedAclOp
import lofi_acl.calendar.Calendar.given

object BftCalendarApp extends JFXApp3 {
  override def start(): Unit = {
    Platform.implicitExit = true
    stage = new JFXApp3.PrimaryStage {
      title = "Calendar"
      scene = new MainScene(BftCmFactory)
      resizable = true
    }
  }

  override def stopApp(): Unit = System.exit(0) // Workaround to ensure that Runtime shutdown hooks are executed

  private object BftCmFactory extends CalendarModelFactory {
    import lofi_acl.calendar.Calendar.given

    def createAsRootOfTrust: CalendarModel = {
      val identity = IdentityFactory.createNewIdentity
      val aclRoot  = BftAclOpGraph.createSelfSignedRoot(identity)
      val replicaProvider = (new ReplicaWithBftAcl[Calendar](_, _, _)).curried(identity)(aclRoot)
      CalendarModel(identity, replicaProvider)
    }

    override def createByJoining(invitationString: String): CalendarModel = {
      val invitation = BftInvitation.decode(invitationString)
      val identity   = IdentityFactory.fromIdentityKey(invitation.identityKey)
      val replicaProvider = cal=>
        new ReplicaWithBftAcl[Calendar](identity, invitation.aclRootOp, cal)
      val calendarModel = CalendarModel(identity, replicaProvider)
      calendarModel.addConnection(invitation.inviter, invitation.joinAddress)
      calendarModel
    }
  }
}
