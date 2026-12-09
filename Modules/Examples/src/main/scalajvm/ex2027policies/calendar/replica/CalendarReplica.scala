package ex2027policies.calendar.replica

import channels.crypto.PrivateIdentity
import rdts.base.{Lattice, ReplicaId, Uid}
import rdts.syntax.{DeltaBuffer, DeltaBufferContainer}

class Replica[A](init: A, val identity: PrivateIdentity) {
  require(identity != null, "A replica requires a crypto identity")
  val replicaId: ReplicaId             = ReplicaId(Uid(identity.getPublic.id))
  val buffer: DeltaBufferContainer[A] = DeltaBuffer(init).mutable

  def mod(f: ReplicaId ?=> A => A)(using Lattice[A]): this.type = {
    buffer.mod(f(using replicaId))
    this
  }

  def receive(other: Replica[A])(using Lattice[A]): this.type = {
    buffer.applyDelta(other.buffer.result.state)
    this
  }

  def show[B](select: A => B = Predef.identity): Unit = {
    print(s"$replicaId: ")
    pprint.pprintln(select(buffer.result.state))
  }

}

object Replica {
  def quiescence[A: Lattice](replicas: Replica[A]*): Unit =
    replicas.toList match
      case Seq() | Seq(_) => ()
      case Seq(a, rem*)   =>
        rem.foreach(a.receive)
        rem.foreach(r => r.receive(a))

}