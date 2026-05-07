package ex2026calendar.replica

import rdts.base.{Lattice, LocalUid}
import rdts.syntax.{DeltaBuffer, DeltaBufferContainer}

class Replica[A](init: A) {
  val replicaId: LocalUid             = LocalUid.gen()
  val buffer: DeltaBufferContainer[A] = DeltaBuffer(init).mutable

  def mod(f: LocalUid ?=> A => A)(using Lattice[A]): this.type = {
    buffer.mod(f(using replicaId))
    this
  }

  def receive(other: Replica[A])(using Lattice[A]): this.type = {
    buffer.applyDelta(other.buffer.result.state)
    this
  }

  def show[B](select: A => B = identity): Unit = {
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