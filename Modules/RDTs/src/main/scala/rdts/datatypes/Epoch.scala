package rdts.datatypes

import rdts.base.{Bottom, Decompose, Lattice}
import rdts.time.Time

case class Epoch[E](counter: Time, value: E) {

  type Delta = Epoch[E]

  def read: E = value

  def write(value: E): Delta = copy(value = value)

  def epocheWrite(value: E): Delta = Epoch(counter + 1, value)

  def map(f: E => E): Delta = write(f(value))
}

object Epoch {

  def empty[E: Bottom]: Epoch[E] = Epoch(0, Bottom[E].empty)

  given bottom[E: Bottom]: Bottom[Epoch[E]] with
      override def empty: Epoch[E] = Epoch.empty

  given decomposeInstance[E: Decompose]: Decompose[Epoch[E]] =
      case Epoch(c, v) => Decompose.decompose(v).map(Epoch(c, _))

  /** The larger epoch wins, values of the same epoch are merged. */
  given latticeInstance[E: Lattice as E]: Lattice[Epoch[E]] = new Lattice[Epoch[E]] {
    override def merge(left: Epoch[E], right: Epoch[E]): Epoch[E] =
      if left.counter < right.counter then right
      else if left.counter > right.counter then left
      else Epoch(left.counter, E.merge(left.value, right.value))

    override def subsumption(left: Epoch[E], right: Epoch[E]): Boolean =
      if left.counter == right.counter then E.subsumption(left.value, right.value)
      else left.counter < right.counter
  }
}
