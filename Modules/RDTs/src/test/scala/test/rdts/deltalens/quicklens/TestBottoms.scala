package test.rdts.deltalens.quicklens

import rdts.base.Bottom

import scala.reflect.ClassTag

// Bottom instances for the test data. Top-level givens in this package are visible to all tests without import.
// They take precedence over instances in companion objects.

given Bottom[String]  = Bottom.provide("")
given Bottom[Int]     = Bottom.provide(0)
given Bottom[Double]  = Bottom.provide(0.0)
given Bottom[Boolean] = Bottom.provide(false)

given listBottom[A]: Bottom[List[A]]             = Bottom.provide(Nil)
given seqBottom[A]: Bottom[Seq[A]]               = Bottom.provide(Nil)
given indexedSeqBottom[A]: Bottom[IndexedSeq[A]] = Bottom.provide(IndexedSeq.empty)
given arrayBottom[A: ClassTag]: Bottom[Array[A]]  = Bottom.provide(Array.empty[A])

given eitherBottom[L: Bottom, R]: Bottom[Either[L, R]] = Bottom.provide(Left(Bottom.empty[L]))

given tuple2Bottom[A: Bottom, B: Bottom]: Bottom[(A, B)]                       = Bottom.derived
given tuple4Bottom[A: Bottom, B: Bottom, C: Bottom, D: Bottom]: Bottom[(A, B, C, D)] = Bottom.derived
