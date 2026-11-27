package test.rdts.bespoke

import org.scalacheck.Prop.forAll
import org.scalacheck.rng.Seed
import org.scalacheck.{Arbitrary, Gen}
import rdts.base.{Bottom, Lattice}
import rdts.experiments.MerkleSearchTree
import rdts.experiments.MerkleSearchTree.{Empty, Encoder, Hash, Node, Tree}
import test.rdts.baseproperties.LatticePropertyChecks

import scala.util.Random

object MerkleSearchTreeTestSupport {

  given maxLattice: Lattice[Int] = math.max
  given zeroBottom: Bottom[Int]  = Bottom.provide(0)

  type IntMST = MerkleSearchTree[Int, Int]

  def level[K](key: K)(using enc: Encoder[K]): Int = MerkleSearchTree.levelOf(enc.encode(key))

  def build[K: {Ordering, Encoder}, V: Encoder](entries: Iterable[(K, V)]): MerkleSearchTree[K, V] =
    MerkleSearchTree(entries.toSeq*)

  /** Checks ordering, level and child count invariants of the canonical form; returns the keys in order. */
  def checkStructure[K, V](tree: Tree[K, V], parentLevel: Int = Int.MaxValue)(using
      ord: Ordering[K],
      enc: Encoder[K]
  ): List[K] = tree match
      case Empty         => Nil
      case n: Node[K, V] =>
        assert(n.level < parentLevel, s"node level ${n.level} not below parent level $parentLevel")
        assert(n.keys.nonEmpty, "node without keys")
        assert(n.children.size == n.keys.size + 1, "children.size != keys.size + 1")
        assert(n.values.size == n.keys.size, "values.size != keys.size")
        n.keys.foreach(k => assert(level(k) == n.level, s"key $k has level ${level(k)} in node of level ${n.level}"))
        val keys = n.children.indices.toList.flatMap { i =>
          checkStructure(n.children(i), n.level) ++ n.keys.lift(i).toList
        }
        assert(keys.sliding(2).forall { case List(a, b) => ord.lt(a, b); case _ => true }, s"keys not sorted: $keys")
        assert(n.size == keys.size, s"size ${n.size} != ${keys.size}")
        keys

  /** Structure invariants, contents, and canonical hash (equal to a tree built from scratch). */
  def checkAgainstModel[K: {Ordering, Encoder}, V: Encoder](tree: MerkleSearchTree[K, V], model: Map[K, V]): Unit = {
    assert(checkStructure(tree.root) == model.keys.toList.sorted, "keys differ from model")
    assert(tree.toMap == model, s"contents differ:\n  ${tree.toMap}\n  $model")
    assert(tree.size == model.size)
    assert(tree.isEmpty == model.isEmpty)
    assert(tree.rootHash == build(model).rootHash, "root hash differs from freshly built tree")
  }

  /** Lexicographic unsigned byte order, consistent with the identity encoding. */
  given bytesOrdering: Ordering[Array[Byte]] = (a, b) => {
    val n = math.min(a.length, b.length)
    var i = 0
    while i < n && a(i) == b(i) do i += 1
    if i < n then Integer.compare(a(i) & 0xff, b(i) & 0xff) else Integer.compare(a.length, b.length)
  }
}

import test.rdts.bespoke.MerkleSearchTreeTestSupport.{*, given}

object MerkleSearchTreeGenerators {
  val genKey: Gen[Int]   = Gen.choose(-20, 400)
  val genValue: Gen[Int] = Gen.choose(0, 50)

  val genEntries: Gen[Map[Int, Int]] =
    Gen.sized(n => Gen.choose(0, 3 * n).flatMap(Gen.mapOfN(_, Gen.zip(genKey, genValue))))

  given arbTree: Arbitrary[IntMST] = Arbitrary(genEntries.map(build(_)))
}

import test.rdts.bespoke.MerkleSearchTreeGenerators.{*, given}

/** Lattice laws via the shared lattice property checks. */
class MerkleSearchTreeLatticeChecks extends LatticePropertyChecks[IntMST] {
  override protected def scalaCheckInitialSeed: String = Seed(1337L).toBase64
}

/** Random operation sequences compared against a `Map` model. */
class MerkleSearchTreeModelTest extends munit.ScalaCheckSuite {

  override protected def scalaCheckInitialSeed: String = Seed(42L).toBase64

  enum Op {
    case Put(key: Int, value: Int)
    case Remove(key: Int)
    case MergeValue(key: Int, value: Int)
    case Update(key: Int, delta: Int)
    case Upsert(key: Int, value: Int)
    case Filter(ranges: List[(Int, Int)])
    case Merge(other: Map[Int, Int])
  }

  val genRange: Gen[(Int, Int)] =
    for
        from <- genKey
        len  <- Gen.oneOf(Gen.const(0), Gen.choose(-10, 10), Gen.choose(0, 300))
    yield (from, from + len)

  val genOp: Gen[Op] = Gen.frequency(
    6 -> Gen.zip(genKey, genValue).map((k, v) => Op.Put(k, v)),
    4 -> genKey.map(Op.Remove.apply),
    3 -> Gen.zip(genKey, genValue).map((k, v) => Op.MergeValue(k, v)),
    3 -> Gen.zip(genKey, Gen.choose(-5, 5)).map((k, v) => Op.Update(k, v)),
    2 -> Gen.zip(genKey, genValue).map((k, v) => Op.Upsert(k, v)),
    1 -> Gen.choose(0, 4).flatMap(Gen.listOfN(_, genRange)).map(Op.Filter.apply),
    1 -> genEntries.map(Op.Merge.apply),
  )

  def applyTree(t: IntMST, op: Op): IntMST = op match
      case Op.Put(k, v)        => t.put(k, v)
      case Op.Remove(k)        => t.remove(k)
      case Op.MergeValue(k, v) => t.mergeValue(k, v)
      case Op.Update(k, d)     => t.update(k, _ + d)
      case Op.Upsert(k, v)     => t.upsert(k, _.fold(v)(_ * 2 + v))
      case Op.Filter(ranges)   => t.filter(ranges*)
      case Op.Merge(other)     => t.merge(build(other))

  def applyModel(m: Map[Int, Int], op: Op): Map[Int, Int] = op match
      case Op.Put(k, v)        => m.updated(k, v)
      case Op.Remove(k)        => m - k
      case Op.MergeValue(k, v) => m.updated(k, m.get(k).fold(v)(math.max(_, v)))
      case Op.Update(k, d)     => m.updated(k, m.get(k).fold(0 + d)(o => math.max(o, o + d)))
      case Op.Upsert(k, v)     => m.updated(k, m.get(k).fold(v)(_ * 2 + v))
      case Op.Filter(ranges)   => m.filter((k, _) => ranges.exists((from, until) => from <= k && k < until))
      case Op.Merge(other)     =>
        other.foldLeft(m) { case (acc, (k, v)) => acc.updated(k, acc.get(k).fold(v)(math.max(_, v))) }

  property("random operation sequences agree with a Map model") {
    forAll(genEntries, Gen.choose(1, 40).flatMap(Gen.listOfN(_, genOp))) { (initial, ops) =>
      val (tree, model) = ops.foldLeft((build(initial), initial)) { case ((t, m), op) =>
        val t2 = applyTree(t, op)
        val m2 = applyModel(m, op)
        assertEquals(t2.toMap, m2, s"after $op")
        (t2, m2)
      }
      checkAgainstModel(tree, model)
    }
  }

  property("get, contains and range agree with the model") {
    forAll(genEntries, genKey, genRange) { (entries, key, range) =>
      val t = build(entries)
      assertEquals(t.get(key), entries.get(key))
      assertEquals(t.contains(key), entries.contains(key))
      val (from, until) = range
      assertEquals(
        t.range(from, until).toList,
        entries.toList.filter((k, _) => from <= k && k < until).sortBy(_._1)
      )
      assertEquals(t.keys.toList, entries.keys.toList.sorted)
      assertEquals(t.iterator.toList, entries.toList.sortBy(_._1))
    }
  }

  property("merge equals the pointwise maximum and is canonical") {
    forAll(genEntries, genEntries) { (left, right) =>
      val expected = applyModel(left, Op.Merge(right))
      checkAgainstModel(build(left).merge(build(right)), expected)
    }
  }

  property("merge skips equal trees and subsets") {
    forAll(genEntries, Gen.choose(0, 400)) { (entries, cut) =>
      val a      = build(entries)
      val subset = a.filter((Int.MinValue, cut))
      assert(a.merge(a) eq a)
      assert(a.merge(subset) eq a, "merging a subset with equal values should return the tree itself")
      assert(a.merge(MerkleSearchTree.empty) eq a)
      assert(MerkleSearchTree.empty[Int, Int].merge(a).root eq a.root)
    }
  }
}

class MerkleSearchTreeEdgeCaseTest extends munit.FunSuite {

  type MST = MerkleSearchTree[String, Int]

  val empty: MST = MerkleSearchTree.empty

  def stringEntries(rnd: Random, n: Int): Map[String, Int] =
    Iterator.continually(rnd.alphanumeric.take(1 + rnd.nextInt(8)).mkString -> rnd.nextInt(1000)).take(n).toMap

  /** First non-negative Int key with at least the given level. */
  def keyWithLevel(minLevel: Int): Int = Iterator.from(0).find(i => level(i) >= minLevel).get

  test("empty tree: queries, filter, merge, hash") {
    assertEquals(empty.size, 0)
    assertEquals(empty.keys.toList, Nil)
    assertEquals(empty.toMap, Map.empty[String, Int])
    assertEquals(empty.range("", "zzz").toList, Nil)
    assert(empty.filter("a" -> "z") eq empty)
    assert(empty.filter() eq empty)
    assert(empty.remove("a") eq empty)
    assert(empty.merge(empty).isEmpty)
    assertEquals(empty.rootHash, Empty.hash)
    assert(empty.rootHash.toArray.forall(_ == 0))
    assert(Bottom.empty[MST].isEmpty)
    assertEquals(Bottom.empty[MST], empty)
    assertEquals(Lattice.merge(Bottom.empty[MST], MerkleSearchTree("a" -> 1)), MerkleSearchTree("a" -> 1))
  }

  test("single key") {
    val t = MerkleSearchTree("k" -> 7)
    checkAgainstModel(t, Map("k" -> 7))
    t.root match
        case n: Node[String, Int] =>
          assertEquals(n.keys, Vector("k"))
          assertEquals(n.values, Vector(7))
          assertEquals(n.children, Vector(Empty, Empty))
          assertEquals(n.level, level("k"))
        case Empty => fail("expected a node")
    assertNotEquals(t.rootHash, Empty.hash)
    assertEquals(t.range("k", "l").toList, List("k" -> 7))
    assertEquals(t.range("a", "k").toList, Nil)
    assertEquals(t.range("k", "k").toList, Nil)
    assert(t.filter("a" -> "k").isEmpty)
    assert(t.filter("k" -> "l") eq t)
    val removed = t.remove("k")
    assert(removed.isEmpty)
    assertEquals(removed.rootHash, Empty.hash)
    assert(t.remove("j") eq t)
    checkAgainstModel(t.merge(MerkleSearchTree("j" -> 1)), Map("j" -> 1, "k" -> 7))
  }

  test("remove of a missing key returns the same instance") {
    val t = build(stringEntries(Random(1), 500))
    assert(t.remove("not a key") eq t)
    assert(t.remove("") eq t)
  }

  test("keys with high levels") {
    val high = keyWithLevel(3)
    assert(level(high) >= 3)
    // a high key above a few low keys: levels between are skipped
    val lows   = (1 to 200).map(i => high + i).filter(level(_) == 0).take(5)
    val sparse = build((lows :+ high).map(_ -> 1))
    checkAgainstModel(sparse, (lows :+ high).map(_ -> 1).toMap)
    sparse.root match
        case n: Node[Int, Int] =>
          assertEquals(n.level, level(high))
          assertEquals(n.keys, Vector(high))
        case Empty => fail("expected a node")

    val entries = ((0 until 2000) :+ high).map(k => k -> k).toMap
    val t       = build(Random(9).shuffle(entries.toList))
    checkAgainstModel(t, entries)
    val maxLevel = entries.keys.map(level(_)).max
    t.root match
        case n: Node[Int, Int] =>
          assertEquals(n.level, maxLevel)
          assertEquals(n.keys, entries.keys.filter(level(_) == maxLevel).toVector.sorted)
        case Empty => fail("expected a node")
    val withoutHigh = t.remove(high)
    checkAgainstModel(withoutHigh, entries - high)
    assertEquals(withoutHigh.put(high, high), t)
  }

  test("removing root keys") {
    val entries  = (0 until 1000).map(k => k -> -k).toMap
    val t        = build(entries)
    val rootKeys = t.root match
        case n: Node[Int, Int] => n.keys
        case Empty             => Vector.empty
    assert(rootKeys.nonEmpty)
    rootKeys.foreach(k => checkAgainstModel(t.remove(k), entries - k))
    checkAgainstModel(rootKeys.foldLeft(t)(_.remove(_)), entries -- rootKeys)
  }

  test("removing every key in different orders") {
    val rnd     = Random(23)
    val entries = (0 until 300).map(k => k -> rnd.nextInt(100)).toMap
    val full    = build(entries)
    val orders  = List(
      "ascending"   -> entries.keys.toList.sorted,
      "descending"  -> entries.keys.toList.sorted.reverse,
      "random"      -> rnd.shuffle(entries.keys.toList),
      "level first" -> entries.keys.toList.sortBy(k => -level(k)),
    )
    orders.foreach { (name, order) =>
      val (result, _) = order.zipWithIndex.foldLeft((full, entries)) { case ((t, m), (k, i)) =>
        val t2 = t.remove(k)
        val m2 = m - k
        if i % 20 == 0 then checkAgainstModel(t2, m2)
        else assertEquals(checkStructure(t2.root), m2.keys.toList.sorted, name)
        (t2, m2)
      }
      assert(result.isEmpty, name)
      assertEquals(result.rootHash, Empty.hash, name)
    }
  }

  test("range and filter with bounds equal to existing keys") {
    val entries                    = (0 to 100).map(i => (i * 10) -> i).toMap
    val t                          = build(entries)
    def rng(from: Int, until: Int) = entries.toList.filter((k, _) => from <= k && k < until).sortBy(_._1)

    assertEquals(t.range(10, 50).toList, List(10 -> 1, 20 -> 2, 30 -> 3, 40 -> 4))
    assertEquals(t.range(50, 50).toList, Nil)
    assertEquals(t.range(50, 10).toList, Nil)
    assertEquals(t.range(-5, 0).toList, Nil)
    assertEquals(t.range(-5, 1).toList, List(0 -> 0))
    assertEquals(t.range(1000, 1001).toList, List(1000 -> 100))
    assertEquals(t.range(1000, 1000).toList, Nil)
    assertEquals(t.range(Int.MinValue, Int.MaxValue).toList, entries.toList.sortBy(_._1))

    for (from, until) <- List((10, 50), (0, 1000), (0, 1001), (990, 1000), (1000, 1001), (11, 49), (10, 11)) do
        checkAgainstModel(t.filter(from -> until), rng(from, until).toMap)
    assert(t.filter(50 -> 50).isEmpty)
    assert(t.filter(50 -> 10).isEmpty)
    assert(t.filter(50 -> 10, 10 -> 10, 1001 -> 2000).isEmpty)
    assert(t.filter(Int.MinValue -> Int.MaxValue) eq t)
    assert(t.filter(0 -> 500, 500 -> 1001) eq t, "adjacent ranges covering everything")
    // adjacent and overlapping ranges
    checkAgainstModel(t.filter(10 -> 50, 50 -> 90), rng(10, 90).toMap)
    checkAgainstModel(t.filter(30 -> 70, 10 -> 50), rng(10, 70).toMap)
    checkAgainstModel(t.filter(10 -> 20, 30 -> 40), (rng(10, 20) ++ rng(30, 40)).toMap)
    // range bounds that are keys in the root node
    val rootKeys = t.root match
        case n: Node[Int, Int] => n.keys
        case Empty             => Vector.empty
    for a <- rootKeys; b <- rootKeys do
        assertEquals(t.range(a, b).toList, rng(a, b))
        checkAgainstModel(t.filter(a -> b), rng(a, b).toMap)
  }

  test("empty string key") {
    val entries = stringEntries(Random(31), 300) + ("" -> 5)
    val t       = build(entries)
    checkAgainstModel(t, entries)
    assertEquals(t.get(""), Some(5))
    assertEquals(t.keys.next(), "")
    assertEquals(t.range("", "0").toList, List("" -> 5))
    assertEquals(t.range("", "").toList, Nil)
    assert(t.filter("" -> "").isEmpty)
    checkAgainstModel(t.filter("" -> "0"), Map("" -> 5))
    checkAgainstModel(t.remove(""), entries - "")
    checkAgainstModel(MerkleSearchTree("" -> 1), Map("" -> 1))
    assert(MerkleSearchTree("" -> 1).remove("").isEmpty)
    checkAgainstModel(MerkleSearchTree("" -> 1).merge(MerkleSearchTree("" -> 3, "a" -> 0)), Map("" -> 3, "a" -> 0))
  }

  test("different values or key/value splits give different hashes") {
    assertNotEquals(MerkleSearchTree("a" -> 1, "b" -> 2).rootHash, MerkleSearchTree("a" -> 2, "b" -> 1).rootHash)
    assertNotEquals(MerkleSearchTree("ab" -> "c").rootHash, MerkleSearchTree("a" -> "bc").rootHash)
    assertNotEquals(MerkleSearchTree("a" -> "").rootHash, MerkleSearchTree("a" -> "\u0000").rootHash)
    // all single-value changes in a larger tree change the root hash
    val t      = build((0 until 500).map(k => k -> k))
    val hashes = (0 until 500).map(k => t.put(k, k + 1).rootHash).toSet + t.rootHash
    assertEquals(hashes.size, 501)
    // putting the same value or putting and removing a new key restores the hash
    assertEquals(t.put(7, 7).rootHash, t.rootHash)
    assertEquals(t.put(1000, 1).remove(1000).rootHash, t.rootHash)
  }

  test("Hash round trips and copies") {
    val h     = MerkleSearchTree("a" -> 1).rootHash
    val bytes = h.toArray
    assertEquals(bytes.length, MerkleSearchTree.hashLength)
    assertEquals(Hash.fromArray(bytes), h)
    assertEquals(Hash.fromArray(bytes).hashCode(), h.hashCode())
    assertEquals(h.toHex.length, 2 * MerkleSearchTree.hashLength)
    assertEquals(h.toHex, bytes.map(b => f"${b & 0xff}%02x").mkString)
    assert(h.toHex.startsWith(h.toString))
    // toArray returns a copy
    bytes(0) = (bytes(0) ^ 1).toByte
    assertNotEquals(Hash.fromArray(bytes), h)
    assertEquals(h.toArray.toSeq, MerkleSearchTree("a" -> 1).rootHash.toArray.toSeq)
    // fromArray copies its input
    val source = h.toArray
    val copy   = Hash.fromArray(source)
    source(0) = (source(0) ^ 1).toByte
    assertEquals(copy, h)
    intercept[IllegalArgumentException](Hash.fromArray(Array[Byte](1, 2, 3)))
  }

  test("Encoder instances") {
    assertEquals(Encoder.int.encode(0x01020304).toSeq, Seq[Byte](1, 2, 3, 4))
    assertEquals(Encoder.int.encode(-1).toSeq, Seq.fill[Byte](4)(-1))
    assertEquals(Encoder.long.encode(0x0102030405060708L).toSeq, Seq[Byte](1, 2, 3, 4, 5, 6, 7, 8))
    assertEquals(Encoder.long.encode(Long.MinValue).toSeq, Seq[Byte](-128, 0, 0, 0, 0, 0, 0, 0))
    assertEquals(Encoder.boolean.encode(true).toSeq, Seq[Byte](1))
    assertEquals(Encoder.boolean.encode(false).toSeq, Seq[Byte](0))
    assertEquals(Encoder.string.encode("ä").toSeq, Seq[Byte](-61, -92))
    assertEquals(Encoder.bytes.encode(Array[Byte](3, 4)).toSeq, Seq[Byte](3, 4))
  }

  test("Int, Long and Boolean keys and values") {
    val rnd  = Random(77)
    val ints = Iterator.continually(rnd.nextInt() -> rnd.nextBoolean()).take(500).toMap ++ Map(
      0            -> true,
      -1           -> false,
      Int.MinValue -> true,
      Int.MaxValue -> false
    )
    val intTree = build(ints)
    checkAgainstModel(intTree, ints)
    assertEquals(build(rnd.shuffle(ints.toList)).rootHash, intTree.rootHash)
    assertEquals(intTree.range(-1, 1).toList, List(-1 -> false, 0 -> true))

    val longs    = Iterator.continually(rnd.nextLong() -> rnd.nextLong()).take(500).toMap + (Long.MinValue -> 0L)
    val longTree = build(longs)
    checkAgainstModel(longTree, longs)
    assertEquals(build(rnd.shuffle(longs.toList)).rootHash, longTree.rootHash)
    assertEquals(longTree.keys.next(), Long.MinValue)

    val bools = MerkleSearchTree(true -> 1L, false -> 2L)
    checkAgainstModel(bools, Map(false -> 2L, true -> 1L))
    assertEquals(bools.keys.toList, List(false, true))
    assertEquals(bools, MerkleSearchTree(false -> 2L, true -> 1L))
    assertNotEquals(bools.rootHash, MerkleSearchTree(true -> 2L, false -> 1L).rootHash)

    // Int and Long keys with the same numeric value have different encodings
    assertNotEquals(MerkleSearchTree(1 -> 1).rootHash, MerkleSearchTree(1L -> 1).rootHash)
  }

  test("Array[Byte] keys and values") {
    val rnd     = Random(55)
    val entries =
      Iterator.continually(Array.fill(rnd.nextInt(6))(rnd.nextInt().toByte) -> Array.fill(4)(rnd.nextInt().toByte))
        .take(300).toList
        .distinctBy(_._1.toSeq)
    val t = build(entries)
    assertEquals(checkStructure(t.root).map(_.toSeq), entries.map(_._1).sorted.map(_.toSeq))
    entries.foreach((k, v) => assertEquals(t.get(k.clone()).map(_.toSeq), Some(v.toSeq)))
    assertEquals(build(rnd.shuffle(entries)).rootHash, t.rootHash)
    assertEquals(t.size, entries.size)
    val (k0, v0) = entries.head
    assertNotEquals(t.put(k0, v0.map(b => (b ^ 1).toByte)).rootHash, t.rootHash)
    assertEquals(t.put(k0, v0.clone()).rootHash, t.rootHash)
    assertEquals(checkStructure(t.remove(k0).root).size, entries.size - 1)
  }

  test("update with Bottom") {
    val t = MerkleSearchTree("a" -> 10)
    // missing key: d is applied to bottom
    assertEquals(t.update("b", _ + 3).get("b"), Some(3))
    assertEquals(t.update("b", identity).get("b"), Some(0))
    // existing key: old value is merged with d(old)
    assertEquals(t.update("a", _ + 3).get("a"), Some(13))
    assertEquals(t.update("a", _ - 3).get("a"), Some(10))
    assertEquals(t.update("a", _ => 0), t)
    var seen = List.empty[Int]
    t.update("a", v => { seen ::= v; v }).update("c", v => { seen ::= v; v })
    assertEquals(seen.reverse, List(10, 0))
  }

  test("upsert receives None or Some") {
    var seen = List.empty[Option[Int]]
    val t    = MerkleSearchTree("a" -> 1)
      .upsert("a", o => { seen ::= o; 5 })
      .upsert("b", o => { seen ::= o; 6 })
    assertEquals(seen.reverse, List(Some(1), None))
    assertEquals(t.toMap, Map("a" -> 5, "b" -> 6))
    // upsert below and above the root level of an existing tree
    val big     = build(stringEntries(Random(3), 400))
    val newKeys = Iterator.from(0).map(i => s"new$i").filterNot(big.contains)
    val low     = newKeys.find(level(_) == 0).get
    val high    = newKeys.find(level(_) >= 3).get
    for k <- List(low, high) do
        var arg: Option[Option[Int]] = None
        val u                        = big.upsert(k, o => { arg = Some(o); 1 })
        assertEquals(arg, Some(None))
        checkAgainstModel(u, big.toMap + (k -> 1))
  }

  test("merge reuses unchanged subtrees") {
    val a = build((0 until 1000).map(k => k -> k))
    val k = Iterator.from(1000).find(level(_) == 0).get
    val b = a.put(k, 1)
    for merged <- List(a.merge(b), b.merge(a)) do
        assertEquals(merged, b)
        (a.root, merged.root) match
            case (an: Node[Int, Int], mn: Node[Int, Int]) =>
              assertEquals(an.keys, mn.keys)
              val reused = an.children.indices.count(i => an.children(i) eq mn.children(i))
              assertEquals(reused, an.children.size - 1, "all but the changed child should be reused")
            case _ => fail("expected nodes")
    // larger values on the other side replace the value without changing the shape
    val c = a.mergeValue(500, 10000)
    assertEquals(a.merge(c), c)
    assert(c.merge(a) eq c)
  }
}
