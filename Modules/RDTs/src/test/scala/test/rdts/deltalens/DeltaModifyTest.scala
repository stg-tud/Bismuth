package test.rdts.deltalens

import rdts.base.{Bottom, ReplicaId}
import rdts.datatypes.*
import rdts.syntax.deltalens.*
import rdts.time.CausalTime

/** Tests for [[rdts.syntax.deltalens.deltaModify]].
  *
  * Unlike plain `modify`, `deltaModify` does not rebuild the whole value: it produces a *delta*, i.e. only the
  * modification, with every field that is not on the modification path replaced by its `Bottom.empty` value (the
  * identity of the corresponding `Lattice` merge).
  */
class DeltaModifyTest extends munit.FunSuite {

  given Bottom[Int]    = Bottom.provide(42)
  given Bottom[String] = Bottom.provide("BOTTOM")
  given ReplicaId      = ReplicaId.predefined("delta-modify-test")

  case class Address(street: String, zip: Int) derives Bottom
  case class Person(name: String, age: Int, address: Address) derives Bottom
  given Bottom[List[Person]] = Bottom.provide(Nil)
  case class WithMiddle(middleName: Option[String], other: Int) derives Bottom
  case class Team(name: String, members: List[Person]) derives Bottom
  case class Registry(people: Map[String, Person]) derives Bottom

  case class Doc(title: LastWriterWins[String], body: String) derives Bottom
  case class RecipeBook(recipes: ReplicatedSet[String], version: Int) derives Bottom
  case class ListDoc(owner: String, items: ReplicatedList[String]) derives Bottom
  case class MvrDoc(owner: String, reg: MultiVersionRegister[Int]) derives Bottom
  case class FlagDoc(owner: String, flag: EnableWinsFlag) derives Bottom
  case class EpochDoc(owner: String, epoch: Epoch[Int]) derives Bottom

  case class Recipe(title: LastWriterWins[String], servings: Int) derives Bottom
  case class CookBook(owner: String, recipes: Map[String, Recipe]) derives Bottom

  val alice: Person          = Person("Alice", 30, Address("Main St", 12345))
  val bob: Person            = Person("Bob", 25, Address("2nd St", 11111))
  val missing: Person        = Person("Missing", 0, Address("Nowhere", 0))
  val withMiddle: WithMiddle = WithMiddle(Some("Marie"), 1)

  val team: Team         = Team("Team1", List(alice, bob))
  val registry: Registry =
    Registry(Map("key1" -> alice, "key2" -> bob))

  val doc: Doc = Doc(LastWriterWins.now("Hello"), "body")

  test("blanks out untouched sibling fields at the top level") {
    val delta = alice.deltaModify(_.age).using(_ + 1)

    assertEquals(delta, Person("BOTTOM", 31, Address("BOTTOM", 42)))
  }

  test("blanks out everything not on a deeply nested path") {
    val delta = alice.deltaModify(_.address.zip).using(_ + 1)

    // Everything except the modified zip is bottom: `name`/`age` at the root and `street` in address.
    assertEquals(delta, Person("BOTTOM", 42, Address("BOTTOM", 12346)))
  }

  test("setTo a fixed constant keeps everything else bottom") {
    val delta = alice.deltaModify(_.name).setTo("NewName")

    assertEquals(delta, Person("NewName", 42, Address("BOTTOM", 42)))
  }

  test("each over a list produces a delta per element") {
    val delta = team.deltaModify(_.members.each.name).using(_.toUpperCase)

    assertEquals(
      delta,
      Team(
        "BOTTOM",
        List(
          Person("ALICE", 42, Address("BOTTOM", 42)),
          Person("BOB", 42, Address("BOTTOM", 42))
        )
      )
    )
  }

  test("each over an Option navigates into the option's content") {
    val delta = withMiddle.deltaModify(_.middleName.each).using(_.toUpperCase)

    assertEquals(delta, WithMiddle(Some("MARIE"), 42))
  }

  test("at an index of a list targets only that element, positions before it are bottom") {
    val delta = team.deltaModify(_.members.at(1).name).using(_.toUpperCase)

    // Element 0 is not navigated, so its position is bottom.
    // Element 1 becomes a delta with its untouched fields blanked out.
    assertEquals(
      delta,
      Team(
        "BOTTOM",
        List(
          Person("BOTTOM", 42, Address("BOTTOM", 42)),
          Person("BOB", 42, Address("BOTTOM", 42))
        )
      )
    )
  }

  test("index over a list targets only that element where present, positions before it are bottom") {
    val delta = team.deltaModify(_.members.index(1).name).using(_.toUpperCase)

    assertEquals(
      delta,
      Team(
        "BOTTOM",
        List(
          Person("BOTTOM", 42, Address("BOTTOM", 42)),
          Person("BOB", 42, Address("BOTTOM", 42))
        )
      )
    )

    // a missing index modifies nothing, so the list is empty (bottom)
    assertEquals(team.deltaModify(_.members.index(5).name).using(_.toUpperCase), Team("BOTTOM", Nil))
  }

  test("atOrElse places a default delta at the index when it is missing") {
    val delta = team.deltaModify(_.members.atOrElse(5, missing).name).using(_.toUpperCase)

    val bottomPerson = Person("BOTTOM", 42, Address("BOTTOM", 42))
    assertEquals(
      delta,
      Team(
        "BOTTOM",
        List.fill(5)(bottomPerson) :+ Person("MISSING", 42, Address("BOTTOM", 42))
      )
    )
  }

  test("modify a value in a Map via at") {
    val delta = registry.deltaModify(_.people.at("key2").name).using(_.toUpperCase)

    // only the navigated entry is part of the delta
    assertEquals(delta, Registry(Map("key2" -> Person("BOB", 42, Address("BOTTOM", 42)))))
  }

  test("index over a Map with a missing key produces an empty map") {
    val delta = registry.deltaModify(_.people.index("nope").name).using(_.toUpperCase)

    // index only modifies when present, so nothing is part of the delta
    assertEquals(delta, Registry(Map.empty))
  }

  test("modify a LastWriterWins payload, neighbouring fields become bottom") {
    val res = doc.deltaModify(_.title).using(_.write("New title"))

    assertEquals(res.title.read, "New title")
    assertEquals(res.body, "BOTTOM")
  }

  test("modify nested inside a LastWriterWins payload") {
    val res = doc.deltaModify(_.title.payload).using(_.toUpperCase)

    assertEquals(res.title.read, "HELLO")
    assertEquals(res.body, "BOTTOM")
  }

  test("modify a ReplicatedSet field applying a CRDT operation, neighbouring fields bottom") {
    val recipeBook: RecipeBook =
      RecipeBook(ReplicatedSet.empty[String] `merge` ReplicatedSet.empty[String].add("pasta"), 3)
    val res = recipeBook.deltaModify(_.recipes).using(_.add("pizza"))

    assertEquals(res.recipes.elements, Set("pizza"))
    assertEquals((recipeBook.recipes `merge` res.recipes).elements, Set("pasta", "pizza"))
    // `version` is untouched, so it becomes the Int bottom (42)
    assertEquals(res.version, 42)
  }

  test("modify a ReplicatedList applying an append produces a mergeable delta") {
    // a full ReplicatedList is obtained by merging the append deltas onto the empty list
    var full: ReplicatedList[String] = ReplicatedList.empty[String]
    full = full `merge` full.append("a")
    full = full `merge` full.append("b")
    assertEquals(full.toList, List("a", "b")) // sanity check on the fixture

    val listDoc: ListDoc = ListDoc("owner", full)
    val res              = listDoc.deltaModify(_.items).using(_.append("c"))

    // `res.items` is the *delta* produced by append("c"); merging it onto the original
    // items yields the intended target list. The neighbouring `owner` field is bottom.
    assertEquals((full `merge` res.items).toList, List("a", "b", "c"))
    assertEquals(res.owner, "BOTTOM")
  }

  test("setTo on an RDT-typed field keeps the set constant and blanks siblings") {
    val recipeBook: RecipeBook =
      RecipeBook(ReplicatedSet.empty[String] `merge` ReplicatedSet.empty[String].add("pasta"), 3)
    val res = recipeBook.deltaModify(_.recipes).setTo(ReplicatedSet.empty)

    assertEquals(res.recipes, ReplicatedSet.empty)
    assertEquals(res.version, 42)
  }

  test("modify a MultiVersionRegister by writing concurrently yields a write delta") {
    val mvrDoc: MvrDoc = MvrDoc("owner", rdts.datatypes.MultiVersionRegister.empty[Int])

    val res = mvrDoc.deltaModify(_.reg).using(_.writeConcurrent(5))

    assertEquals(res.reg.read, Set(5))
    assertEquals(res.owner, "BOTTOM")
  }

  test("modify an EnableWinsFlag by enabling yields an enable delta") {
    val flagDoc: FlagDoc = FlagDoc("owner", rdts.datatypes.EnableWinsFlag.empty)

    val res = flagDoc.deltaModify(_.flag).using(_.enable())

    assert(res.flag.read)
    assertEquals(res.owner, "BOTTOM")
  }

  test("modify an Epoch value keeps the untouched counter bottom-derived sibling") {
    val epochDoc: EpochDoc = EpochDoc("owner", Epoch(0, 7))

    val res = epochDoc.deltaModify(_.epoch).using(_.write(9))

    assertEquals(res.epoch.read, 9)
    assertEquals(res.owner, "BOTTOM")
  }

  test("navigate into a Map value and modify a nested RDT payload") {
    val cookbook: CookBook = CookBook(
      "owner",
      Map(
        "main" -> Recipe(LastWriterWins.now("bolognese"), 4),
        "side" -> Recipe(LastWriterWins.now("salad"), 2)
      )
    )

    val res = cookbook.deltaModify(_.recipes.at("main").title.payload).using(_.toUpperCase)

    // the navigated map value becomes a delta: its `title` keeps the modified payload but the
    // untouched `timestamp` inside the LWW becomes the CausalTime bottom, and `servings` is bottom.
    // the un-navigated "side" entry is not part of the delta, and `owner` is bottom.
    assertEquals(
      res,
      CookBook("BOTTOM", Map("main" -> Recipe(LastWriterWins(CausalTime.empty, "BOLOGNESE"), 42)))
    )
  }

  test("eachWhere only transforms matching elements, the positions of others are bottom") {
    val delta = team.deltaModify(_.members.eachWhere(_.age > 27).name).using(_.toUpperCase)

    assertEquals(
      delta,
      Team(
        "BOTTOM",
        List(
          Person("ALICE", 42, Address("BOTTOM", 42)),
          Person("BOTTOM", 42, Address("BOTTOM", 42)) // bob (age 25) does not match the predicate
        )
      )
    )
  }

  // ── deltaModifyAll ──────────────────────────────────────────────────────────────

  test("deltaModifyAll blanks out fields not on any given path") {
    val delta = alice.deltaModifyAll(_.name, _.address.street).using(_.toUpperCase)

    // Both navigated fields get the modification; `age` and `address.zip` are bottom.
    assertEquals(delta, Person("ALICE", 42, Address("MAIN ST", 42)))
  }

  test("deltaModifyAll on a single path behaves like deltaModify") {
    val d1 = alice.deltaModify(_.name).using(_.toUpperCase)
    val d2 = alice.deltaModifyAll(_.name).using(_.toUpperCase)

    assertEquals(d1, d2)
  }

  test("deltaModifyAll on nested paths through a collection targets all elements") {
    val delta = team.deltaModifyAll(
      _.members.each.name,
      _.members.each.address.street
    ).using(_.toUpperCase)

    assertEquals(
      delta,
      Team(
        "BOTTOM",
        List(
          Person("ALICE", 42, Address("MAIN ST", 42)),
          Person("BOB", 42, Address("2ND ST", 42))
        )
      )
    )
  }

  case class Chain(value: Int, next: Option[Chain]) derives Bottom
  val chain: Chain = Chain(1, Some(Chain(2, Some(Chain(3, None)))))

  test("deltaModifyAll where one path modifies the whole value another path goes into, in either order") {
    // the second element is modified as a whole, so it is completely part of the delta,
    // and each path sees the result of the other one instead of a partially bottom value
    val expected = Chain(42, Some(Chain(20, Some(Chain(30, None)))))
    val times10  = (c: Chain) => c.copy(value = c.value * 10)

    assertEquals(chain.deltaModifyAll(_.next.each, _.next.each.next.each).using(times10), expected)
    assertEquals(chain.deltaModifyAll(_.next.each.next.each, _.next.each).using(times10), expected)
  }

  // ── deltaModifyLens ─────────────────────────────────────────────────────────────

  test("deltaModifyLens produces a PathLazyModify with delta semantics") {
    val lens = modifyLens[Person](_.address.street)
    val res  = lens.using(_.toUpperCase)(alice)

    assertEquals(res, Person("BOTTOM", 42, Address("MAIN ST", 42)))
  }

  test("deltaModifyLens can be composed with andThenModify") {
    // Compose two delta lenses: first navigate into address, then into street of that address
    val addressLens = modifyLens[Person](_.address)
    val streetLens  = modifyLens[Address](_.street)
    val composed    = addressLens.andThenModify(streetLens)

    val res = composed.using(_.toUpperCase)(alice)

    // The outer delta blanks out Person fields not on the path, so `name`/`age` become bottom.
    // The inner delta then blanks out the address fields not on its path, so `zip` becomes bottom as well.
    assertEquals(res, Person("BOTTOM", 42, Address("MAIN ST", 42)))
  }

  test("deltaModifyLens through collections uses the element bottoms, also when reused") {
    val eachLens = modifyLens[Team](_.members.each.address.zip).using(_ + 1)
    val atLens   = modifyLens[Team](_.members.at(1).name).using(_.toUpperCase)

    val bottomPerson = Person("BOTTOM", 42, Address("BOTTOM", 42))
    for _ <- 1 to 2 do
        assertEquals(
          eachLens(team),
          Team("BOTTOM", List(Person("BOTTOM", 42, Address("BOTTOM", 12346)), Person("BOTTOM", 42, Address("BOTTOM", 11112))))
        )
        assertEquals(atLens(team), Team("BOTTOM", List(bottomPerson, Person("BOB", 42, Address("BOTTOM", 42)))))
  }

  // ── deltaModifyAllLens ──────────────────────────────────────────────────────────

  test("deltaModifyAllLens produces a multi-path delta lens") {
    val lens = modifyAllLens[Person](_.name, _.address.street)
    val res  = lens.using(_.toUpperCase)(alice)

    assertEquals(res, Person("ALICE", 42, Address("MAIN ST", 42)))
  }

  // ── nested bottoms are taken from the parent's bottom ──────────────────────────

  // A parent bottom whose nested field differs from `Bottom[Address].empty`,
  // making it observable which of the two the delta is built from.
  case class Customer(name: String, address: Address)
  given Bottom[Customer] = Bottom.provide(Customer("PARENT", Address("PARENT ST", 7)))

  test("nested fields not on the path come from the parent's bottom, not from their own Bottom") {
    val delta = Customer("Carol", Address("Elm St", 500)).deltaModify(_.address.zip).using(_ + 1)

    assertEquals(delta, Customer("PARENT", Address("PARENT ST", 501)))
  }

  test("deltaModifyAll with a shared prefix uses the parent's bottom for the shared nested level") {
    case class Contact(address: Address, phone: Address)
    given Bottom[Contact] = Bottom.provide(Contact(Address("A", 1), Address("P", 2)))
    val contact           = Contact(Address("Elm St", 500), Address("Oak St", 600))

    val delta = contact.deltaModifyAll(_.address.zip, _.phone.zip).using(_ + 1)

    assertEquals(delta, Contact(Address("A", 501), Address("P", 601)))
  }

  sealed trait Shape { def label: String }
  case class Circle(label: String, radius: Int) extends Shape derives Bottom
  case class Square(label: String, side: Int)   extends Shape derives Bottom
  case class Holder(name: String, shape: Shape)
  // the parent bottom contains a Circle, which cannot serve as the bottom of a Square
  given Bottom[Holder] = Bottom.provide(Holder("PARENT", Circle("PARENT", 99)))

  test("below a sealed trait the bottom of the concrete subtype is summoned") {
    val delta = Holder("h", Square("sq", 3)).deltaModify(_.shape.label).using(_.toUpperCase)

    assertEquals(delta, Holder("PARENT", Square("SQ", 42)))
  }

  case class Club(name: String, members: List[Person])
  given Bottom[Club] = Bottom.provide(Club("PARENT", List(Person("PARENT", 7, Address("PARENT ST", 7)))))

  test("below each the element's own bottom is summoned, not the parent's collection contents") {
    val delta = Club("c", List(alice)).deltaModify(_.members.each.address.zip).using(_ + 1)

    assertEquals(delta, Club("PARENT", List(Person("BOTTOM", 42, Address("BOTTOM", 12346)))))
  }

  case class Dept(head: String, staff: Map[String, Person])
  case class Company(name: String, dept: Dept)
  // the parent bottom contains a non-empty map, to observe that it is not used below the map step
  given Bottom[Company] = Bottom.provide(Company("PARENT", Dept("PARENT HEAD", Map("ghost" -> missing))))
  val company: Company  = Company("acme", Dept("boss", Map("a" -> alice, "b" -> bob)))

  test("map at in the middle of a deep path: parent bottom above the map, element bottom below") {
    val delta = company.deltaModify(_.dept.staff.at("a").address.zip).using(_ + 1)

    assertEquals(
      delta,
      Company(
        "PARENT",
        // `head` comes from the parent's bottom; the map delta only contains the navigated entry,
        // neither the untouched entry "b" nor the parent bottom's "ghost" entry appear
        Dept("PARENT HEAD", Map("a" -> Person("BOTTOM", 42, Address("BOTTOM", 12346))))
      )
    )
  }

  test("map each in the middle of a deep path turns every entry into an element-bottom delta") {
    val delta = company.deltaModify(_.dept.staff.each.address.zip).using(_ + 1)

    assertEquals(
      delta,
      Company(
        "PARENT",
        Dept(
          "PARENT HEAD",
          Map(
            "a" -> Person("BOTTOM", 42, Address("BOTTOM", 12346)),
            "b" -> Person("BOTTOM", 42, Address("BOTTOM", 11112))
          )
        )
      )
    )
  }

  test("map index with a missing key in the middle of a deep path produces an empty map") {
    val delta = company.deltaModify(_.dept.staff.index("nope").address.zip).using(_ + 1)

    assertEquals(delta, Company("PARENT", Dept("PARENT HEAD", Map.empty)))
  }

  test("map eachWhere in the middle of a deep path only keeps the matching entries") {
    val delta = company.deltaModify(_.dept.staff.eachWhere(_.age > 27).address.zip).using(_ + 1)

    assertEquals(delta, Company("PARENT", Dept("PARENT HEAD", Map("a" -> Person("BOTTOM", 42, Address("BOTTOM", 12346))))))
  }

  case class Box[A](label: String, content: A, extra: A) derives Bottom
  case class Crate[A](id: Int, box: Box[A]) derives Bottom

  test("deep path through generic case classes builds the delta from a single root bottom") {
    val crate = Crate(1, Box("lbl", alice, bob))

    val delta = crate.deltaModify(_.box.content.address.zip).using(_ + 1)

    val bottomPerson = Person("BOTTOM", 42, Address("BOTTOM", 42))
    assertEquals(delta, Crate(42, Box("BOTTOM", Person("BOTTOM", 42, Address("BOTTOM", 12346)), bottomPerson)))
  }

  // below the map the element bottom is summoned again, so `Room` needs an instance; `Door` is derived inline
  case class Room(title: LastWriterWins[String], seats: Int, door: Door) derives Bottom
  case class Door(color: String, width: Int)
  case class Building(name: String, rooms: Map[String, Room], tags: Set[String]) derives Bottom

  test("case class with a nested case class inside a map") {
    val building = Building(
      "hq",
      Map("a" -> Room(LastWriterWins.now("lobby"), 10, Door("red", 2)), "b" -> Room(LastWriterWins.now("lab"), 4, Door("blue", 1))),
      Set("x")
    )

    val delta = building.deltaModify(_.rooms.at("a").door.width).using(_ + 1)

    val bottomTitle = Bottom[LastWriterWins[String]].empty
    assertEquals(delta, Building("BOTTOM", Map("a" -> Room(bottomTitle, 42, Door("BOTTOM", 3))), Set.empty))

    val lens = modifyLens[Building](_.rooms.at("a").door.width).using(_ + 1)
    assertEquals(lens(building), delta)

    val eachDelta = building.deltaModify(_.rooms.each.seats).using(_ * 2)
    assertEquals(
      eachDelta,
      Building(
        "BOTTOM",
        Map("a" -> Room(bottomTitle, 20, Door("BOTTOM", 42)), "b" -> Room(bottomTitle, 8, Door("BOTTOM", 42))),
        Set.empty
      )
    )
  }
}
