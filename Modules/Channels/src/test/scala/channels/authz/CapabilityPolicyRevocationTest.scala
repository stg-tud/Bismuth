package channels.authz

import channels.authz.AuthzEvent.Payload.{Capability, DeltaCommitment, Revocation}
import channels.authz.AuthzTestSupport.*
import channels.crypto.Ed25519.given
import channels.crypto.{Hash, PrivateIdentity, PublicIdentity}
import munit.ScalaCheckSuite
import org.scalacheck.Prop.forAll
import org.scalacheck.{Gen, Test}
import rdts.filters.PermissionTree

/** Which capabilities a revocation revokes: the revoked capability and every capability delegated from it, i.e.,
  * every capability whose authorization chain contains the revoked capability.
  */
class CapabilityPolicyRevocationTest extends ScalaCheckSuite {

  override def scalaCheckTestParameters: Test.Parameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(200).withMaxSize(40)

  /** Identities shared by all tests, so that an identity may hold several capabilities. The first one holds the genesis. */
  private val identities: IndexedSeq[(PublicIdentity, PrivateIdentity)] = IndexedSeq.fill(4)(newIdentity())

  /** An event graph, together with an independent record of its capabilities and revocations. */
  private class Model {
    private val (root, rootKey) = identities(0)
    val genesis: AuthzEvent     = buildGenesis(root, rootKey)

    // Starts without the genesis, so that the genesis is added through CapabilityPolicy.added as well
    var graph: AuthzEventGraph = receiveOrFail(AuthzEventGraph(genesis.hash), genesis)
    private var events         = Vector(genesis.hash)

    /** Capability event -> (index of the holder in `identities`, authorizing capability, unless it is the genesis) */
    private var capabilities: Map[Hash, (Int, Option[Hash])] = Map(genesis.hash -> (0, None))
    var capabilityOrder: Vector[Hash]                         = Vector(genesis.hash)
    private var deltas: Vector[Hash]                          = Vector.empty
    private var deltaCounter                                  = 0

    /** Revocation event -> revoked event */
    private var revocations: Map[Hash, Hash] = Map.empty

    def chain(capability: Hash): List[Hash] = capabilities(capability)._2 match
        case None                => List(capability)
        case Some(authorization) => capability :: chain(authorization)

    /** The revocations of `capability` according to the definition */
    def expectedRevocations(capability: Hash): Set[Hash] =
      revocations.collect { case (revocation, revoked) if chain(capability).contains(revoked) => revocation }.toSet

    /** Either the current heads, or a single random event, to also create events concurrent to others */
    private def parents(choice: Int): Set[Hash] =
      if choice % 2 == 0 then graph.heads else Set(events(choice % events.size))

    /** Adds `event`, unless it already exists (identical events have identical hashes) */
    private def add(event: AuthzEvent): Boolean =
      if graph.events.contains(event.hash) then false
      else
          graph = receiveOrFail(graph, event)
          events :+= event.hash
          true

    private def identityOf(capability: Hash): (PublicIdentity, PrivateIdentity) = identities(capabilities(capability)._1)

    def delegate(capabilityChoice: Int, holderChoice: Int, parentChoice: Int): Unit = {
      val authorization          = capabilityOrder(capabilityChoice % capabilityOrder.size)
      val (delegator, key)       = identityOf(authorization)
      val holder                 = holderChoice % identities.size
      val delegation             = buildEvent(
        Capability(identities(holder)._1, PermissionTree.allow, PermissionTree.allow),
        delegator,
        key,
        parents(parentChoice),
        authorization
      )
      if add(delegation) then
          capabilities += delegation.hash -> (holder, Some(authorization))
          capabilityOrder :+= delegation.hash
    }

    def write(capabilityChoice: Int, parentChoice: Int): Unit = {
      val authorization = capabilityOrder(capabilityChoice % capabilityOrder.size)
      val (author, key) = identityOf(authorization)
      deltaCounter += 1
      val delta = buildEvent(
        DeltaCommitment(Hash.compute(s"delta $deltaCounter".getBytes)),
        author,
        key,
        parents(parentChoice),
        authorization
      )
      if add(delta) then deltas :+= delta.hash
    }

    /** Revokes a capability, authorized by a random capability of its authorization chain (possibly itself) */
    def revokeCapability(capabilityChoice: Int, revokerChoice: Int, parentChoice: Int): Unit = {
      val revoked       = capabilityOrder(capabilityChoice % capabilityOrder.size)
      val revokerChain  = chain(revoked)
      val authorization = revokerChain(revokerChoice % revokerChain.size)
      revoke(revoked, authorization, parentChoice)
    }

    /** Revokes a delta event, which is accepted, since the genesis is part of its authorization chain */
    def revokeDelta(deltaChoice: Int, parentChoice: Int): Unit =
      if deltas.nonEmpty then revoke(deltas(deltaChoice % deltas.size), genesis.hash, parentChoice)

    private def revoke(revoked: Hash, authorization: Hash, parentChoice: Int): Unit = {
      val (revoker, key) = identityOf(authorization)
      val revocation     = buildEvent(Revocation(revoked), revoker, key, parents(parentChoice), authorization)
      if add(revocation) then revocations += revocation.hash -> revoked
    }
  }

  private case class Operation(kind: Int, first: Int, second: Int, third: Int)

  private val operation: Gen[Operation] = for {
    kind   <- Gen.frequency(4 -> 0, 2 -> 1, 3 -> 2, 1 -> 3)
    first  <- Gen.choose(0, 1000)
    second <- Gen.choose(0, 1000)
    third  <- Gen.choose(0, 1000)
  } yield Operation(kind, first, second, third)

  property("a capability is revoked by exactly the revocations of capabilities in its authorization chain") {
    forAll(Gen.sized(size => Gen.listOfN(size, operation))) { operations =>
      val model = Model()
      operations.foreach {
        case Operation(0, capability, holder, parents)  => model.delegate(capability, holder, parents)
        case Operation(1, capability, _, parents)       => model.write(capability, parents)
        case Operation(2, capability, revoker, parents) => model.revokeCapability(capability, revoker, parents)
        case Operation(_, delta, _, parents)            => model.revokeDelta(delta, parents)
      }

      model.capabilityOrder.foreach { capability =>
        assertEquals(model.graph.revocations(capability), model.expectedRevocations(capability), capability)
      }
      // Only capabilities are ever revoked, revoked delta events are not recorded
      assert(model.graph.revocationCache.keySet.subsetOf(model.capabilityOrder.toSet))
    }
  }

  // --- deterministic cases ---

  /** Builds a chain of `length` delegations, starting at `from`, held by `holder` and delegated by `delegator` */
  private def delegationChain(
      graph: AuthzEventGraph,
      from: Hash,
      delegator: (PublicIdentity, PrivateIdentity),
      length: Int
  ): (AuthzEventGraph, Vector[(Hash, (PublicIdentity, PrivateIdentity))]) =
    (0 until length).foldLeft((graph, Vector.empty[(Hash, (PublicIdentity, PrivateIdentity))])) {
      case ((graph, links), _) =>
        val (authorization, (author, key)) = links.lastOption.getOrElse(from -> delegator)
        val holder                         = newIdentity()
        val delegation                     =
          buildEvent(Capability(holder._1, PermissionTree.allow, PermissionTree.allow), author, key, graph.heads, authorization)
        (receiveOrFail(graph, delegation), links :+ (delegation.hash -> holder))
    }

  test("revoking the genesis revokes every capability delegated from it") {
    val (root, rootKey)   = newIdentity()
    val genesis           = buildGenesis(root, rootKey)
    val graph0            = receiveOrFail(AuthzEventGraph(genesis.hash), genesis)
    val (graph1, chainA)  = delegationChain(graph0, genesis.hash, (root, rootKey), 3)
    val (graph2, branchB) = delegationChain(graph1, chainA(0)._1, chainA(0)._2, 2)

    val revocation = buildEvent(Revocation(genesis.hash), root, rootKey, graph2.heads, genesis.hash)
    val graph3     = receiveOrFail(graph2, revocation)

    (genesis.hash +: (chainA ++ branchB).map(_._1)).foreach { capability =>
      assertEquals(graph3.revocations(capability), Set(revocation.hash))
    }
  }

  test("revoking the middle of a chain revokes the links below it and their branches, but nothing above or beside") {
    // genesis -> c0 -> c1 -> c2 -> c3 -> c4, c1 -> s0 (sibling of c2), c2 -> t0 -> t1 (below c2)
    val (graph, root, rootKey, genesis) = freshGraph()
    val (graph1, chain)                 = delegationChain(graph, genesis.hash, (root, rootKey), 5)
    val (graph2, sibling)               = delegationChain(graph1, chain(1)._1, chain(1)._2, 1)
    val (graph3, below)                 = delegationChain(graph2, chain(2)._1, chain(2)._2, 2)

    // c1's holder revokes c2, using c1
    val (holder1, holder1Key) = chain(1)._2
    val revocation            = buildEvent(Revocation(chain(2)._1), holder1, holder1Key, graph3.heads, chain(1)._1)
    val graph4                = receiveOrFail(graph3, revocation)

    val revoked    = Seq(chain(2), chain(3), chain(4), below(0), below(1)).map(_._1)
    val notRevoked = Seq(genesis.hash, chain(0)._1, chain(1)._1, sibling(0)._1)
    revoked.foreach(capability => assertEquals(graph4.revocations(capability), Set(revocation.hash)))
    notRevoked.foreach(capability => assertEquals(graph4.revocations(capability), Set.empty[Hash]))
    assertEquals(graph4.revocationCache.keySet, revoked.toSet)
  }

  test("revoking a link of a deep chain revokes exactly the links from it to the end") {
    val (graph, root, rootKey, genesis) = freshGraph()
    val (graph1, chain)                 = delegationChain(graph, genesis.hash, (root, rootKey), 200)

    val revocation = buildEvent(Revocation(chain(100)._1), root, rootKey, graph1.heads, genesis.hash)
    val graph2     = receiveOrFail(graph1, revocation)

    chain.zipWithIndex.foreach { case ((capability, _), index) =>
      val expected = if index >= 100 then Set(revocation.hash) else Set.empty[Hash]
      assertEquals(graph2.revocations(capability), expected, s"link $index")
    }
  }

  test("a revocation of a delta event is accepted, but revokes no capability") {
    val (graph, root, rootKey, genesis) = freshGraph()
    val (graph1, chain)                 = delegationChain(graph, genesis.hash, (root, rootKey), 2)
    val (holder, holderKey)             = chain(1)._2
    val delta                           =
      buildEvent(DeltaCommitment(Hash.compute("delta".getBytes)), holder, holderKey, graph1.heads, chain(1)._1)
    val graph2 = receiveOrFail(graph1, delta)

    val revocation = buildEvent(Revocation(delta.hash), root, rootKey, graph2.heads, genesis.hash)
    val graph3     = receiveOrFail(graph2, revocation)

    assert(graph3.events.contains(revocation.hash))
    assertEquals(graph3.revocationCache, graph2.revocationCache)
    (genesis.hash +: chain.map(_._1)).foreach(capability => assertEquals(graph3.revocations(capability), Set.empty[Hash]))
  }
}
