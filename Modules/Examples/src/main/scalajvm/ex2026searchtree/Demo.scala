package ex2026searchtree

import rdts.experiments.MerkleSearchTree
import rdts.experiments.MerkleSearchTree.{Empty, Hash, Node, Tree}

import scala.io.StdIn

/** Interactive demo: enter `key value` to insert/replace an entry, `-key` to remove one.
  * After each change, the tree is printed. Nodes that did not exist in the previous tree are marked with `*`.
  */
object Demo {
  given Ordering[String] = Ordering.String

  def main(args: Array[String]): Unit = {
    println("Commands: `<key> <value>` put, `-<key>` remove, `:q` quit")
    var tree = MerkleSearchTree.empty[String, String]
    var continue = true
    while continue do
        print("> ")
        Option(StdIn.readLine()).map(_.trim) match
            case None | Some(":q") => continue = false
            case Some("")          => ()
            case Some(line)        =>
              val previous = tree
              if line.startsWith("-") then tree = tree.remove(line.drop(1).trim)
              else
                  line.split("\\s+", 2) match
                      case Array(key, value) => tree = tree.put(key, value)
                      case _                 => println("expected `<key> <value>` or `-<key>`")
              println(visualize(tree, hashesOf(previous.root)))
  }

  def hashesOf(tree: Tree[String, String]): Set[Hash] = tree match
      case Empty                   => Set.empty
      case n: Node[String, String] => n.children.foldLeft(Set(n.hash))(_ ++ hashesOf(_))

  /** Renders the tree top-down. Children are interleaved with the keys they separate, empty children are omitted. */
  def visualize(tree: MerkleSearchTree[String, String], previous: Set[Hash]): String = {
    val sb = StringBuilder()
    sb ++= s"root ${tree.rootHash} (${tree.size} entries)\n"

    def nodeLabel(n: Node[String, String]): String =
      val marker = if previous.contains(n.hash) then " " else "*"
      s"$marker[L${n.level}] #${n.hash}"

    def render(t: Tree[String, String], prefix: String, isLast: Boolean): Unit = t match
        case Empty                   => ()
        case n: Node[String, String] =>
          sb ++= prefix ++ (if isLast then "└─" else "├─") ++ nodeLabel(n) ++ "\n"
          val childPrefix = prefix + (if isLast then "  " else "│ ")
          val items: Vector[Either[Tree[String, String], (String, String)]] =
            n.children.indices.toVector.flatMap { i =>
              val child = if n.children(i) == Empty then Vector.empty else Vector(Left(n.children(i)))
              val entry = if i < n.keys.size then Vector(Right(n.keys(i) -> n.values(i))) else Vector.empty
              child ++ entry
            }
          items.zipWithIndex.foreach { (item, idx) =>
            val last = idx == items.size - 1
            item match
                case Left(child)        => render(child, childPrefix, last)
                case Right((key, value)) =>
                  sb ++= childPrefix ++ (if last then "└─" else "├─") ++ s" $key = $value\n"
          }

    render(tree.root, "", isLast = true)
    sb.result()
  }
}
