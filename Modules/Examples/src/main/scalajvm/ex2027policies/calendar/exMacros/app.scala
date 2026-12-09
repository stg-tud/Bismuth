package ex2027policies.calendar.exMacros

// ── A class with annotated methods ─────────────────────────────────
// These annotations are defined in macros.scala. At compile time,
// the extractAnnotations macro will inspect them.

class UserService:
  @route("/users")
  @method("GET")
  @description("List all users")
  def listUsers(): Unit = ???

  @route("/users")
  @method("POST")
  @description("Create a new user")
  @deprecated("Use createUserV2 instead")
  def createUser(): Unit = ???

  @route("/users/{id}")
  @method("GET")
  @method("DELETE")
  @description("Get or delete a user by ID")
  def getUser(id: Int): Unit = ???

  def plainMethod(): Unit = ??? // no annotations

// ── Main entry point ──────────────────────────────────────────────
// The call to extractAnnotations[UserService] is expanded at compile
// time into literal code that constructs the List[MethodInfo].

@main def run(): Unit =
  println("=== Extracted Annotations ===")
  val infos = extractAnnotations[UserService]
  infos.foreach { info =>
    println(s"\nMethod: ${info.name}")
    println(s"  Route:       ${info.route.getOrElse("(none)")}")
    println(s"  HTTP methods: ${if info.methods.isEmpty then "(none)" else info.methods.mkString(", ")}")
    println(s"  Description: ${info.description.getOrElse("(none)")}")
    info.deprecationReason match
      case Some(reason) => println(s"  ⚠ Deprecated: $reason")
      case None => if info.isDeprecated then println("  ⚠ Deprecated")
    println(s"  Raw annotations: ${info.rawAnnotations.mkString(", ")}")
  }
