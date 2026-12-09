package ex2027policies.calendar.exMacros

import scala.annotation.StaticAnnotation
import scala.quoted.*

// ── 1. Define static annotations ──────────────────────────────────

class route(path: String) extends StaticAnnotation
class method(name: String) extends StaticAnnotation
class description(text: String) extends StaticAnnotation
class deprecated(reason: String) extends StaticAnnotation

// ── 2. Runtime data structure for extracted info ───────────────────

case class MethodInfo(
                       name: String,
                       route: Option[String],
                       methods: List[String],
                       description: Option[String],
                       isDeprecated: Boolean,
                       deprecationReason: Option[String],
                       rawAnnotations: List[String]
                     )

// ── 3. Macro entry point ──────────────────────────────────────────

// inline + ${ ... } triggers macro expansion at compile time
inline def extractAnnotations[T]: List[MethodInfo] = ${ extractAnnotationsImpl[T] }

// The macro implementation runs at compile time. Quotes gives us access
// to the full compiler AST (quotes.reflect.*).
def extractAnnotationsImpl[T: Type](using Quotes): Expr[List[MethodInfo]] =
  import quotes.reflect.*
  //   ^-- brings in Tree, Symbol, Term, Apply, Literal, StringConstant, etc.

  // Get the Symbol for type T (e.g. UserService)
  val typeSym = TypeRepr.of[T].typeSymbol

  // declaredMethods returns all methods directly declared in the class
  // (not inherited). We filter out the constructor itself.
  val methods = typeSym.declaredMethods.filterNot(_.isClassConstructor)

  // For each method symbol, inspect its annotations
  val methodInfos = methods.map { method =>
    val name = method.name

    // method.annotations returns a List[Term] — each annotation is
    // represented as an AST term. We parse them below.
    val annots = method.annotations

    // Helper: extract a String argument from annotation trees.
    // An annotation like @route("/users") is represented as:
    //   Apply(Select(New(<route>), <init>), List(Literal(StringConstant("/users"))))
    def stringArg(annot: Term): Option[String] = annot match
      case Apply(Select(New(_), _), List(Literal(StringConstant(value)))) => Some(value)
      case _ => None

    // Find specific annotations by their type name
    val routeOpt    = annots.find(_.tpe.typeSymbol.name == "route").flatMap(stringArg)
    val methodsList = annots.collect {
      case a if a.tpe.typeSymbol.name == "method" => stringArg(a)
    }.flatten
    val descOpt     = annots.find(_.tpe.typeSymbol.name == "description").flatMap(stringArg)
    val depAnnot    = annots.find(_.tpe.typeSymbol.name == "deprecated")
    val depReason   = depAnnot.flatMap(stringArg)

    // Also grab the fully-qualified name of each annotation type
    val rawNames = annots.map(_.tpe.typeSymbol.fullName)

    // Build an Expr[MethodInfo] — this is a compile-time value that
    // will be spliced into the generated code at the call site.
    // The ${ ... } splices are evaluated at compile time; the resulting
    // expression becomes literal code at the macro call site.
    '{
      MethodInfo(
        name = ${ Expr(name) },
        route = ${ Expr(routeOpt) },
        methods = ${ Expr(methodsList) },
        description = ${ Expr(descOpt) },
        isDeprecated = ${ Expr(depAnnot.isDefined) },
        deprecationReason = ${ Expr(depReason) },
        rawAnnotations = ${ Expr(rawNames) }
      )
    }
  }

  // Wrap the list into a single Expr[List[MethodInfo]]
  Expr.ofList(methodInfos.toList)
