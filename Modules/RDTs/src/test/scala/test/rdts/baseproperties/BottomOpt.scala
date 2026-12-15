package test.rdts.baseproperties

import rdts.base.Bottom

/** An optional [[Bottom]]: `Some` if the type has an instance, allows property checks for types without bottom. */
case class BottomOpt[A](maybeBottom: Option[Bottom[A]]):
    inline def withBottom[R](inline block: Bottom[A] ?=> R): Option[R] = maybeBottom match
        case Some(value) => Some(block(using value))
        case None        => None

object BottomOpt:
    inline def explicit[A, R](using inline bo: BottomOpt[A])(inline block: Bottom[A] => R): Option[R] =
      bo.withBottom(bo ?=> block(bo))

    inline given bottomOpt[A]: BottomOpt[A] =
      BottomOpt:
          scala.compiletime.summonFrom:
              case b: Bottom[A] => Some(b)
              case _            => None
