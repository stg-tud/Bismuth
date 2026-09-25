package ex2026calendar


enum Role:
  case Owner, Editor, Viewer

object Role:
  def level(r: Role): Int = r match {
    case Owner => 1
    case Editor => 2
    case Viewer => 3
  }
  def level(r: Option[Role]): Int = r.fold(0)(level)


