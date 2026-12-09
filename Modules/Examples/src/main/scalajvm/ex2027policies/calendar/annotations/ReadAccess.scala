package ex2027policies.calendar.annotations

import scala.annotation.StaticAnnotation

// idk if it works on runtine
class ReadAccess(resource: String, roles: Array[String]) extends StaticAnnotation
