package ex2027calendar.annotations

import scala.annotation.StaticAnnotation

class WriteAccess (resource: String, roles: Array[String]) extends StaticAnnotation
