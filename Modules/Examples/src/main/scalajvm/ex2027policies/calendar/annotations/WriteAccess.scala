package ex2027policies.calendar.annotations

import scala.annotation.StaticAnnotation

class WriteAccess (resource: String, roles: Array[String]) extends StaticAnnotation
