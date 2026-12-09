package ex2027policies.calendar.auth

enum Decision {
  case Allow
  case Deny(reason: String)
  case Pending(reason: String)
}

def authorize(tmp: String): Decision = tmp match {
  case _ => ???
}
