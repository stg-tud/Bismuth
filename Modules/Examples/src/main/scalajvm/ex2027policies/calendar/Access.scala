package ex2027policies.calendar

import rdts.base.{Bottom, Lattice}

/** String IDs are immutable once inserted into an observed-remove map. */
given Bottom[String]  = Bottom.provide("")
given Lattice[String] = Lattice.assertEquals

/** Roles are deliberately a closed enum; add cases here when the application needs more roles. */
enum Role:
    case Owner, Editor, Viewer

object Role:
    given Bottom[Role]  = Bottom.provide(Role.Owner)
    given Lattice[Role] = (left, right) => if left.ordinal >= right.ordinal then left else right

/** Permissions cover reading and writing each kind of calendar data. */
enum Permission:
    case ReadCalendar, WriteCalendar
    case ReadAppointments, WriteAppointments
    case ReadMembers, WriteMembers
    case ReadPolicies, WritePolicies

object Permission:
    given Bottom[Permission]  = Bottom.provide(Permission.ReadCalendar)
    given Lattice[Permission] = (left, right) => if left.ordinal >= right.ordinal then left else right

case class User(id: String, role: Role) derives Lattice, Bottom

case class Policy(role: Role, permissions: Set[Permission]) derives Lattice, Bottom
