package ex2026calendar.view



//package lofi_acl.calendar.view
//
////import PermissionTreePane.{ExpensePermCheckBoxes, ExpensePermEntryCheckBoxes, wiredReadWriteCheckboxes}
//import lofi_acl.calendar.Calendar
//import lofi_acl.calendar.Calendar
//import rdts.filters.Permission.{ALLOW, PARTIAL}
//import rdts.filters.{Filter, PermissionTree}
//import scalafx.beans.property.BooleanProperty
//import scalafx.geometry.{Insets, Pos}
//import scalafx.scene.control.{CheckBox, ContentDisplay, Label}
//import scalafx.scene.layout.GridPane
//import scalafx.scene.text.Text
//
//class PermissionTreePane(
//                          rdt: Calendar,
//                          localReadPerm: PermissionTree,
//                          localWritePerm: PermissionTree
//                        ) extends GridPane {
//
//  private var curRowIdx = 0
//  vgap = 5
//  hgap = 5
//  padding = Insets(10)
//  alignment = Pos.Center
//
//  private val globalReadCheckBox  = CheckBox()
//  private val globalWriteCheckBox = CheckBox()
//  globalWriteCheckBox.selected.onChange((_, prev, cur) =>
//    globalReadCheckBox.selected = cur
//    globalReadCheckBox.disable = cur
//  )
//
//  def selectionToPermissions(using filter: Filter[Calendar]): (PermissionTree, PermissionTree) = {
//    extension (permissionTree: PermissionTree)
//      private def allowIfSelected(checkBox: CheckBox, paths: String*): PermissionTree =
//        if checkBox.isSelected then permissionTree.merge(PermissionTree.fromPathSet(paths.toSet))
//        else permissionTree
//
//    var read = if globalReadCheckBox.isSelected then PermissionTree.allow else PermissionTree.empty
//    var write = if globalWriteCheckBox.isSelected then PermissionTree.allow else PermissionTree.empty
//
//    read = read
//      .allowIfSelected(titleReadCheckBox, "title")
//      .allowIfSelected(bucketListReadCheckBox, "bucketList")
//
//    write = write
//      .allowIfSelected(titleWriteCheckBox, "title")
//      .allowIfSelected(bucketListWriteCheckBox, "bucketList")
//
////    val bucketListReadEntries = bucketListEntryCheckBoxes.flatMap { case (id, (_, entryRead, _)) =>
////      if entryRead.isSelected then Some(id -> PermissionTree.allow) else None
//    }
//    if bucketListReadEntries.nonEmpty then
//      read = read.merge(PermissionTree(
//        PARTIAL,
//        Map("bucketList" -> PermissionTree(
//          PARTIAL,
//          Map(
//            "inner" -> PermissionTree(PARTIAL, bucketListReadEntries),
//            "removed" -> PermissionTree.allow,
//          )
//        ))
//      ))
//
//    // Bucket list entries
//    bucketListEntryCheckBoxes.flatMap { case (id, (_, _, entryWrite)) =>
//      if entryWrite.isSelected then Some(id -> PermissionTree.allow) else None
//    } match
//      case entries if entries.nonEmpty =>
//        write = write.merge(PermissionTree(
//          PARTIAL,
//          Map("bucketList" -> PermissionTree(
//            PARTIAL,
//            Map(
//              "inner" -> PermissionTree(PARTIAL, entries),
//              "removed" -> PermissionTree.allow
//            )
//          ))
//        ))
//      case _ =>
//
//    inline def expenseWildcardSubPermissionTree(field: String): IArray[String] =
//      IArray(s"expenses.inner.*.value.$field", "expenses.inner.*.dots", "expenses.removed")
//
//    // Expenses wildcard
//    read = read
//      .allowIfSelected(expensesParentCheckBoxes.read, "expenses")
//      .allowIfSelected(expensesParentCheckBoxes.descriptionRead, expenseWildcardSubPermissionTree("description") *)
//      .allowIfSelected(expensesParentCheckBoxes.amountRead, expenseWildcardSubPermissionTree("amount") *)
//      .allowIfSelected(expensesParentCheckBoxes.commentRead, expenseWildcardSubPermissionTree("comment") *)
//
//    write = write
//      .allowIfSelected(expensesParentCheckBoxes.write, "expenses")
//      .allowIfSelected(expensesParentCheckBoxes.descriptionWrite, expenseWildcardSubPermissionTree("description") *)
//      .allowIfSelected(expensesParentCheckBoxes.amountWrite, expenseWildcardSubPermissionTree("amount") *)
//      .allowIfSelected(expensesParentCheckBoxes.commentWrite, expenseWildcardSubPermissionTree("comment") *)
//
//    // Specific expense entries
//    val expenseEntryReadPerms = expenseEntryCheckBoxes.map { case (id, boxes) =>
//      id -> PermissionTree.empty
//        .allowIfSelected(boxes.descriptionRead, "value.description", "dots")
//        .allowIfSelected(boxes.amountRead, "value.amount", "dots")
//        .allowIfSelected(boxes.commentRead, "value.comment", "dots")
//    }.filterNot(_._2.isEmpty)
//    if expenseEntryReadPerms.nonEmpty then
//      read = read.merge(PermissionTree(
//        PARTIAL,
//        Map("expenses" -> PermissionTree(
//          PARTIAL,
//          Map(
//            "inner" -> PermissionTree(PARTIAL, expenseEntryReadPerms),
//            "removed" -> PermissionTree.allow
//          )
//        ))
//      ))
//
//    val expenseEntryWritePerms = expenseEntryCheckBoxes.map { case (id, boxes) =>
//      id -> PermissionTree.empty
//        .allowIfSelected(boxes.descriptionWrite, "value.description", "dots")
//        .allowIfSelected(boxes.amountWrite, "value.amount", "dots")
//        .allowIfSelected(boxes.commentWrite, "value.comment", "dots")
//    }.filterNot(_._2.isEmpty)
//    if expenseEntryWritePerms.nonEmpty then
//      write = write.merge(PermissionTree(
//        PARTIAL,
//        Map("expenses" -> PermissionTree(
//          PARTIAL,
//          Map(
//            "inner" -> PermissionTree(PARTIAL, expenseEntryWritePerms),
//            "removed" -> PermissionTree.allow
//          )
//        ))
//      ))
//
//    filter.validatePermissionTree(read)
//    read = filter.minimizePermissionTree(read)
//    filter.validatePermissionTree(write)
//    write = filter.minimizePermissionTree(write)
//    println(s"Read: ${read.toPathStringSet}")
//    println(s"Write: ${write.toPathStringSet}")
//    (read, write)
//  }
//}
