/*
 * Copyright (c) 2022 FinancialForce.com, inc. All rights reserved
 */
package com.nawforce.apexlink.rpc

import com.nawforce.pkgforce.path.Location
import upickle.default.{macroRW, ReadWriter => RW}

case class ClassTestItem(name: String, targetLocation: TargetLocation)

object ClassTestItem {
  implicit val rw: RW[ClassTestItem] = macroRW
}

case class MethodTestItem(methodName: String, className: String, targetLocation: TargetLocation)

object MethodTestItem {
  implicit val rw: RW[MethodTestItem] = macroRW
}
