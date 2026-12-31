/*
 * Copyright (c) 2022 FinancialForce.com, inc. All rights reserved
 */
package com.nawforce.apexlink.rpc

import com.nawforce.pkgforce.path.Location
import upickle.default.{macroRW, ReadWriter => RW}

case class TargetLocation(targetPath: String, range: Location)

object TargetLocation {
  implicit val rw: RW[TargetLocation] = macroRW
}
