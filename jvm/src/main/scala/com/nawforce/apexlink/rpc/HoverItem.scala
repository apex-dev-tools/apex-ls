/*
 * Copyright (c) 2023 Certinia Inc. All rights reserved
 */
package com.nawforce.apexlink.rpc

import com.nawforce.pkgforce.path.Location
import upickle.default.{macroRW, ReadWriter => RW}

case class HoverItem(
  content: Option[String],
  location: Option[Location],
  kind: Option[String] = None
)

object HoverItem {
  implicit val rw: RW[HoverItem] = macroRW
}
