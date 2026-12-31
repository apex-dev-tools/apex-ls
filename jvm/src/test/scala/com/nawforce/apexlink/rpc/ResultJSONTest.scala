/*
 Copyright (c) 2026 Kevin Jones, All rights reserved.
 Redistribution and use in source and binary forms, with or without
 modification, are permitted provided that the following conditions
 are met:
 1. Redistributions of source code must retain the above copyright
    notice, this list of conditions and the following disclaimer.
 2. Redistributions in binary form must reproduce the above copyright
    notice, this list of conditions and the following disclaimer in the
    documentation and/or other materials provided with the distribution.
 3. The name of the author may not be used to endorse or promote products
    derived from this software without specific prior written permission.
 */
package com.nawforce.apexlink.rpc

import com.nawforce.pkgforce.names.{Name, TypeIdentifier, TypeName}
import com.nawforce.pkgforce.path.Location
import org.scalatest.funsuite.AnyFunSuite
import upickle.default.{read, write}

/** Tests of the JSON form of the types returned by the Org API. */
class ResultJSONTest extends AnyFunSuite {

  test("Locations retain exact four-field ranges") {
    val link = LocationLink(
      Location.point(1, 2),
      "/CustomLabels.labels",
      Location.span(3, 4, 8, 13),
      Location.wholeLine(5)
    )

    val json = ujson.read(write(link))
    Seq("origin", "target", "targetSelection").foreach { field =>
      assert(json(field).obj.keySet == Set("startLine", "startPosition", "endLine", "endPosition"))
    }
    assert(read[LocationLink](json.render()) == link)
  }

  test("Optional values are written as arrays") {
    val hover = HoverItem(Some("content"), None, Some("markdown"))
    val json  = ujson.read(write(hover))
    assert(
      json == ujson.Obj(
        "content"  -> Seq("content"),
        "location" -> Seq.empty[String],
        "kind"     -> Seq("markdown")
      )
    )
    assert(read[HoverItem](json.render()) == hover)
  }

  test("Dependency graphs can be written and read back") {
    val typeId =
      TypeIdentifier(Some(Name("ns")), TypeName(Name("Foo"), Nil, Some(TypeName(Name("ns")))))
    val node = DependencyNode(
      typeId,
      10,
      "class",
      1,
      Some(5),
      isEntryPoint = true,
      Array(typeId),
      Array(),
      Array()
    )
    val graph = DependencyGraph(Array(node), Array(DependencyLink(0, 0, "uses")))

    val json = ujson.read(write(graph))
    assert(json("nodeData")(0)("maxDependencyCount") == ujson.Arr(5))
    assert(json("nodeData")(0)("identifier")("namespace") == ujson.Arr(ujson.Obj("value" -> "ns")))

    val result = read[DependencyGraph](json.render())
    assert(result.nodeData.toSeq == graph.nodeData.toSeq)
    assert(result.linkData.toSeq == graph.linkData.toSeq)
  }
}
