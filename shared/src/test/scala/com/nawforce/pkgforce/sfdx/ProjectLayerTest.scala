/*
 Copyright (c) 2019 Kevin Jones, All rights reserved.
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
package com.nawforce.pkgforce.sfdx

import com.nawforce.pkgforce.diagnostics
import com.nawforce.pkgforce.diagnostics._
import com.nawforce.pkgforce.names.Name
import com.nawforce.pkgforce.path.{Location, PathLike}
import com.nawforce.pkgforce.workspace.{ModuleLayer, NamespaceLayer}
import com.nawforce.runtime.FileSystemHelper
import com.nawforce.runtime.platform.Path
import org.scalatest.BeforeAndAfter
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.ArraySeq

class ProjectLayerTest extends AnyFunSuite with BeforeAndAfter with Matchers {

  private var logger: IssueLogger = _

  before {
    logger = new IssueLogger()
  }

  test("Empty packageDirectories") {
    FileSystemHelper.run(Map("sfdx-project.json" -> "{ \"packageDirectories\": []}")) {
      root: PathLike =>
        val project = SFDXProject(root, logger)
        assert(logger.issues.isEmpty)
        assert(project.nonEmpty)
        assert(project.get.layers(logger).isEmpty)
        assert(project.get.metadataGlobs.isEmpty)
        assert(
          logger.issues == ArraySeq(
            Issue(
              root.join("sfdx-project.json"),
              diagnostics.Diagnostic(
                ERROR_CATEGORY,
                Location(1, 24),
                "packageDirectories must have at least one entry"
              )
            )
          )
        )
    }
  }

  test("Single packageDirectory") {
    FileSystemHelper.run(
      Map("sfdx-project.json" -> "{ \"packageDirectories\": [{\"path\": \"foo\"}]}")
    ) { root: PathLike =>
      val project = SFDXProject(root, logger)
      assert(logger.issues.isEmpty)
      assert(project.nonEmpty)

      val dir = "foo"
      project.get.layers(logger) should matchPattern {
        case List(NamespaceLayer(None, false, List(ModuleLayer(projectPath, path, List(), false))))
            if projectPath == root && path == dir =>
      }

      assert(project.get.metadataGlobs.size == 1)
      assert(project.get.metadataGlobs.head.startsWith("foo/"))
    }
  }

  test("Dual packageDirectories") {
    FileSystemHelper.run(
      Map(
        "sfdx-project.json" -> "{ \"packageDirectories\": [{\"path\": \"foo\"}, {\"path\": \"bar\"}]}"
      )
    ) { root: PathLike =>
      val project = SFDXProject(root, logger)
      assert(logger.issues.isEmpty)
      assert(project.nonEmpty)

      val dir1 = "foo"
      val dir2 = "bar"
      project.get.layers(logger) should matchPattern {
        case List(
              NamespaceLayer(
                None,
                false,
                List(
                  ModuleLayer(projectPath1, path1, List(), false),
                  ModuleLayer(projectPath2, path2, List(), false)
                )
              )
            ) if projectPath1 == root && path1 == dir1 && projectPath2 == root && path2 == dir2 =>
      }

      assert(project.get.metadataGlobs.size == 2)
      assert(project.get.metadataGlobs.head.startsWith("foo/"))
      assert(project.get.metadataGlobs(1).startsWith("bar/"))
    }
  }

  test("Single packageDirectory with unpackagedMetadata") {
    FileSystemHelper.run(
      Map(
        "sfdx-project.json" -> "{ \"packageDirectories\": [{\"path\": \"foo\"}], \"plugins\": {\"unpackagedMetadata\": [\"bar\"]} }"
      )
    ) { root: PathLike =>
      val project = SFDXProject(root, logger)
      assert(logger.issues.isEmpty)
      assert(project.nonEmpty)

      val dir1 = "foo"
      val dir2 = "bar"
      project.get.layers(logger) should matchPattern {
        case List(
              NamespaceLayer(
                None,
                false,
                List(
                  ModuleLayer(projectPath1, path1, List(), false),
                  ModuleLayer(projectPath2, path2, List(), true)
                )
              )
            ) if projectPath1 == root && path1 == dir1 && projectPath2 == root && path2 == dir2 =>
      }

      assert(project.get.metadataGlobs.size == 2)
      assert(project.get.metadataGlobs.head.startsWith("foo/"))
      assert(project.get.metadataGlobs(1).startsWith("bar/"))
    }
  }

  test("Single packageDirectory with additionalNamespaces") {
    FileSystemHelper.run(
      Map(
        "sfdx-project.json" -> "{ \"packageDirectories\": [{\"path\": \"foo\"}], \"plugins\": {\"additionalNamespaces\": [\"ns1\"]} }"
      )
    ) { root: PathLike =>
      val project = SFDXProject(root, logger)
      assert(logger.issues.isEmpty)
      assert(project.nonEmpty)

      val dir1 = ".apexlink/gulp/ns1"
      val dir2 = "foo"
      project.get.layers(logger) should matchPattern {
        case List(
              NamespaceLayer(
                Some(Name("ns1")),
                true,
                List(ModuleLayer(projectPath1, path1, List(), false))
              ),
              NamespaceLayer(None, false, List(ModuleLayer(projectPath2, path2, List(), false)))
            ) if projectPath1 == root && path1 == dir1 && projectPath2 == root && path2 == dir2 =>
      }

      assert(project.get.metadataGlobs.size == 2)
      assert(project.get.metadataGlobs.head.startsWith("foo/"))
      assert(project.get.metadataGlobs(1).startsWith(".apexlink/gulp/ns1/"))
    }
  }

  test("Single packageDirectory with unmanaged additionalNamespaces") {
    FileSystemHelper.run(
      Map(
        "sfdx-project.json" -> "{ \"packageDirectories\": [{\"path\": \"foo\"}], \"plugins\": {\"additionalNamespaces\": [\"unmanaged\"]} }"
      )
    ) { root: PathLike =>
      val project = SFDXProject(root, logger)
      assert(logger.issues.isEmpty)
      assert(project.nonEmpty)

      val dir2 = "foo"
      project.get.layers(logger) should matchPattern {
        case List(
              NamespaceLayer(
                None,
                false,
                List(
                  ModuleLayer(projectPath1, ".apexlink/gulp/unmanaged", List(), false),
                  ModuleLayer(projectPath2, path2, List(), false)
                )
              )
            ) if projectPath1 == root && projectPath2 == root && path2 == dir2 =>
      }

      assert(project.get.metadataGlobs.size == 2)
      assert(project.get.metadataGlobs.head.startsWith("foo/"))
      assert(project.get.metadataGlobs(1).startsWith(".apexlink/gulp/unmanaged/"))
    }
  }

  test("Single packageDirectory, named without version") {
    FileSystemHelper.run(
      Map(
        "sfdx-project.json" -> "{ \"packageDirectories\": [{\"package\": \"name\", \"path\": \"foo\"}]}"
      )
    ) { root: PathLike =>
      val project = SFDXProject(root, logger)
      assert(logger.issues.isEmpty)
      assert(project.nonEmpty)

      val dir = "foo"
      project.get.layers(logger) should matchPattern {
        case List(NamespaceLayer(None, false, List(ModuleLayer(projectPath, path, List(), false))))
            if projectPath == root && path == dir =>
      }

      assert(
        logger.issues == ArraySeq(
          Issue(
            root.join("sfdx-project.json"),
            Diagnostic(
              ERROR_CATEGORY,
              Location(1, 25),
              "Package 'name' should have a versionNumber"
            )
          )
        )
      )

      assert(project.get.metadataGlobs.size == 1)
      assert(project.get.metadataGlobs.head.startsWith("foo/"))
    }
  }

  test("Single packageDirectory, named with version") {
    FileSystemHelper.run(
      Map(
        "sfdx-project.json" -> "{ \"packageDirectories\": [{\"package\": \"name\", \"versionNumber\": \"1.2.3.4\", \"path\": \"foo\"}]}"
      )
    ) { root: PathLike =>
      val project = SFDXProject(root, logger)
      assert(logger.issues.isEmpty)
      assert(project.nonEmpty)

      val dir = "foo"
      project.get.layers(logger) should matchPattern {
        case List(NamespaceLayer(None, false, List(ModuleLayer(projectPath, path, List(), false))))
            if projectPath == root && path == dir =>
      }

      assert(project.get.metadataGlobs.size == 1)
      assert(project.get.metadataGlobs.head.startsWith("foo/"))
    }
  }

  test("Dual packageDirectories, independent") {
    FileSystemHelper.run(
      Map(
        "sfdx-project.json" ->
          """{
          |  "packageDirectories": [
          |    { "package": "first", "versionNumber": "1.2.3.4", "path": "foo"},
          |    { "package": "second", "versionNumber": "4.5.6.7", "path": "bar"}
          |  ]
          |}
          |""".stripMargin
      )
    ) { root: PathLike =>
      val project = SFDXProject(root, logger)
      assert(logger.issues.isEmpty)
      assert(project.nonEmpty)

      val dir1 = "foo"
      val dir2 = "bar"
      project.get.layers(logger) should matchPattern {
        case List(
              NamespaceLayer(
                None,
                false,
                List(
                  ModuleLayer(projectPath1, path1, List(), false),
                  ModuleLayer(projectPath2, path2, List(), false)
                )
              )
            ) if projectPath1 == root && path1 == dir1 && projectPath2 == root && path2 == dir2 =>
      }

      assert(project.get.metadataGlobs.size == 2)
      assert(project.get.metadataGlobs.head.startsWith("foo/"))
      assert(project.get.metadataGlobs(1).startsWith("bar/"))
    }
  }

  test("Dual packageDirectories, dependent, matching version") {
    FileSystemHelper.run(
      Map(
        "sfdx-project.json" ->
          """{
          |  "packageDirectories": [
          |    { "package": "first", "versionNumber": "1.2.3.4", "path": "foo"},
          |    { "package": "second", "versionNumber": "4.5.6.7", "path": "bar",
          |      "dependencies": [
          |        {"package": "first", "versionNumber": "1.2.3.4" }
          |      ]
          |    }
          |  ]
          |}
          |""".stripMargin
      )
    ) { root: PathLike =>
      val project = SFDXProject(root, logger)
      assert(logger.issues.isEmpty)
      assert(project.nonEmpty)

      val dir1 = "foo"
      val dir2 = "bar"
      project.get.layers(logger) should matchPattern {
        case List(
              NamespaceLayer(
                None,
                false,
                List(
                  ModuleLayer(projectPath1, path1, List(), false),
                  ModuleLayer(
                    projectPath2,
                    path2,
                    List(ModuleLayer(projectPath3, path3, List(), false)),
                    false
                  )
                )
              )
            )
            if path1 == dir1 && path2 == dir2 && path3 == dir1 && projectPath1 == root && projectPath2 == root && projectPath3 == root =>
      }

      assert(project.get.metadataGlobs.size == 2)
      assert(project.get.metadataGlobs.head.startsWith("foo/"))
      assert(project.get.metadataGlobs(1).startsWith("bar/"))
    }
  }

  test("Dual packageDirectories, dependent, mismatched version") {
    FileSystemHelper.run(
      Map(
        "sfdx-project.json" ->
          """{
          |  "packageDirectories": [
          |    { "package": "first", "versionNumber": "1.2.3.4", "path": "foo"},
          |    { "package": "second", "versionNumber": "4.5.6.7", "path": "bar",
          |      "dependencies": [
          |        {"package": "first", "versionNumber": "1.2.3.5" }
          |      ]
          |    }
          |  ]
          |}
          |""".stripMargin
      )
    ) { root: PathLike =>
      val project = SFDXProject(root, logger)
      assert(logger.issues.isEmpty)
      assert(project.nonEmpty)

      val dir1 = "foo"
      val dir2 = "bar"
      project.get.layers(logger) should matchPattern {
        case List(
              NamespaceLayer(
                None,
                false,
                List(
                  ModuleLayer(projectPath1, path1, List(), false),
                  ModuleLayer(
                    projectPath2,
                    path2,
                    List(ModuleLayer(projectPath3, path3, List(), false)),
                    false
                  )
                )
              )
            )
            if path1 == dir1 && path2 == dir2 && path3 == dir1 && projectPath1 == root && projectPath2 == root && projectPath3 == root =>
      }

      assert(
        logger.issues == ArraySeq(
          Issue(
            root.join("sfdx-project.json"),
            diagnostics.Diagnostic(
              WARNING_CATEGORY,
              Location(6, 8),
              "Dependency version '1.2.3.5' for 'first' is not compatible with '1.2.3.4'"
            )
          )
        )
      )

      assert(project.get.metadataGlobs.size == 2)
      assert(project.get.metadataGlobs.head.startsWith("foo/"))
      assert(project.get.metadataGlobs(1).startsWith("bar/"))
    }
  }

  test("Dual packageDirectories, dependent, next & latest version") {
    FileSystemHelper.run(
      Map(
        "sfdx-project.json" ->
          """{
          |  "packageDirectories": [
          |    { "package": "first", "versionNumber": "1.2.3.NEXT", "path": "foo"},
          |    { "package": "second", "versionNumber": "4.5.6.7", "path": "bar",
          |      "dependencies": [
          |        {"package": "first", "versionNumber": "1.2.3.LATEST" }
          |      ]
          |    }
          |  ]
          |}
          |""".stripMargin
      )
    ) { root: PathLike =>
      val project = SFDXProject(root, logger)
      assert(logger.issues.isEmpty)
      assert(project.nonEmpty)

      val dir1 = "foo"
      val dir2 = "bar"
      project.get.layers(logger) should matchPattern {
        case List(
              NamespaceLayer(
                None,
                false,
                List(
                  ModuleLayer(projectPath1, path1, List(), false),
                  ModuleLayer(
                    projectPath2,
                    path2,
                    List(ModuleLayer(projectPath3, path3, List(), false)),
                    false
                  )
                )
              )
            )
            if path1 == dir1 && path2 == dir2 && path3 == dir1 && projectPath1 == root && projectPath2 == root && projectPath3 == root =>
      }

      assert(project.get.metadataGlobs.size == 2)
      assert(project.get.metadataGlobs.head.startsWith("foo/"))
      assert(project.get.metadataGlobs(1).startsWith("bar/"))
    }
  }

  test("Single packageDirectory with external ghosted package") {
    FileSystemHelper.run(
      Map(
        "sfdx-project.json" ->
          """{
          |  "packageDirectories": [
          |    { "package": "first", "versionNumber": "1.2.3.4", "path": "foo"}
          |  ],
          |  "plugins": {
          |    "dependencies": [
          |       {"namespace": "ext"}
          |    ]
          |  }
          |}
          |""".stripMargin
      )
    ) { root: PathLike =>
      val project = SFDXProject(root, logger)
      assert(logger.issues.isEmpty)
      assert(project.nonEmpty)

      val dir1 = "foo"
      project.get.layers(logger) should matchPattern {
        case List(
              NamespaceLayer(Some(Name("ext")), false, List()),
              NamespaceLayer(None, false, List(ModuleLayer(projectPath, path1, List(), false)))
            ) if path1 == dir1 && projectPath == root =>
      }

      assert(project.get.metadataGlobs.size == 1)
      assert(project.get.metadataGlobs.head.startsWith("foo/"))
    }
  }

  test("Single packageDirectory with external MDAPI package") {
    FileSystemHelper.run(
      Map(
        "sfdx-project.json" ->
          """{
          |  "packageDirectories": [
          |    { "package": "first", "versionNumber": "1.2.3.4", "path": "foo"}
          |  ],
          |  "plugins": {
          |    "dependencies": [
          |       {"namespace": "ext", "path": "bar"}
          |    ]
          |  }
          |}
          |""".stripMargin
      )
    ) { root: PathLike =>
      val project = SFDXProject(root, logger)
      assert(logger.issues.isEmpty)
      assert(project.nonEmpty)

      val dir1 = "foo"
      project.get.layers(logger) should matchPattern {
        case List(
              NamespaceLayer(
                Some(Name("ext")),
                false,
                List(ModuleLayer(projectPath2, ".", Seq(), false))
              ),
              NamespaceLayer(None, false, List(ModuleLayer(projectPath1, path1, List(), false)))
            ) if path1 == dir1 && projectPath1 == root && projectPath2 == root.join("bar") =>
      }

      assert(project.get.metadataGlobs.size == 2)
      assert(project.get.metadataGlobs.head.startsWith("foo/"))
    }
  }

  test("Single packageDirectory with external SFDX package") {
    FileSystemHelper.run(
      Map(
        "sfdx-project.json" ->
          """{
          |  "packageDirectories": [
          |    { "package": "first", "versionNumber": "1.2.3.4", "path": "foo"}
          |  ],
          |  "plugins": {
          |    "dependencies": [
          |       {"path": "pkg"}
          |    ]
          |  }
          |}
          |""".stripMargin,
        "pkg/sfdx-project.json" ->
          """{
            |  "namespace": "pkg",
            |  "packageDirectories": [
            |    { "path": "bar"}
            |  ]
            |}
            |""".stripMargin
      )
    ) { root: PathLike =>
      val project = SFDXProject(root, logger)
      assert(logger.issues.isEmpty)
      assert(project.nonEmpty)

      val dir1 = "foo"
      project.get.layers(logger) should matchPattern {
        case List(
              NamespaceLayer(
                Some(Name("pkg")),
                false,
                List(ModuleLayer(projectPath2, "bar", Seq(), false))
              ),
              NamespaceLayer(None, false, List(ModuleLayer(projectPath1, path1, List(), false)))
            ) if path1 == dir1 && projectPath1 == root && projectPath2 == root.join("pkg") =>
      }

      assert(project.get.metadataGlobs.size == 2)
      assert(project.get.metadataGlobs.head.startsWith("foo/"))
      assert(project.get.metadataGlobs(1).startsWith(s"pkg${Path.separator}bar/"))
    }
  }

  test("Single packageDirectory with dual external package") {
    FileSystemHelper.run(
      Map(
        "sfdx-project.json" ->
          """{
          |  "packageDirectories": [
          |    { "package": "first", "versionNumber": "1.2.3.4", "path": "foo"}
          |  ],
          |  "plugins": {
          |    "dependencies": [
          |       {"namespace": "ext1", "path": "bar"},
          |       {"namespace": "ext2", "path": "baz"}
          |    ]
          |  }
          |}
          |""".stripMargin
      )
    ) { root: PathLike =>
      val project = SFDXProject(root, logger)
      assert(logger.issues.isEmpty)
      assert(project.nonEmpty)

      val dir1 = "foo"
      project.get.layers(logger) should matchPattern {
        case List(
              NamespaceLayer(
                Some(Name("ext1")),
                false,
                List(ModuleLayer(projectPath2, ".", Seq(), false))
              ),
              NamespaceLayer(
                Some(Name("ext2")),
                false,
                List(ModuleLayer(projectPath3, ".", Seq(), false))
              ),
              NamespaceLayer(None, false, List(ModuleLayer(projectPath1, path1, List(), false)))
            )
            if path1 == dir1 && projectPath1 == root &&
              projectPath2 == root.join("bar") && projectPath3 == root.join("baz") =>
      }

      assert(project.get.metadataGlobs.size == 3)
      assert(project.get.metadataGlobs.head.startsWith("foo/"))
      assert(project.get.metadataGlobs(1).startsWith("bar/"))
      assert(project.get.metadataGlobs(2).startsWith("baz/"))
    }
  }
}
