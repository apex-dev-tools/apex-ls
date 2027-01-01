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

package com.nawforce.apexlink.api

import com.nawforce.apexlink.org.OPM.PackageImpl
import com.nawforce.apexlink.rpc.OpenOptions
import com.nawforce.apexlink.{ParserHelper, TestHelper}
import com.nawforce.pkgforce.diagnostics.LoggerOps.{DEBUG_LOGGING, NO_LOGGING}
import com.nawforce.pkgforce.diagnostics._
import com.nawforce.pkgforce.names.{Name, TypeIdentifier, TypeName}
import com.nawforce.pkgforce.path.{Location, PathLike}
import com.nawforce.runtime.FileSystemHelper
import com.nawforce.runtime.platform.{Environment, Path}
import org.scalatest.BeforeAndAfterEach
import org.scalatest.funsuite.AnyFunSuite

/** Tests of the Org API against the sample workspaces, opened from the real filesystem. */
class OrgTest extends AnyFunSuite with BeforeAndAfterEach with TestHelper {

  private val samplesDir: Path = {
    var dir = Path(".").join("samples")
    if (!dir.isDirectory) {
      dir = Path("..").join("samples")
    }
    assert(dir.isDirectory, s"Failed to locate samples from ${Path(".").toString}")
    dir
  }

  private def deleteDir(path: PathLike): Unit = {
    path.splitDirectoryEntries()._1.foreach(file => file.delete())
    path.splitDirectoryEntries()._2.foreach(dir => deleteDir(dir))
    path.delete()
  }

  override def beforeEach(): Unit = {
    ParserHelper.setParser()
  }

  private def namespaces(org: Org): Seq[String] =
    org.getPackages().flatMap(_.getNamespaces(withDependents = false)).toSeq

  private def errors(org: Org): Seq[String] =
    org.issues.issuesForFiles(null, false, 0).filter(_.isError).map(_.toString).toSeq

  private def identifier(name: String): TypeIdentifier =
    TypeIdentifier(None, TypeName(Name(name)))

  /** Run with the process-wide settings that OpenOptions can change restored afterwards. */
  private def withSettingsRestored[T](op: => T): T = {
    val parser    = ServerOps.getCurrentParser
    val indexer   = ServerOps.getIndexerConfiguration
    val autoFlush = ServerOps.isAutoFlushEnabled
    val cacheDir  = Environment.getCacheDirOverride
    val logger    = LoggerOps.setLogger(new TestNullLogger())
    try {
      op
    } finally {
      LoggerOps.setLoggingLevel(NO_LOGGING)
      LoggerOps.setLogger(logger)
      ServerOps.setCurrentParser(parser)
      ServerOps.setIndexerConfiguration(indexer)
      ServerOps.setAutoFlush(autoFlush)
      Environment.setCacheDirOverride(cacheDir)
    }
  }

  final private class TestNullLogger extends Logger {
    override def info(message: String): Unit  = {}
    override def debug(message: String): Unit = {}
    override def trace(message: String): Unit = {}
  }

  test("Open bad directory") {
    val path = Path("/silly")
    val org  = Org.newOrg(path.toString)
    assert(
      org.issues.issuesForFiles(null, false, 0).toSeq ==
        Seq(Issue(path, Diagnostic(ERROR_CATEGORY, Location.empty, s"No directory at $path")))
    )
  }

  test("Open MDAPI directory") {
    val org = Org.newOrg(samplesDir.join("mdapi-test").toString)
    assert(namespaces(org) == Seq(""))
    assert(errors(org).isEmpty)
  }

  test("Open sfdx directory") {
    val org = Org.newOrg(samplesDir.join("sfdx-test").toString)
    assert(namespaces(org) == Seq(""))
    assert(errors(org).isEmpty)
  }

  test("Open sfdx directory with ns") {
    val org = Org.newOrg(samplesDir.join("sfdx-ns-test").toString)
    assert(namespaces(org) == Seq("sfdx_test", ""))
    assert(
      !org.issues
        .issuesForFiles(null, false, 0)
        .exists(_.rule().name() == ERROR_CATEGORY.name)
    )
  }

  test("Open with default options") {
    Org.newOrg(samplesDir.join("mdapi-test"), OpenOptions.default())
    assert(LoggerOps.getLoggingLevel == NO_LOGGING)
    assert(ServerOps.getCurrentParser == OutlineParserMultithreaded)
    assert(ServerOps.isAutoFlushEnabled)
    assert(Environment.getCacheDirOverride.isEmpty)
  }

  test("Open with changed options") {
    val cacheDir = Path("testCacheDir")
    val options = OpenOptions
      .default()
      .withParser("OutlineSingle")
      .withLoggingLevel("DEBUG")
      .withCacheDirectory(cacheDir.toString)
      .withIndexerConfiguration(1, 2)
    withSettingsRestored {
      try {
        ServerOps.setAutoFlush(false)
        Org.newOrg(samplesDir.join("mdapi-test"), options)
        assert(LoggerOps.getLoggingLevel == DEBUG_LOGGING)
        assert(ServerOps.getCurrentParser == OutlineParserSingleThreaded)
        assert(ServerOps.isAutoFlushEnabled)
        assert(ServerOps.getIndexerConfiguration == IndexerConfiguration(1, 2))
        assert(Environment.getCacheDirOverride.contains(Some(cacheDir)))
        assert(Environment.cacheDir.contains(cacheDir))
      } finally {
        deleteDir(cacheDir)
      }
    }
  }

  test("Open with cache disabled") {
    withSettingsRestored {
      ServerOps.setAutoFlush(true)
      Org.newOrg(samplesDir.join("mdapi-test"), OpenOptions.default().withCache(enabled = false))
      assert(Environment.cacheDir.isEmpty)
      assert(!ServerOps.isAutoFlushEnabled)
    }
  }

  test("Get Issues") {
    val org    = Org.newOrg(samplesDir.join("sfdx-ns-test").toString)
    val issues = org.issues.issuesForFiles(null, true, 0)
    assert(issues.length == 3)
    assert(issues.count(_.filePath().contains("SingleError")) == 1)
    assert(issues.count(_.filePath().contains("DoubleError")) == 2)
  }

  test("Get Dependency Graph (zero depth)") {
    val org = Org.newOrg(samplesDir.join("mdapi-test").toString)
    val graph =
      org.getDependencyGraph(Array(identifier("Hello")), 0, apexOnly = true, Array())
    assert(graph.nodeData.map(_.identifier).toSeq == Seq(identifier("Hello")))
    assert(graph.linkData.isEmpty)
  }

  test("Get Dependency Graph (bad identifier)") {
    val org = Org.newOrg(samplesDir.join("mdapi-test").toString)
    val graph =
      org.getDependencyGraph(Array(identifier("Dummy")), 0, apexOnly = true, Array())
    assert(graph.nodeData.isEmpty)
    assert(graph.linkData.isEmpty)
  }

  test("Get impacted test classes") {
    val workspace = samplesDir.join("test-classes")
    val org       = Org.newOrg(workspace.toString)
    def impacted(name: String): Seq[TestClass] =
      org
        .getImpactedTestClasses(
          Array(workspace.join(s"force-app/main/default/classes/$name.cls").toString)
        )
        .toSeq

    assert(impacted("HelloTest").map(_.name) == Seq("HelloTest"))
    assert(impacted("Hello").map(_.name) == Seq("HelloTest"))
    assert(impacted("Hello").head.explanation.toSeq == Seq("HelloTest", "Hello"))
    assert(impacted("NoTest").isEmpty)
    assert(impacted("APIImpl").map(_.name) == Seq("APITest"))
    assert(impacted("Derived").map(_.name).toSet == Set("APITest", "DerivedTest"))

    // ServiceAPITest directly uses Service.API; ServiceTest uses Service which has a method
    // returning Service.API, so both are affected when an implementation changes
    Seq("Service", "ServiceImpl", "InnerServiceImpl").foreach(name =>
      assert(impacted(name).map(_.name).toSet == Set("ServiceAPITest", "ServiceTest"), name)
    )
  }

  private val dependencyCountPaths = Array(
    "force-app/main/default/classes/NoDeps.cls",
    "force-app/main/default/classes2/SingleDep.cls",
    "force-app/main/default/classes/TransDep.cls",
    "force-app/main/default/classes/TestDep.cls"
  )

  private def dependencyCounts(excludeTestClasses: Boolean): Map[String, DependencyCount] = {
    val workspace = samplesDir.join("dependency-counts")
    val counts = Org
      .newOrg(workspace.toString)
      .getDependencyCounts(dependencyCountPaths.map(workspace.join(_).toString), excludeTestClasses)
    val byName = counts.map(count => Path(count.path).basename.replace(".cls", "") -> count).toMap
    assert(byName.size == counts.length)
    byName
  }

  test("Get DependencyCounts") {
    assert(
      dependencyCounts(excludeTestClasses = false).map(kv => kv._1 -> kv._2.count) ==
        Map("NoDeps" -> 0, "SingleDep" -> 1, "TransDep" -> 2, "TestDep" -> 2)
    )
  }

  test("Get DependencyCounts (exclude tests)") {
    val counts = dependencyCounts(excludeTestClasses = true)
    assert(
      counts.map(kv => kv._1 -> kv._2.count) ==
        Map("NoDeps" -> 0, "SingleDep" -> 1, "TransDep" -> 2)
    )
    assert(counts.values.forall(_.maxDependencyCount == Left(None)))
  }

  test("Get DependencyCounts with maxDependencyCount info from SFDX project") {
    FileSystemHelper.runWithCopy(samplesDir.join("dependency-counts")) { root: PathLike =>
      root.createFile(
        "sfdx-project.json",
        """
          |{
          |  "packageDirectories": [
          |    {
          |      "path": "force-app",
          |      "default": true
          |    }
          |  ],
          |  "namespace": "",
          |  "sfdcLoginUrl": "https://login.salesforce.com",
          |  "sourceApiVersion": "48.0",
          |  "plugins" : {
          |     "maxDependencyCount" : 12
          |  }
          |}
          |""".stripMargin
      )

      val org = createOrg(root)
      val maximums = org
        .getDependencyCounts(
          Array(
            root.join("force-app/main/default/classes/NoDeps.cls").toString,
            root.join("force-app/main/default/classes2/SingleDep.cls").toString,
            root.join("force-app/main/default/classes/TransDep.cls").toString,
            root.join("force-app/main/default/classes/TestDep.cls").toString
          ),
          excludeTestClasses = true
        )
        .map(_.maxDependencyCount)
      assert(maximums.length == 3)
      assert(maximums.forall(d => d.isRight && d.toOption.get == 12))
    }
  }

  test("Get DependencyCounts with MaxDependencyCount comment") {
    FileSystemHelper.runWithCopy(samplesDir.join("dependency-counts")) { root: PathLike =>
      root.createFile(
        "sfdx-project.json",
        """
                                                  |{
                                                  |  "packageDirectories": [
                                                  |    {
                                                  |      "path": "force-app",
                                                  |      "default": true
                                                  |    }
                                                  |  ],
                                                  |  "namespace": "",
                                                  |  "sfdcLoginUrl": "https://login.salesforce.com",
                                                  |  "sourceApiVersion": "48.0",
                                                  |  "plugins" : {
                                                  |     "maxDependencyCount" : 12
                                                  |  }
                                                  |}
                                                  |""".stripMargin
      )
      root.createFile(
        root.join("force-app/main/default/classes/Test.cls").toString,
        """
        |//MaxDependencyCount(60)
        |public class Test {}""".stripMargin
      )

      val org = createOrg(root)
      val maximums = org
        .getDependencyCounts(
          Array(root.join("force-app/main/default/classes/Test.cls").toString),
          excludeTestClasses = true
        )
        .map(_.maxDependencyCount)
      assert(maximums.length == 1)
      assert(maximums.forall(d => d.isRight && d.toOption.get == 60))
    }
  }

  test("Get DependencyCounts with MaxDependencyCount comment with negative integer") {
    FileSystemHelper.runWithCopy(samplesDir.join("dependency-counts")) { root: PathLike =>
      root.createFile(
        root.toString + "/force-app/main/default/classes/Test.cls",
        """
          |//MaxDependencyCount(-1)
          |public class Test {}
          |""".stripMargin
      )
      val org = createOrg(root)
      val maximums = org
        .getDependencyCounts(
          Array(root.toString + "/force-app/main/default/classes/Test.cls"),
          excludeTestClasses = true
        )
        .map(_.maxDependencyCount)
      assert(maximums.length == 1)
      assert(maximums.forall(d => d.isLeft && d.swap.toOption.flatten.get == "'-1' must be >=0"))

    }
  }

  test("Get DependencyCounts with MaxDependencyCount comment with non integer") {
    FileSystemHelper.runWithCopy(samplesDir.join("dependency-counts")) { root: PathLike =>
      root.createFile(
        root.toString + "/force-app/main/default/classes/Test.cls",
        """
        |//MaxDependencyCount(abc)
        |public class Test {}""".stripMargin
      )

      val org = createOrg(root)
      val maximums = org
        .getDependencyCounts(
          Array(root.toString + "/force-app/main/default/classes/Test.cls"),
          excludeTestClasses = true
        )
        .map(_.maxDependencyCount)
      assert(maximums.length == 1)
      assert(
        maximums.forall(d =>
          d.isLeft && d.swap.toOption.flatten.get ==
            "'abc' is not an integer value or a known dependencyCountAliases entry"
        )
      )

    }
  }

  test("Get DependencyCounts with MaxDependencyCount comment using a configured alias") {
    FileSystemHelper.runWithCopy(samplesDir.join("dependency-counts")) { root: PathLike =>
      root.createFile(
        "sfdx-project.json",
        """
          |{
          |  "packageDirectories": [
          |    {
          |      "path": "force-app",
          |      "default": true
          |    }
          |  ],
          |  "namespace": "",
          |  "sfdcLoginUrl": "https://login.salesforce.com",
          |  "sourceApiVersion": "48.0",
          |  "plugins" : {
          |     "dependencyCountAliases": {
          |       "med": 50,
          |       "group": {
          |         "name": 23
          |       }
          |     }
          |  }
          |}
          |""".stripMargin
      )
      root.createFile(
        root.join("force-app/main/default/classes/Test.cls").toString,
        """
        |//MaxDependencyCount(med)
        |public class Test {}""".stripMargin
      )
      root.createFile(
        root.join("force-app/main/default/classes/Test2.cls").toString,
        """
        |//MaxDependencyCount(group.name)
        |public class Test2 {}""".stripMargin
      )

      val org = createOrg(root)
      val counts = org
        .getDependencyCounts(
          Array(
            root.join("force-app/main/default/classes/Test.cls").toString,
            root.join("force-app/main/default/classes/Test2.cls").toString
          ),
          excludeTestClasses = true
        )
        .map(c => c.path -> c.maxDependencyCount)
        .toMap
      assert(counts(root.join("force-app/main/default/classes/Test.cls").toString) == Right(50))
      assert(counts(root.join("force-app/main/default/classes/Test2.cls").toString) == Right(23))
    }
  }

  test("Get DependencyCounts with MaxDependencyCount comment using an unknown alias") {
    FileSystemHelper.runWithCopy(samplesDir.join("dependency-counts")) { root: PathLike =>
      root.createFile(
        "sfdx-project.json",
        """
          |{
          |  "packageDirectories": [
          |    {
          |      "path": "force-app",
          |      "default": true
          |    }
          |  ],
          |  "namespace": "",
          |  "sfdcLoginUrl": "https://login.salesforce.com",
          |  "sourceApiVersion": "48.0",
          |  "plugins" : {
          |     "dependencyCountAliases": {
          |       "med": 50
          |     }
          |  }
          |}
          |""".stripMargin
      )
      root.createFile(
        root.join("force-app/main/default/classes/Test.cls").toString,
        """
        |//MaxDependencyCount(unknown)
        |public class Test {}""".stripMargin
      )

      val org = createOrg(root)
      val maximums = org
        .getDependencyCounts(
          Array(root.join("force-app/main/default/classes/Test.cls").toString),
          excludeTestClasses = true
        )
        .map(_.maxDependencyCount)
      assert(maximums.length == 1)
      assert(
        maximums.forall(d =>
          d.isLeft && d.swap.toOption.flatten.get ==
            "'unknown' is not an integer value or a known dependencyCountAliases entry"
        )
      )
    }
  }

  test("Get correct transitive count with gulped data") {
    FileSystemHelper.runWithCopy(samplesDir.join("dependency-counts")) { root: PathLike =>
      val org = createHappyOrg(root)
      val transitiveCount = org
        .getDependencyCounts(
          Array(root.join("/force-app/main/default/classes/GulpTransDep.cls").toString),
          excludeTestClasses = false
        )
        .map(_.count)
      assert(org.packages.collect({ case impl: PackageImpl => impl }).exists(_.isGulped))
      assert(transitiveCount.head == 4)
    }
  }

  private def allDependencyCountPaths(scope: String, excludeTestClasses: Boolean): Set[PathLike] = {
    val workspace = samplesDir.join("dependency-counts")
    Org
      .newOrg(workspace.toString)
      .getAllDependencyCounts(workspace.join(scope).toString, excludeTestClasses)
      .map(count => Path(count.path): PathLike)
      .toSet
  }

  private def dependencyCountSamples(paths: String*): Set[PathLike] =
    paths.map(samplesDir.join("dependency-counts").join(_): PathLike).toSet

  private val allNonTestSamples = dependencyCountSamples(
    ".apexlink/gulp/ns1/classes/Dep.cls",
    ".apexlink/gulp/ns1/classes/Dep2.cls",
    "force-app/main/default/classes2/SingleDep.cls",
    "force-app/main/default/classes/NoDeps.cls",
    "force-app/main/default/classes/TransDep.cls",
    "force-app/main/default/classes/GulpTransDep.cls",
    "force-app/main/default/triggers/AccountTrigger.trigger"
  )

  test("Get All DependencyCounts") {
    assert(
      allDependencyCountPaths("", excludeTestClasses = false) ==
        allNonTestSamples ++ dependencyCountSamples("force-app/main/default/classes/TestDep.cls")
    )
  }

  test("Get All DependencyCounts excluding tests") {
    assert(allDependencyCountPaths("", excludeTestClasses = true) == allNonTestSamples)
  }

  test("Get All DependencyCounts specific directory") {
    assert(
      allDependencyCountPaths("force-app/main/default/classes", excludeTestClasses = true) ==
        dependencyCountSamples(
          "force-app/main/default/classes/NoDeps.cls",
          "force-app/main/default/classes/TransDep.cls",
          "force-app/main/default/classes/GulpTransDep.cls"
        )
    )
  }

  test("Get All DependencyCounts specific directory outside workspace") {
    assert(allDependencyCountPaths("../test-classes", excludeTestClasses = true).isEmpty)
  }

  Seq("pkg", "pkg/classes").foreach { unpackaged =>
    test(s"Get All DependencyCounts returns each path in pkg once when $unpackaged is unpackaged") {
      FileSystemHelper.run(
        Map(
          "sfdx-project.json" ->
            s"""{"packageDirectories":[{"path":"pkg"}],"plugins":{"apex-ls":{"unpackagedMetadata":["$unpackaged"]}}}""",
          "pkg/classes/Foo.cls"     -> "public class Foo {}",
          "pkg/classes/Foo.trigger" -> "trigger Foo on Account (before insert) { }"
        )
      ) { root =>
        val org    = createOrg(root)
        val counts = org.getAllDependencyCounts(root.toString, excludeTestClasses = false)
        assert(
          counts.map(count => Path(count.path).basename).toSeq.sorted ==
            Seq("Foo.cls", "Foo.trigger")
        )
      }
    }
  }
}
