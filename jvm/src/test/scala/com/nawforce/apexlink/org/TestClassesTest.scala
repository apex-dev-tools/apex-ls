/*
 * Copyright (c) 2022 FinancialForce.com, inc. All rights reserved.
 */
package com.nawforce.apexlink.org

import com.nawforce.apexlink.TestHelper
import com.nawforce.apexlink.deps.ReferencingCollector
import com.nawforce.apexlink.deps.ReferencingCollector.NodeInfo
import com.nawforce.apexlink.names.TypeNames.TypeNameUtils
import com.nawforce.apexlink.rpc.{ClassTestItem, MethodTestItem, TargetLocation}
import com.nawforce.apexlink.types.apex.{ApexDeclaration, SummaryDeclaration}
import com.nawforce.pkgforce.names.{Name, TypeName}
import com.nawforce.pkgforce.path.{Location, PathLike}
import com.nawforce.runtime.FileSystemHelper
import org.scalatest.funsuite.AnyFunSuite

import scala.collection.mutable

class TestClassesTest extends AnyFunSuite with TestHelper {

  private def pathString(root: PathLike, basename: String): String =
    root.join(basename).toString

  private def getFullPaths(root: PathLike, paths: Array[String]): Array[String] =
    paths.map(p => pathString(root, p))

  private def getTestClassNames(root: PathLike, paths: Array[String]): Set[String] = {
    withOrg(org => {
      org.getImpactedTestClasses(paths.map(p => root.join(p).toString)).map(_.name).toSet
    })
  }

  private def assertIsSummaryDeclaration(
    pkg: OPM.PackageImpl,
    name: String,
    namespace: Option[Name] = None
  ): Unit = {
    assert(
      pkg.orderedModules.head
        .findModuleType(TypeName(Name(name)).withNamespace(namespace))
        .head
        .isInstanceOf[SummaryDeclaration]
    )
  }

  private def run(files: Map[String, String])(verify: (PathLike, Option[String]) => Unit): Unit = {

    // Uncached, no namespace
    FileSystemHelper.run(files) { root: PathLike =>
      createHappyOrg(root)
      verify(root, None)
    }

    // Cached, no namespace
    withManualFlush {
      FileSystemHelper.run(files) { root: PathLike =>
        val org = createHappyOrg(root)
        org.flush()

        val org2 = createHappyOrg(root)
        val pkg2 = org2.unmanaged
        files.foreach(file => assertIsSummaryDeclaration(pkg2, file._1.replace(".cls", "")))

        verify(root, None)
      }
    }

    // Uncached, with namespace
    val withProject = Map(
      "sfdx-project.json" -> """{"namespace": "pkg", "packageDirectories": [{"path": "pkg"}]}"""
    ) ++ files.map(kv => ("pkg/" + kv._1, kv._2))
    FileSystemHelper.run(withProject) { root: PathLike =>
      createHappyOrg(root)
      verify(root.join("pkg"), Some("pkg"))
    }

    // Cached, with namespace
    withManualFlush {
      FileSystemHelper.run(withProject) { root: PathLike =>
        val org = createHappyOrg(root)
        org.flush()

        val org2 = createHappyOrg(root)
        val pkg2 = org2.packagesByNamespace(Some(Name("pkg")))
        files.foreach(file =>
          assertIsSummaryDeclaration(pkg2, file._1.replace(".cls", ""), Some(Name("pkg")))
        )

        verify(root.join("pkg"), Some("pkg"))
      }
    }
  }

  private def withNamespace(ns: Option[String], value: String): String =
    ns.map(_ + '.' + value).getOrElse(value)

  test("Empty request") {
    run(Map()) { (root: PathLike, _: Option[String]) =>
      assert(getTestClassNames(root, Array()).isEmpty)
    }
  }

  test("Outer class extending its own inner class") {
    run(
      Map(
        "Shape.cls"  -> "public interface Shape {}",
        "Square.cls" -> "public class Square implements Shape {}",
        "Outer.cls" ->
          "public class Outer extends Inner { public virtual class Inner implements Shape {} }",
        "OuterTest.cls" -> "@isTest private class OuterTest { static testMethod void t() { Outer o; } }"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Square.cls")).isEmpty)
      assert(getTestClassNames(root, Array("Outer.cls")) == Set(withNamespace(ns, "OuterTest")))
    }
  }

  test("Cyclic superclasses and interfaces") {
    val files = Map(
      "A.cls"     -> "public virtual class A extends B {}",
      "B.cls"     -> "public virtual class B extends A {}",
      "I.cls"     -> "public interface I extends J {}",
      "J.cls"     -> "public interface J extends I {}",
      "Impl.cls"  -> "public class Impl implements I {}",
      "ATest.cls" -> "@isTest private class ATest { static testMethod void t() { A a; Impl i; } }"
    )
    FileSystemHelper.run(files) { root: PathLike =>
      val org   = createOrg(root)
      val tests = org.getImpactedTestClasses(Array("A.cls", "Impl.cls").map(root.join(_).toString))
      assert(tests.map(_.name).toSet == Set("ATest"))
    }
  }

  test("No tests") {
    run(Map("Dummy.cls" -> "public class Dummy {}")) { (root: PathLike, _: Option[String]) =>
      assert(getTestClassNames(root, Array("Dummy.cls")).isEmpty)
    }
  }

  test("Single test class") {
    run(
      Map(
        "Dummy.cls"     -> "public class Dummy {}",
        "DummyTest.cls" -> "@isTest public class DummyTest { {Dummy a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Dummy.cls")) == Set(withNamespace(ns, "DummyTest")))
      assert(getTestClassNames(root, Array("DummyTest.cls")) == Set(withNamespace(ns, "DummyTest")))
    }
  }

  test("Impacted test classes expose namespace-qualified explanation chains") {
    run(
      Map(
        "Service.cls"     -> "public class Service {}",
        "ServiceImpl.cls" -> "public class ServiceImpl { Service service; }",
        "ServiceTest.cls" -> "@isTest public class ServiceTest { ServiceImpl service; }"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      val results = withOrg(
        _.getImpactedTestClasses(
          Array(
            root.join("Service.cls").toString,
            root.join("missing.cls").toString,
            root.join("Service.cls").toString
          )
        )
      )

      assert(results.map(_.name).toSeq == Seq(withNamespace(ns, "ServiceTest")))
      assert(
        results.head.explanation.toSeq == Seq(
          withNamespace(ns, "ServiceTest"),
          withNamespace(ns, "ServiceImpl"),
          withNamespace(ns, "Service")
        )
      )

      val deduplicated = withOrg(
        _.getImpactedTestClasses(
          Array(root.join("Service.cls").toString, root.join("ServiceImpl.cls").toString)
        )
      )
      assert(deduplicated.map(_.name).toSeq == Seq(withNamespace(ns, "ServiceTest")))
    }
  }

  test("Impacted queries include unpackaged tests only when their source file is supplied") {
    FileSystemHelper.run(
      Map(
        "sfdx-project.json" ->
          """{"packageDirectories":[{"path":"pkg"}],"plugins":{"apex-ls":{"unpackagedMetadata":["autotests"]}}}""",
        "pkg/Service.cls" -> "public class Service {}",
        "pkg/ServiceTest.cls" ->
          "@isTest private class ServiceTest { @isTest static void checksService() { Service s; } }",
        "autotests/ExtraTest.cls" ->
          "@isTest private class ExtraTest { @isTest static void checksService() { Service s; } }",
        "autotests/Broken.cls" -> "public class Broken { NonexistentType field; }"
      )
    ) { root =>
      val org       = createOrg(root)
      val service   = root.join("pkg/Service.cls").toString
      val extraTest = root.join("autotests/ExtraTest.cls").toString

      assert(getMessages(root.join("autotests/Broken.cls")).contains("NonexistentType"))
      assert(org.getImpactedTestClasses(Array(service)).map(_.name).toSeq == Seq("ServiceTest"))
      assert(org.getTestClassNames(Array(service)).toSeq == Seq("ServiceTest"))
      assert(org.getTestClassItemsChanged(Array(service)).map(_.name).toSeq == Seq("ServiceTest"))
      assert(
        org.getImpactedTestClasses(Array(service, extraTest)).map(_.name).toSeq ==
          Seq("ExtraTest", "ServiceTest")
      )
      assert(org.getTestClassNames(Array(extraTest)).toSeq == Seq("ExtraTest"))
      assert(org.getTestClassItemsChanged(Array(extraTest)).map(_.name).toSeq == Seq("ExtraTest"))

      assert(
        org.getDeclaredTestClasses(Array.empty).map(_.name).toSeq == Seq("ExtraTest", "ServiceTest")
      )
      assert(org.getDeclaredTestClasses(Array(extraTest)).map(_.name).toSeq == Seq("ExtraTest"))
      assert(org.getTestClassItems(Array(extraTest)).map(_.name).toSeq == Seq("ExtraTest"))
      assert(
        org.getTestMethodItems(Array(extraTest)).map(_.methodName).toSeq == Seq("checksService")
      )
    }
  }

  private def layeredReferences(directory: String, modifier: String): Map[String, String] = {
    (1 to 3).flatMap { layer =>
      val references =
        if (layer == 1) "Service service;"
        else s"Left${layer - 1} left; Right${layer - 1} right;"
      Seq("Left", "Right").map { side =>
        val name = s"$side$layer"
        s"$directory/$name.cls" -> s"$modifier class $name { $references }"
      }
    }.toMap
  }

  test(
    "Reference traversal expands layered ordinary classes once per mode and retries rejected paths"
  ) {
    FileSystemHelper.run(
      Map(
        "pkg/Service.cls"     -> "public class Service {}",
        "pkg/ServiceImpl.cls" -> "public class ServiceImpl { Service service; }",
        "pkg/ServiceTest.cls" ->
          "@isTest private class ServiceTest { ServiceImpl impl; }"
      ) ++ layeredReferences("pkg", "public")
    ) { root =>
      val org     = createHappyOrg(root)
      val results = org.getImpactedTestClasses(Array(root.join("pkg/Service.cls").toString))
      assert(results.map(_.name).toSeq == Seq("ServiceTest"))
      assert(results.head.explanation.toSeq == Seq("ServiceTest", "ServiceImpl", "Service"))

      val service = org.unmanaged.orderedModules.head
        .findModuleType(TypeName(Name("Service")))
        .collect { case declaration: ApexDeclaration => declaration }
        .get
      val visits = mutable.Map.empty[(Boolean, String), Int]

      ReferencingCollector.visitApexReferences(
        Set(NodeInfo(service, primary = true), NodeInfo(service, primary = false)),
        (primary, path) => {
          val name  = path.head.typeName.toString
          val key   = (primary, name)
          val count = visits.getOrElse(key, 0) + 1
          visits.update(key, count)
          primary || name != "Left2" || count > 1
        }
      )

      assert(visits((true, "Left3")) == 1)
      assert(visits((false, "Left2")) == 2)
      assert(visits((false, "Left3")) == 1)
    }
  }

  test("Reference traversal visits each test in layered unpackaged dependencies once") {
    FileSystemHelper.run(
      Map(
        "sfdx-project.json" ->
          """{"packageDirectories":[{"path":"pkg"}],"plugins":{"apex-ls":{"unpackagedMetadata":["autotests"]}}}""",
        "pkg/Service.cls" -> "public class Service {}",
        "pkg/ServiceTest.cls" ->
          "@isTest private class ServiceTest { Service service; }"
      ) ++ layeredReferences("autotests", "@isTest public")
    ) { root =>
      val org = createHappyOrg(root)
      val service = org.unmanaged.modules.head
        .findModuleType(TypeName(Name("Service")))
        .collect { case declaration: ApexDeclaration => declaration }
        .get
      val unpackagedVisits = mutable.Map.empty[String, Int]
      val results = ReferencingCollector.testReferences(
        Set(NodeInfo(service, primary = true)),
        cls => {
          if (cls.module.isUnpackaged) {
            val name = cls.typeName.toString
            unpackagedVisits.update(name, unpackagedVisits.getOrElse(name, 0) + 1)
            false
          } else {
            true
          }
        }
      )

      assert(
        unpackagedVisits.toMap == Map(
          "Left1"  -> 1,
          "Right1" -> 1,
          "Left2"  -> 1,
          "Right2" -> 1,
          "Left3"  -> 1,
          "Right3" -> 1
        )
      )
      assert(results.map(_.explain.map(_.typeName.toString)) == Set(List("ServiceTest", "Service")))
      assert(
        org.getTestClassNames(Array(root.join("pkg/Service.cls").toString)).toSeq == Seq(
          "ServiceTest"
        )
      )
    }
  }

  test("Impacted tests include a subclass of a type reached first through a superclass") {
    FileSystemHelper.run(
      Map(
        "Base.cls"    -> "public virtual class Base {}",
        "Changed.cls" -> "public class Changed extends Base {}",
        "Hop.cls"     -> "public class Hop { Changed changed; }",
        "Mid.cls"     -> "public virtual class Mid { Base base; Hop hop; }",
        "Sub.cls"     -> "public class Sub extends Mid {}",
        "SubTest.cls" -> "@isTest private class SubTest { Sub sub; }"
      )
    ) { root =>
      val org     = createHappyOrg(root)
      val results = org.getImpactedTestClasses(Array(root.join("Changed.cls").toString))
      assert(results.map(_.name).toSeq == Seq("SubTest"))
      assert(results.head.explanation.toSeq == Seq("SubTest", "Sub", "Mid", "Hop", "Changed"))
    }
  }

  test("Impacted tests include users of a test first reached by extending a superclass") {
    FileSystemHelper.run(
      Map(
        "Base.cls"       -> "public virtual class Base {}",
        "Changed.cls"    -> "public class Changed extends Base {}",
        "Hop.cls"        -> "public class Hop { Changed changed; }",
        "SharedTest.cls" -> "@isTest public class SharedTest extends Base { Hop hop; }",
        "OtherTest.cls"  -> "@isTest private class OtherTest { SharedTest shared; }"
      )
    ) { root =>
      val org     = createHappyOrg(root)
      val results = org.getImpactedTestClasses(Array(root.join("Changed.cls").toString))
      assert(results.map(_.name).toSeq == Seq("OtherTest", "SharedTest"))
      assert(results.head.explanation.toSeq == Seq("OtherTest", "SharedTest", "Hop", "Changed"))
    }
  }

  test("An ineligible unpackaged test does not hide an impacted packaged test with the same name") {
    FileSystemHelper.run(
      Map(
        "sfdx-project.json" ->
          """{"packageDirectories":[{"path":"pkg"}],"plugins":{"apex-ls":{"unpackagedMetadata":["autotests"]}}}""",
        "pkg/Service.cls"     -> "public class Service {}",
        "pkg/ServiceImpl.cls" -> "public class ServiceImpl { Service service; }",
        "pkg/ServiceTest.cls" ->
          "@isTest private class ServiceTest { @isTest static void checksService() { ServiceImpl impl; } }",
        "autotests/ServiceTest.cls" ->
          "@isTest private class ServiceTest { @isTest static void checksService() { Service service; } }"
      )
    ) { root =>
      val org     = createHappyOrg(root)
      val changes = Array(root.join("pkg/Service.cls").toString)
      val results = org.getImpactedTestClasses(changes)

      assert(results.map(_.name).toSeq == Seq("ServiceTest"))
      assert(results.head.explanation.toSeq == Seq("ServiceTest", "ServiceImpl", "Service"))
      assert(
        org.getTestClassItemsChanged(changes).map(_.targetLocation.targetPath).toSeq ==
          Seq(root.join("pkg/ServiceTest.cls").toString)
      )
    }
  }

  Seq("src/pkg/tests", "src/pkg", "src").foreach { unpackaged =>
    test(s"Impacted queries include tests covered by a package directory and $unpackaged") {
      FileSystemHelper.run(
        Map(
          "sfdx-project.json" ->
            s"""{"packageDirectories":[{"path":"base"},{"path":"src/pkg"}],"plugins":{"apex-ls":{"unpackagedMetadata":["$unpackaged"]}}}""",
          "base/Service.cls" -> "public class Service {}",
          "src/pkg/tests/ServiceTest.cls" ->
            "@isTest private class ServiceTest { @isTest static void checksService() { Service s; } }",
          "src/pkg-extra/ExtraTest.cls" ->
            "@isTest private class ExtraTest { @isTest static void checksService() { Service s; } }"
        )
      ) { root =>
        val org = createHappyOrg(root)
        assert(
          org.getTestClassNames(Array(root.join("base/Service.cls").toString)).toSeq ==
            Seq("ServiceTest")
        )
      }
    }
  }

  test("Declared test classes support all and selected paths") {
    run(
      Map(
        "Annotated.cls" -> "@IsTeSt private class Annotated {}",
        "Legacy.cls"    -> "public class Legacy { testMethod static void verifiesBehavior() {} }",
        "Ordinary.cls"  -> "public class Ordinary {}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      val all = withOrg(_.getDeclaredTestClasses(Array.empty))
      assert(
        all.map(_.name).toSeq == Seq(withNamespace(ns, "Annotated"), withNamespace(ns, "Legacy"))
      )
      assert(all.forall(_.explanation.isEmpty))

      val selected = withOrg(
        _.getDeclaredTestClasses(
          Array(
            root.join("Legacy.cls").toString,
            root.join("Annotated.cls").toString,
            root.join("Legacy.cls").toString,
            root.join("Ordinary.cls").toString,
            root.join("Broken.cls").toString,
            root.join("missing.cls").toString
          )
        )
      )
      assert(
        selected.map(_.name).toSeq == Seq(
          withNamespace(ns, "Annotated"),
          withNamespace(ns, "Legacy")
        )
      )
    }
  }

  test("Declared test classes ignore syntax and read failures") {
    FileSystemHelper.run(
      Map(
        "Good.cls"   -> "@isTest private class Good {}",
        "Broken.cls" -> "@isTest private class Broken {"
      )
    ) { root: PathLike =>
      createOrg(root)
      val results = withOrg(
        _.getDeclaredTestClasses(
          Array(
            root.join("Good.cls").toString,
            root.join("Broken.cls").toString,
            root.join("missing.cls").toString
          )
        )
      )
      assert(results.map(_.name).toSeq == Seq("Good"))
    }
  }

  test("Single test class (inner)") {
    run(
      Map(
        "Dummy.cls"     -> "public class Dummy { public class DummyInner {} }",
        "DummyTest.cls" -> "@isTest public class DummyTest { {Dummy.DummyInner a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Dummy.cls")) == Set(withNamespace(ns, "DummyTest")))
    }
  }

  test("Multiple test classes") {
    run(
      Map(
        "Dummy.cls"      -> "public class Dummy {}",
        "DummyTest.cls"  -> "@isTest public class DummyTest { {Dummy a;}}",
        "DummyTest2.cls" -> "@isTest public class DummyTest2 { {Dummy a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(
        getTestClassNames(root, Array("Dummy.cls")) == Set(
          withNamespace(ns, "DummyTest"),
          withNamespace(ns, "DummyTest2")
        )
      )
      assert(getTestClassNames(root, Array("DummyTest.cls")) == Set(withNamespace(ns, "DummyTest")))
      assert(
        getTestClassNames(root, Array("DummyTest2.cls")) == Set(withNamespace(ns, "DummyTest2"))
      )
    }
  }

  test("Multiple test classes (inner)") {
    run(
      Map(
        "Dummy.cls"      -> "public class Dummy { public class DummyInner {} }",
        "DummyTest.cls"  -> "@isTest public class DummyTest { {Dummy.DummyInner a;}}",
        "DummyTest2.cls" -> "@isTest public class DummyTest2 { {Dummy.DummyInner a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(
        getTestClassNames(root, Array("Dummy.cls")) == Set(
          withNamespace(ns, "DummyTest"),
          withNamespace(ns, "DummyTest2")
        )
      )
      assert(getTestClassNames(root, Array("DummyTest.cls")) == Set(withNamespace(ns, "DummyTest")))
      assert(
        getTestClassNames(root, Array("DummyTest2.cls")) == Set(withNamespace(ns, "DummyTest2"))
      )
    }
  }

  test("Indirect test class") {
    run(
      Map(
        "Dummy.cls"   -> "public class Dummy {}",
        "Foo.cls"     -> "public class Foo { {Dummy a;}}",
        "FooTest.cls" -> "@isTest public class FooTest { {Foo a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Dummy.cls")) == Set(withNamespace(ns, "FooTest")))
    }
  }

  test("Indirect test class (inner)") {
    run(
      Map(
        "Dummy.cls"   -> "public class Dummy { public class DummyInner {} }",
        "Foo.cls"     -> "public class Foo { {Dummy.DummyInner a;}}",
        "FooTest.cls" -> "@isTest public class FooTest { {Foo a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Dummy.cls")) == Set(withNamespace(ns, "FooTest")))
    }
  }

  test("Indirect test class (indirect inner)") {
    run(
      Map(
        "Dummy.cls"   -> "public class Dummy { }",
        "Foo.cls"     -> "public class Foo { public class FooInner { {Dummy a;} }}",
        "FooTest.cls" -> "@isTest public class FooTest { {Foo.FooInner a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Dummy.cls")) == Set(withNamespace(ns, "FooTest")))
    }
  }

  test("Indirect via super class to test class") {
    run(
      Map(
        "Dummy.cls"   -> "public class Dummy extends Foo {}",
        "Foo.cls"     -> "public virtual class Foo {}",
        "FooTest.cls" -> "@isTest public class FooTest { {Foo a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Dummy.cls")) == Set(withNamespace(ns, "FooTest")))
    }
  }

  test("Indirect via super class to test class (super class inner)") {
    run(
      Map(
        "Dummy.cls"   -> "public class Dummy extends Foo.FooInner {}",
        "Foo.cls"     -> "public class Foo {public virtual class FooInner { }}",
        "FooTest.cls" -> "@isTest public class FooTest { {Foo.FooInner a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Dummy.cls")) == Set(withNamespace(ns, "FooTest")))
    }
  }

  test("Indirect via inner super class to test class (super class not tested)") {
    run(
      Map(
        "Dummy.cls"   -> "public class Dummy extends Foo.FooInner {}",
        "Foo.cls"     -> "public class Foo {public virtual class FooInner { }}",
        "FooTest.cls" -> "@isTest public class FooTest { {Foo a;}}"
      )
    ) { (root: PathLike, _: Option[String]) =>
      // This is empty because FooTest does not reference Foo.FooInner, only Foo
      assert(getTestClassNames(root, Array("Dummy.cls")).isEmpty)
    }
  }

  test("Indirect via super class to test class (super class not tested)") {
    run(
      Map(
        "Dummy.cls"   -> "public class Dummy extends Foo {}",
        "Foo.cls"     -> "public virtual class Foo {public class FooInner {}}",
        "FooTest.cls" -> "@isTest public class FooTest { {Foo.FooInner a;}}"
      )
    ) { (root: PathLike, _: Option[String]) =>
      // This is empty because FooTest does not reference Foo, only Foo.FooInner
      assert(getTestClassNames(root, Array("Dummy.cls")).isEmpty)
    }
  }

  test("Double indirect via super classes to test class") {
    run(
      Map(
        "Dummy.cls"   -> "public class Dummy extends Bar {}",
        "Bar.cls"     -> "public virtual class Bar extends Foo {}",
        "Foo.cls"     -> "public virtual class Foo {}",
        "FooTest.cls" -> "@isTest public class FooTest { {Foo a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Dummy.cls")) == Set(withNamespace(ns, "FooTest")))
    }
  }

  test("Indirect via interface to test class") {
    run(
      Map(
        "Dummy.cls"   -> "public class Dummy implements Foo {}",
        "Foo.cls"     -> "public interface Foo {}",
        "FooTest.cls" -> "@isTest public class FooTest { {Foo a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Dummy.cls")) == Set(withNamespace(ns, "FooTest")))
    }
  }

  test("Indirect via interface to test class (inner interface)") {
    run(
      Map(
        "Dummy.cls"   -> "public class Dummy implements Foo.FooInner {}",
        "Foo.cls"     -> "public class Foo {public interface FooInner {}}",
        "FooTest.cls" -> "@isTest public class FooTest { {Foo.FooInner a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Dummy.cls")) == Set(withNamespace(ns, "FooTest")))
    }
  }

  test("Indirect via inner interface class to test class (interface class not tested)") {
    run(
      Map(
        "Dummy.cls"   -> "public class Dummy implements Foo.FooInner {}",
        "Foo.cls"     -> "public class Foo {public interface FooInner { }}",
        "FooTest.cls" -> "@isTest public class FooTest { {Foo a;}}"
      )
    ) { (root: PathLike, _: Option[String]) =>
      // This is empty because FooTest does not reference Foo.FooInner, only Foo
      assert(getTestClassNames(root, Array("Dummy.cls")).isEmpty)
    }
  }

  test("Indirect via impl of inner interface to test class via service using interface as field") {
    // Models the pselib_Dependency pattern: ServiceImpl is dynamically loaded via Type.forName
    // and cast to Service.API. Service uses Service.API as a field type, so changing ServiceImpl
    // should find ServiceTest (which only references Service, not Service.API directly).
    run(
      Map(
        "ServiceImpl.cls" -> "public class ServiceImpl implements Service.API {}",
        "Service.cls" -> "public class Service { public interface API {} private static API instance; }",
        "ServiceTest.cls" -> "@isTest public class ServiceTest { {Service s;} }"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(
        getTestClassNames(root, Array("ServiceImpl.cls")) == Set(withNamespace(ns, "ServiceTest"))
      )
    }
  }

  test("Double indirect via interfaces to test class") {
    run(
      Map(
        "Dummy.cls"   -> "public class Dummy implements Bar {}",
        "Bar.cls"     -> "public interface Bar extends Foo {}",
        "Foo.cls"     -> "public interface Foo {}",
        "FooTest.cls" -> "@isTest public class FooTest { {Foo a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Dummy.cls")) == Set(withNamespace(ns, "FooTest")))
    }
  }

  test("Indirect via super class & interface to test class") {
    run(
      Map(
        "Dummy.cls"   -> "public class Dummy extends Bar {}",
        "Bar.cls"     -> "public virtual class Bar implements Foo {}",
        "Foo.cls"     -> "public interface Foo {}",
        "FooTest.cls" -> "@isTest public class FooTest { {Foo a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Dummy.cls")) == Set(withNamespace(ns, "FooTest")))
    }
  }

  test("Shared interface does not spider") {
    run(
      Map(
        "Bar.cls"     -> "public interface Bar {}",
        "BarTest.cls" -> "@isTest public class BarTest {{Bar a;}}",
        "Dummy.cls"   -> "public class Dummy implements Bar {}",
        "Foo.cls"     -> "public class Foo implements Bar {}",
        "FooTest.cls" -> "@isTest public class FooTest {{Foo a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      // FooTest can be skipped as unrelated to impl of Bar
      assert(getTestClassNames(root, Array("Dummy.cls")) == Set(withNamespace(ns, "BarTest")))

      // Changing interface could impact Foo although it would likely need fixing for deploy
      assert(
        getTestClassNames(root, Array("Bar.cls")) == Set(
          withNamespace(ns, "BarTest"),
          withNamespace(ns, "FooTest")
        )
      )

      // If we did change the interface & impl
      assert(
        getTestClassNames(root, Array("Bar.cls", "Foo.cls")) == Set(
          withNamespace(ns, "BarTest"),
          withNamespace(ns, "FooTest")
        )
      )
    }
  }

  test("Shared inner interface does not spider") {
    run(
      Map(
        "Bar.cls"     -> "public class Bar { public interface BarInner {}}",
        "BarTest.cls" -> "@isTest public class BarTest {{Bar.BarInner a;}}",
        "Dummy.cls"   -> "public class Dummy implements Bar.BarInner {}",
        "Foo.cls"     -> "public class Foo implements Bar.BarInner {}",
        "FooTest.cls" -> "@isTest public class FooTest { {Foo a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      // FooTest can be skipped as unrelated to impl of Bar
      assert(getTestClassNames(root, Array("Dummy.cls")) == Set(withNamespace(ns, "BarTest")))

      // Changing interface could impact Foo although it would likely need fixing for deploy
      assert(
        getTestClassNames(root, Array("Bar.cls")) == Set(
          withNamespace(ns, "BarTest"),
          withNamespace(ns, "FooTest")
        )
      )

      // If we did change the interface & impl
      assert(
        getTestClassNames(root, Array("Bar.cls", "Foo.cls")) == Set(
          withNamespace(ns, "BarTest"),
          withNamespace(ns, "FooTest")
        )
      )
    }
  }

  test("Shared interface spiders over abstract class") {
    run(
      Map(
        "Bar.cls"     -> "public interface Bar {}",
        "BarTest.cls" -> "@isTest public class BarTest {{Bar a;}}",
        "Dummy.cls"   -> "public class Dummy implements Bar {}",
        "Foo.cls"     -> "public abstract class Foo implements Bar {}",
        "FooTest.cls" -> "@isTest public class FooTest {{Foo a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      // Using abstract is not special here, just verifying an old problem does not return
      assert(
        getTestClassNames(root, Array("Bar.cls")) == Set(
          withNamespace(ns, "BarTest"),
          withNamespace(ns, "FooTest")
        )
      )
    }
  }

  test("Shared base class should not spider") {
    run(
      Map(
        "Bar.cls"     -> "public virtual class Bar {}",
        "Foo.cls"     -> "public class Foo extends Bar {}",
        "Baz.cls"     -> "public class Baz extends Bar {{Bar a;}}",
        "BazTest.cls" -> "@isTest public class BazTest {{Baz a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Foo.cls")).isEmpty)
      assert(getTestClassNames(root, Array("Bar.cls")) == Set(withNamespace(ns, "BazTest")))
    }
  }

  test("Shared base class with direct reference should spider") {
    run(
      Map(
        "Bar.cls"     -> "public virtual class Bar {}",
        "Foo.cls"     -> "public class Foo extends Bar {}",
        "Baz.cls"     -> "public class Baz extends Bar {{Foo a;}}",
        "BazTest.cls" -> "@isTest public class BazTest {{Baz a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Foo.cls")) == Set(withNamespace(ns, "BazTest")))
      assert(getTestClassNames(root, Array("Bar.cls")) == Set(withNamespace(ns, "BazTest")))
    }
  }

  test("Shared base class with intermediate super class should not spider") {
    run(
      Map(
        "Bar.cls"      -> "public virtual class Bar {}",
        "Foo.cls"      -> "public class Foo extends Bar {}",
        "BazSuper.cls" -> "public virtual class BazSuper extends Bar {{Bar a;}}",
        "Baz.cls"      -> "public class Baz extends BazSuper {{Bar a;}}",
        "BazTest.cls"  -> "@isTest public class BazTest {{Baz a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Foo.cls")).isEmpty)
      assert(getTestClassNames(root, Array("Bar.cls")) == Set(withNamespace(ns, "BazTest")))
    }
  }

  test("Shared base class with intermediate super and direct reference should spider") {
    run(
      Map(
        "Bar.cls"      -> "public virtual class Bar {}",
        "Foo.cls"      -> "public class Foo extends Bar {}",
        "BazSuper.cls" -> "public virtual class BazSuper extends Bar {{Bar a;}}",
        "Baz.cls"      -> "public class Baz extends BazSuper {{Foo a;}}",
        "BazTest.cls"  -> "@isTest public class BazTest {{Baz a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Foo.cls")) == Set(withNamespace(ns, "BazTest")))
      assert(getTestClassNames(root, Array("Bar.cls")) == Set(withNamespace(ns, "BazTest")))
    }
  }

  test("Shared base class via outer should not spider") {
    run(
      Map(
        "Bar.cls"     -> "public virtual class Bar {}",
        "Foo.cls"     -> "public class Foo extends Bar {}",
        "Baz.cls"     -> "public class Baz extends Bar {public class Inner {{Bar a;}} }",
        "BazTest.cls" -> "@isTest public class BazTest {{Baz.Inner a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Foo.cls")).isEmpty)
      assert(getTestClassNames(root, Array("Bar.cls")) == Set(withNamespace(ns, "BazTest")))
    }
  }

  test("Shared base class via outer with direct reference should spider") {
    run(
      Map(
        "Bar.cls"     -> "public virtual class Bar {}",
        "Foo.cls"     -> "public class Foo extends Bar {}",
        "Baz.cls"     -> "public class Baz extends Bar {public class Inner {{Foo a;}} }",
        "BazTest.cls" -> "@isTest public class BazTest {{Baz.Inner a;}}"
      )
    ) { (root: PathLike, ns: Option[String]) =>
      assert(getTestClassNames(root, Array("Foo.cls")) == Set(withNamespace(ns, "BazTest")))
      assert(getTestClassNames(root, Array("Bar.cls")) == Set(withNamespace(ns, "BazTest")))
    }
  }

  // getTestClassItems

  test("Should get single test class item") {
    run(
      Map(
        "Dummy.cls"     -> "public class Dummy {}",
        "DummyTest.cls" -> "@isTest public class DummyTest { {Dummy a;}}"
      )
    ) { (root: PathLike, _: Option[String]) =>
      assert(
        withOrg(
          _.getTestClassItems(getFullPaths(root, Array("Dummy.cls", "DummyTest.cls")))
        ).toSet ==
          Set(
            ClassTestItem(
              "DummyTest",
              TargetLocation(pathString(root, "DummyTest.cls"), Location(1, 21, 1, 30))
            )
          )
      )
    }
  }

  test("Should get multiple test class items") {
    run(
      Map(
        "Dummy.cls"      -> "public class Dummy {}",
        "DummyTest.cls"  -> "@isTest public class DummyTest { {Dummy a;}}",
        "DummyTest2.cls" -> "@isTest public class DummyTest2 { {Dummy a;}}",
        "DummyTest3.cls" -> "@isTest public class DummyTest3 { {Dummy a;}}",
        "DummyTest4.cls" -> "@isTest public class DummyTest4 { {Dummy a;}}"
      )
    ) { (root: PathLike, _: Option[String]) =>
      assert(
        withOrg(
          _.getTestClassItems(
            getFullPaths(
              root,
              Array("Dummy.cls", "DummyTest.cls", "DummyTest2.cls", "DummyTest4.cls")
            )
          )
        ).toSet ==
          Set(
            ClassTestItem(
              "DummyTest",
              TargetLocation(pathString(root, "DummyTest.cls"), Location(1, 21, 1, 30))
            ),
            ClassTestItem(
              "DummyTest2",
              TargetLocation(pathString(root, "DummyTest2.cls"), Location(1, 21, 1, 31))
            ),
            ClassTestItem(
              "DummyTest4",
              TargetLocation(pathString(root, "DummyTest4.cls"), Location(1, 21, 1, 31))
            )
          )
      )
    }
  }

  test("Should get all test class items") {
    run(
      Map(
        "Dummy.cls"      -> "public class Dummy {}",
        "DummyTest.cls"  -> "@isTest public class DummyTest { {Dummy a;}}",
        "DummyTest2.cls" -> "@isTest public class DummyTest2 { {Dummy a;}}",
        "DummyTest3.cls" -> "@isTest public class DummyTest3 { {Dummy a;}}",
        "DummyTest4.cls" -> "@isTest public class DummyTest4 { {Dummy a;}}"
      )
    ) { (root: PathLike, _: Option[String]) =>
      assert(
        withOrg(_.getTestClassItems(Array())).toSet ==
          Set(
            ClassTestItem(
              "DummyTest",
              TargetLocation(pathString(root, "DummyTest.cls"), Location(1, 21, 1, 30))
            ),
            ClassTestItem(
              "DummyTest2",
              TargetLocation(pathString(root, "DummyTest2.cls"), Location(1, 21, 1, 31))
            ),
            ClassTestItem(
              "DummyTest3",
              TargetLocation(pathString(root, "DummyTest3.cls"), Location(1, 21, 1, 31))
            ),
            ClassTestItem(
              "DummyTest4",
              TargetLocation(pathString(root, "DummyTest4.cls"), Location(1, 21, 1, 31))
            )
          )
      )
    }
  }

  // getTestClassItemsChanged

  test("should get referenced class items") {
    run(
      Map(
        "Dummy.cls"      -> "public class Dummy {}",
        "DummyTest.cls"  -> "@isTest public class DummyTest { {Dummy a;}}",
        "DummyTest2.cls" -> "@isTest public class DummyTest2 { }",
        "DummyTest3.cls" -> "@isTest public class DummyTest3 { {Dummy a;}}",
        "DummyTest4.cls" -> "@isTest public class DummyTest4 { }"
      )
    ) { (root: PathLike, _: Option[String]) =>
      assert(
        withOrg(
          _.getTestClassItemsChanged(getFullPaths(root, Array("Dummy.cls", "DummyTest2.cls")))
        ).toSet ==
          Set(
            ClassTestItem(
              "DummyTest",
              TargetLocation(pathString(root, "DummyTest.cls"), Location(1, 21, 1, 30))
            ),
            ClassTestItem(
              "DummyTest2",
              TargetLocation(pathString(root, "DummyTest2.cls"), Location(1, 21, 1, 31))
            ),
            ClassTestItem(
              "DummyTest3",
              TargetLocation(pathString(root, "DummyTest3.cls"), Location(1, 21, 1, 31))
            )
          )
      )
    }
  }

  // getTestMethodItems

  test("No method items") {
    run(
      Map(
        "Dummy.cls"     -> "public class Dummy {}",
        "DummyTest.cls" -> "@isTest public class DummyTest { }"
      )
    ) { (root: PathLike, _: Option[String]) =>
      assert(
        withOrg(
          _.getTestMethodItems(getFullPaths(root, Array("Dummy.cls", "DummyTest.cls")))
        ).isEmpty
      )
    }
  }

  test("Should get isTest method items") {
    run(
      Map(
        "Dummy.cls"     -> "public class Dummy {}",
        "DummyTest.cls" -> "@isTest public class DummyTest { @isTest static void dummy() {} }"
      )
    ) { (root: PathLike, _: Option[String]) =>
      assert(
        withOrg(
          _.getTestMethodItems(getFullPaths(root, Array("Dummy.cls", "DummyTest.cls")))
        ).toSet ==
          Set(
            MethodTestItem(
              "dummy",
              "DummyTest",
              TargetLocation(pathString(root, "DummyTest.cls"), Location(1, 53, 1, 58))
            )
          )
      )
    }
  }

  test("Should not get integration test lifecycle hooks as method items") {
    run(
      Map(
        "DummyTest.cls" -> "@IntegrationTest public class DummyTest { @BeforeClass static void setup() {} @IntegrationTest static void dummy() {} @TearDown static void cleanup() {} }"
      )
    ) { (root: PathLike, _: Option[String]) =>
      assert(
        withOrg(_.getTestMethodItems(getFullPaths(root, Array("DummyTest.cls")))).toSet ==
          Set(
            MethodTestItem(
              "dummy",
              "DummyTest",
              TargetLocation(pathString(root, "DummyTest.cls"), Location(1, 107, 1, 112))
            )
          )
      )
    }
  }

  test("Should get testMethod method items") {
    run(
      Map(
        "Dummy.cls"     -> "public class Dummy {}",
        "DummyTest.cls" -> "@isTest public class DummyTest { static testMethod void dummy() {} }"
      )
    ) { (root: PathLike, _: Option[String]) =>
      assert(
        withOrg(
          _.getTestMethodItems(getFullPaths(root, Array("Dummy.cls", "DummyTest.cls")))
        ).toSet ==
          Set(
            MethodTestItem(
              "dummy",
              "DummyTest",
              TargetLocation(pathString(root, "DummyTest.cls"), Location(1, 56, 1, 61))
            )
          )
      )
    }
  }

  test("Should get all test method items") {
    run(
      Map(
        "Dummy.cls"     -> "public class Dummy {}",
        "DummyTest.cls" -> "@isTest public class DummyTest { }",
        "DummyTest2.cls" -> "@isTest public class DummyTest2 { @isTest static void dummy() {} @isTest static void dummy2() {} }",
        "DummyTest3.cls" -> "@isTest public class DummyTest3 { @isTest static void dummy() {} }",
        "DummyTest4.cls" -> "@isTest public class DummyTest4 { }"
      )
    ) { (root: PathLike, _: Option[String]) =>
      assert(
        withOrg(_.getTestMethodItems(Array())).toSet ==
          Set(
            MethodTestItem(
              "dummy",
              "DummyTest2",
              TargetLocation(pathString(root, "DummyTest2.cls"), Location(1, 54, 1, 59))
            ),
            MethodTestItem(
              "dummy2",
              "DummyTest2",
              TargetLocation(pathString(root, "DummyTest2.cls"), Location(1, 85, 1, 91))
            ),
            MethodTestItem(
              "dummy",
              "DummyTest3",
              TargetLocation(pathString(root, "DummyTest3.cls"), Location(1, 54, 1, 59))
            )
          )
      )
    }
  }
}
