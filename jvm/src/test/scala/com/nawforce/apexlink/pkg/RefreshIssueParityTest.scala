/*
 Copyright (c) 2026 Kevin Jones, All rights reserved.
 */
package com.nawforce.apexlink.pkg

import com.nawforce.apexlink.TestHelper
import com.nawforce.apexlink.names.TypeNames
import com.nawforce.apexlink.org.OPM
import com.nawforce.apexlink.plugins.UnusedPlugin
import com.nawforce.pkgforce.documents.ParsedCache
import com.nawforce.pkgforce.names.{Name, TypeIdentifier, TypeName}
import com.nawforce.pkgforce.path.PathLike
import com.nawforce.runtime.FileSystemHelper
import org.scalatest.Assertion
import org.scalatest.funsuite.AnyFunSuite

/** After any sequence of refreshes the issues logged should match a cold load of the same source. */
class RefreshIssueParityTest extends AnyFunSuite with TestHelper {

  private type Issues = Map[String, Seq[String]]

  private def loadOrg(root: PathLike): OPM.OrgImpl =
    createOrgWithPlugin(root, classOf[UnusedPlugin])

  /** Sorted messages by path, retaining any that are repeated. */
  private def issuesOf(org: OPM.OrgImpl): Issues =
    org.issues
      .issuesForFilesInternal(null)
      .groupMap(_.path.toString)(_.asString())
      .map { case (path, messages) => (path, messages.sorted) }

  private def coldIssues(root: PathLike): Issues = {
    ParsedCache.clear()
    issuesOf(loadOrg(root))
  }

  private class Session(root: PathLike, org: OPM.OrgImpl) {
    private def pathOf(name: String): PathLike = root.join(name.split('/').toIndexedSeq: _*)

    def write(name: String, content: String): Assertion = {
      pathOf(name).write(content)
      refresh(name)
    }

    def delete(names: String*): Assertion = {
      names.foreach(name => pathOf(name).delete())
      refresh(names: _*)
    }

    def messages(name: String): Seq[String] =
      issuesOf(org).getOrElse(pathOf(name).toString, Seq.empty)

    def apexDependencies(typeName: TypeName): Set[TypeIdentifier] =
      org.unmanaged
        .getDependencies(
          TypeIdentifier(None, typeName),
          outerInheritanceOnly = false,
          apexOnly = true
        )
        .toSet

    private def refresh(names: String*): Assertion = {
      org.unmanaged.refreshAll(names.map(pathOf).toArray)
      org.flush()
      withClue(s"After refresh of ${names.mkString(", ")}: ") {
        assert(issuesOf(org) == coldIssues(root))
      }
    }
  }

  /** Run edits against an org, each edit is refreshed and compared against a cold load. */
  private def session(files: (String, String)*)(op: Session => Unit): Unit = {
    withManualFlush {
      FileSystemHelper.run(files.toMap) { root: PathLike =>
        op(new Session(root, loadOrg(root)))
      }
    }
  }

  /** As session, but using an org that has been loaded from the parsed cache. */
  private def cachedSession(files: (String, String)*)(op: Session => Unit): Unit = {
    withManualFlush {
      FileSystemHelper.run(files.toMap) { root: PathLike =>
        loadOrg(root).flush()
        op(new Session(root, loadOrg(root)))
      }
    }
  }

  private val bar      = "public class Bar {\n public static void help() {}\n}"
  private val emptyBar = "public class Bar {\n}"

  private def foo(end: String): String =
    s"public class Foo {\n public void a() {\n  Bar.help();\n  Integer x = 1$end\n }\n}"

  private def trigger(end: String): String =
    s"trigger Foo on Account (before insert) {\n Bar.help();\n Integer x = 1$end\n}"

  private def missingHelp(line: Int, start: Int, end: Int) =
    s"Missing: line $line at $start-$end: No matching method found for 'help' on 'Bar' taking no arguments"

  test("Syntax error added to a class with a missing issue") {
    def source(end: String): String =
      s"public class Foo {\n  public void a() {\n    nothere();\n  }\n  public void b() {\n    Integer x = 1$end\n  }\n}"

    session("Foo.cls" -> source(";")) { s =>
      s.write("Foo.cls", source(""))
      val messages = s.messages("Foo.cls")
      assert(messages.length == 2)
      assert(messages.head.startsWith("Missing: line 3"))
      assert(messages.last == "Syntax: line 7 at 2: missing ';' at '}'")

      s.write("Foo.cls", source(""))
      s.write("Foo.cls", source(";"))
      assert(s.messages("Foo.cls").forall(_.startsWith("Missing: line 3")))
    }
  }

  test("Syntax error remains as a missing issue is added and cleared by a dependency") {
    val syntaxError = "Syntax: line 5 at 1: missing ';' at '}'"
    session("Foo.cls" -> foo(""), "Bar.cls" -> bar) { s =>
      s.write("Bar.cls", emptyBar)
      assert(s.messages("Foo.cls") == Seq(missingHelp(3, 2, 12), syntaxError))
      s.write("Bar.cls", bar)
      assert(s.messages("Foo.cls") == Seq(syntaxError))
    }
  }

  test("Syntax error from a refresh is reported once as a dependency changes") {
    session("Foo.cls" -> foo(";"), "Bar.cls" -> bar) { s =>
      s.write("Foo.cls", foo(""))
      s.write("Bar.cls", emptyBar)
      s.write("Bar.cls", bar)
    }
  }

  test("Fixed syntax error is cleared with a missing issue and a changed dependency") {
    session("Foo.cls" -> foo(""), "Bar.cls" -> bar) { s =>
      s.write("Bar.cls", emptyBar)
      s.write("Foo.cls", foo(";"))
      assert(s.messages("Foo.cls") == Seq(missingHelp(3, 2, 12)))
      s.write("Bar.cls", bar)
      assert(!s.messages("Foo.cls").exists(_.startsWith("Syntax")))
    }
  }

  test("Trigger syntax errors") {
    session("Foo.trigger" -> trigger(""), "Bar.cls" -> bar) { s =>
      s.write("Bar.cls", emptyBar)
      assert(s.messages("Foo.trigger").exists(_.startsWith("Syntax")))
      s.write("Foo.trigger", trigger(""))
      s.write("Bar.cls", bar)
      s.write("Bar.cls", emptyBar)
      s.write("Foo.trigger", trigger(";"))
      assert(s.messages("Foo.trigger") == Seq(missingHelp(2, 1, 11)))
      s.write("Bar.cls", bar)
    }
  }

  test("Class missing its meta file") {
    session("Foo.cls" -> foo(";"), "Bar.cls" -> bar) { s =>
      s.delete("Foo.cls-meta.xml")
      s.write("Bar.cls", emptyBar)
      s.write("Bar.cls", bar)
      assert(s.messages("Foo.cls").exists(_.contains("meta file is missing")))
      s.write("Foo.cls", foo(""))
      s.write("Bar.cls", emptyBar)
      s.write("Foo.cls-meta.xml", "")
      assert(!s.messages("Foo.cls").exists(_.contains("meta file is missing")))
      s.write("Bar.cls", bar)
    }
  }

  test("Trigger missing its meta file") {
    session("Foo.trigger" -> trigger(""), "Bar.cls" -> bar) { s =>
      s.delete("Foo.trigger-meta.xml")
      s.write("Bar.cls", emptyBar)
      s.write("Bar.cls", bar)
      s.write("Foo.trigger-meta.xml", "")
      s.write("Bar.cls", emptyBar)
    }
  }

  test("Meta file refresh retains syntax errors") {
    session("Foo.cls" -> foo(""), "Bar.cls" -> bar) { s =>
      s.write("Foo.cls-meta.xml", "")
      s.delete("Foo.cls-meta.xml")
      s.write("Foo.cls-meta.xml", "")
      s.write("Foo.cls", foo(";"))
    }
  }

  test("Meta file refresh retains syntax errors when there is no type") {
    session("Foo.cls" -> "public class Foo {\n public void a() {\n") { s =>
      s.write("Foo.cls-meta.xml", "")
      assert(s.messages("Foo.cls").exists(_.startsWith("Syntax")))
    }
  }

  test("Meta file refresh retains issues of a cached class") {
    val source = "public class Foo {\n void a() {Integer x = 1}\n void a() {}\n}"
    cachedSession("Foo.cls" -> source) { s =>
      s.write("Foo.cls-meta.xml", "")
      assert(s.messages("Foo.cls").length > 1)
      s.write("Foo.cls-meta.xml", "")
    }
  }

  test("Meta file refresh of a cached class after its syntax error is fixed") {
    withManualFlush {
      FileSystemHelper.run(Map("Foo.cls" -> foo(""), "Bar.cls" -> bar)) { root: PathLike =>
        loadOrg(root).flush()
        val org = loadOrg(root)
        root.join("Foo.cls").write(foo(";"))
        new Session(root, org).write("Foo.cls-meta.xml", "")
      }
    }
  }

  test("Duplicate fields") {
    val source =
      "public class Foo {\n Integer z;\n Integer z;\n public void a() {\n z = 1; Bar.help();\n }\n}"
    session("Foo.cls" -> source, "Bar.cls" -> bar) { s =>
      s.write("Bar.cls", emptyBar)
      s.write("Bar.cls", bar)
      assert(s.messages("Foo.cls") == Seq("Error: line 3 at 9-10: Duplicate field/property: 'z'"))
      s.write("Foo.cls", source.replace("z = 1;", ""))
      s.write("Foo.cls", source.replaceFirst("Integer z;", ""))
      s.write("Bar.cls", emptyBar)
    }
  }

  test("Duplicate class files") {
    session("a/Foo.cls" -> foo(";"), "b/Foo.cls" -> foo(""), "Bar.cls" -> bar) { s =>
      s.write("Bar.cls", emptyBar)
      s.write("Bar.cls", bar)
    }
  }

  test("Deleting one of two class files clears errors in dependants of the restored class") {
    session("a/Bar.cls" -> bar, "b/Bar.cls" -> emptyBar, "Foo.cls" -> foo(";")) { s =>
      assert(s.messages("a/Bar.cls").exists(_.contains("Duplicate for type")))
      assert(s.messages("Foo.cls").exists(_.contains("No matching method")))

      s.delete("b/Bar.cls")
      assert(!s.messages("a/Bar.cls").exists(_.contains("Duplicate for type")))
      assert(!s.messages("Foo.cls").exists(_.startsWith("Missing")))

      s.write("a/Bar.cls", emptyBar)
      assert(s.messages("Foo.cls").exists(_.contains("No matching method")))
      s.write("a/Bar.cls", bar)
    }
  }

  test("Deleting one of two class files revalidates previously clean dependants") {
    session("a/Bar.cls" -> emptyBar, "b/Bar.cls" -> bar, "Foo.cls" -> foo(";")) { s =>
      assert(!s.messages("Foo.cls").exists(_.startsWith("Missing")))
      s.delete("b/Bar.cls")
      assert(s.messages("Foo.cls") == Seq(missingHelp(3, 2, 12)))
      s.write("a/Bar.cls", bar)
      assert(!s.messages("Foo.cls").exists(_.startsWith("Missing")))
    }
  }

  test("Restored classes are revalidated when another class is restored in the same batch") {
    session(
      "a/Bar.cls" -> "public class Bar { void use() { Baz.help(); } }",
      "a/Baz.cls" -> "public class Baz { void use() { Bar.help(); } }",
      "b/Bar.cls" -> bar,
      "b/Baz.cls" -> bar.replace("Bar", "Baz")
    ) { s =>
      s.delete("b/Bar.cls", "b/Baz.cls")
      assert(s.messages("a/Bar.cls").exists(_.contains("No matching method")))
      assert(s.messages("a/Baz.cls").exists(_.contains("No matching method")))
    }
  }

  test("Restored class with a method body syntax error is available to dependants") {
    def source(end: String): String =
      s"public class Bar {\n public static void help() { Integer x = 1$end }\n}"
    session("a/Bar.cls" -> source(""), "b/Bar.cls" -> bar, "Foo.cls" -> foo(";")) { s =>
      s.delete("b/Bar.cls")
      assert(s.messages("a/Bar.cls").count(_.startsWith("Syntax")) == 1)
      assert(!s.messages("Foo.cls").exists(_.startsWith("Missing")))

      s.write("Foo.cls", foo("; Bar.help()"))
      s.write("Foo.cls", foo(";"))
      s.write("a/Bar.cls", source(";"))
      assert(!s.messages("a/Bar.cls").exists(_.startsWith("Syntax")))
    }
  }

  test("Surviving class that can not be parsed is not restored") {
    session(
      "a/Bar.cls" -> "public class Bar {\n public static void help( {}\n}",
      "b/Bar.cls" -> bar,
      "Foo.cls"   -> foo(";")
    ) { s =>
      s.delete("b/Bar.cls")
      assert(s.messages("a/Bar.cls").exists(_.startsWith("Syntax")))
      assert(s.messages("Foo.cls").exists(_.startsWith("Missing")))
      s.write("a/Bar.cls", bar)
      assert(!s.messages("Foo.cls").exists(_.startsWith("Missing")))
    }
  }

  test("Deleting one of two trigger files keeps the remaining trigger") {
    session(
      "a/Foo.trigger" -> "trigger Foo on Account (before insert) { Bar.help(); Integer x = 1 }",
      "b/Foo.trigger" -> "trigger Foo on Account (before insert) { Bar.help(); }",
      "Bar.cls"       -> bar
    ) { s =>
      assert(s.messages("a/Foo.trigger").exists(_.contains("Duplicate for type")))
      s.delete("b/Foo.trigger")
      assert(s.messages("a/Foo.trigger").exists(_.startsWith("Syntax")))
      assert(!s.messages("a/Foo.trigger").exists(_.contains("Duplicate for type")))
      s.write("Bar.cls", emptyBar)
      assert(s.messages("a/Foo.trigger").exists(_.contains("No matching method")))
    }
  }

  test("Replaced superclass is not validated again") {
    def base(end: String): String =
      s"public abstract class Base {\n public abstract void c();\n void b() { Integer y = 1$end }\n}"
    session(
      "Base.cls" -> base(""),
      "Mid.cls"  -> "public abstract class Mid extends Base {}",
      "Foo.cls"  -> "public class Foo extends Mid {\n public override void c() { nothere(); }\n}"
    ) { s =>
      s.write("Base.cls", base(";"))
      s.write("Base.cls", base("; nope();"))
      s.write("Base.cls", base(";"))
      s.write("Base.cls", base("").replace(" public abstract void c();", ""))
    }
  }

  test("Cached abstract superclass") {
    def sub(call: String): String =
      s"public class Foo extends Base {\n void z() { Bar.help(); $call }\n}"
    cachedSession(
      "Base.cls" -> "public abstract class Base {\n void a() {Integer x = 1}\n abstract void a();\n}",
      "Foo.cls" -> sub(""),
      "Bar.cls" -> bar
    ) { s =>
      s.write("Foo.cls", sub("nothere();"))
      assert(s.messages("Base.cls").nonEmpty)
      s.write("Bar.cls", emptyBar)
      s.write("Bar.cls", bar)
    }
  }

  private def outer(end: String): String =
    s"""public class Outer {
       | public abstract class Inner { public void x() {} }
       | void q() {}
       | void q() {}
       | void r() { String s = 1; }
       | void t() { Integer y = 1$end }
       |}""".stripMargin

  private val innerSub = "public class Foo extends Outer.Inner {\n void a() { Bar.help(); }\n}"

  test("Abstract inner superclass") {
    session("Outer.cls" -> outer(""), "Foo.cls" -> innerSub, "Bar.cls" -> bar) { s =>
      s.write("Bar.cls", emptyBar)
      val messages = s.messages("Outer.cls")
      assert(messages.exists(_.contains("Method 'q' is a duplicate of an existing method")))
      assert(messages.exists(_.contains("Incompatible types in assignment")))
      assert(messages.exists(_.startsWith("Syntax")))
      s.write("Bar.cls", bar)
      s.write("Outer.cls", outer(";"))
      s.write("Bar.cls", emptyBar)
    }
  }

  test("Abstract inner superclass of a cached class") {
    cachedSession("Outer.cls" -> outer(";"), "Foo.cls" -> innerSub, "Bar.cls" -> bar) { s =>
      s.write("Bar.cls", emptyBar)
      assert(s.messages("Outer.cls").nonEmpty)
      s.write("Outer.cls", outer(";"))
      s.write("Bar.cls", bar)
    }
  }

  test("Abstract inner superclass with an outer class that is also validated") {
    session(
      "Outer.cls" -> outer(";").replace("void t() {", "void t() { Bar.help();"),
      "Foo.cls"   -> innerSub,
      "Bar.cls"   -> bar
    ) { s =>
      s.write("Bar.cls", emptyBar)
      s.write("Bar.cls", bar)
      assert(s.messages("Outer.cls").nonEmpty)
    }
  }

  test("Duplicate pages") {
    session(
      "a/A.page" -> "<apex:page controller='Bar'/>",
      "b/A.page" -> "<apex:page controller='Bar'/>",
      "Bar.cls"  -> bar
    ) { s =>
      s.write("Bar.cls", emptyBar)
      assert(s.messages("a/A.page").length == 1)
    }
  }

  Seq(
    ("CustomLabels.labels", "<CustomLabels xmlns='http://soap.sforce.com/2006/04/metadata'/>", "<"),
    ("A.page", "<apex:page/>", "<apex:page"),
    ("A.component", "<apex:component/>", "<apex:page/>")
  ).foreach { case (path, valid, invalid) =>
    test(s"Refresh reports and clears read errors for $path") {
      val other = s"other/B.${path.split('.').last}"
      session(path -> valid, other -> valid) { s =>
        s.write(path, invalid)
        assert(s.messages(path).size == 1)
        s.write(other, invalid)
        assert(s.messages(path).size == 1)
        assert(s.messages(other).size == 1)
        s.write(path, valid)
        assert(s.messages(path).isEmpty)
        s.write(other, valid)
        assert(s.messages(other).isEmpty)
      }
    }
  }

  test("Flow refresh has the same issue behaviour as cold load for opaque source") {
    session("A.flow" -> "<Flow/>", "B.flow" -> "<Flow/>") { s =>
      s.write("A.flow", "<")
      assert(s.messages("A.flow").isEmpty)
      s.write("B.flow", "<")
      s.write("A.flow", "<Flow/>")
      s.delete("B.flow")
    }
  }

  Seq("page", "component").foreach { kind =>
    test(s"Controller becomes unused when its last $kind is deleted") {
      val source = s"<apex:$kind controller='Bar'/>"
      val first  = s"A.$kind"
      val second = s"B.$kind"
      session(first -> source, second -> source, "Bar.cls" -> bar) { s =>
        assert(s.messages("Bar.cls").isEmpty)
        s.delete(first)
        assert(s.messages("Bar.cls").isEmpty)
        s.delete(second)
        assert(s.messages("Bar.cls").exists(_.contains("Unused class 'Bar'")))
        s.write(first, source)
        assert(s.messages("Bar.cls").isEmpty)
      }
    }
  }

  private val twoPackageDirectories =
    "sfdx-project.json" ->
      """{"packageDirectories": [{"path": "base"}, {"path": "app", "default": true}]}"""

  Seq("page", "component").foreach { kind =>
    test(s"Visualforce $kind dependencies in another package directory are used on load") {
      val source         = s"<apex:$kind controller='Bar'/>"
      val sharedSource   = s"<apex:$kind controller='Shared'/>"
      val crossDirectory = s"app/A.$kind"
      val inBoth         = s"app/B.$kind"
      session(
        twoPackageDirectories,
        "base/Bar.cls"    -> bar,
        "base/Shared.cls" -> bar.replace("Bar", "Shared"),
        "base/Unused.cls" -> bar.replace("Bar", "Unused"),
        s"base/B.$kind"   -> sharedSource,
        crossDirectory    -> source,
        inBoth            -> sharedSource
      ) { s =>
        assert(s.messages("base/Bar.cls").isEmpty)
        assert(s.messages("base/Shared.cls").isEmpty)
        assert(s.messages("base/Unused.cls").exists(_.contains("Unused class 'Unused'")))

        s.delete(s"base/B.$kind")
        assert(s.messages("base/Shared.cls").isEmpty)
        s.delete(inBoth)
        assert(s.messages("base/Shared.cls").exists(_.contains("Unused class 'Shared'")))
        s.delete(crossDirectory)
        assert(s.messages("base/Bar.cls").exists(_.contains("Unused class 'Bar'")))
        s.write(crossDirectory, source)
        assert(s.messages("base/Bar.cls").isEmpty)
      }
    }
  }

  test("A page extension in another package directory is used on load from cache") {
    val source = "<apex:page standardController='Account' extensions='Bar'/>"
    cachedSession(twoPackageDirectories, "base/Bar.cls" -> bar, "app/A.page" -> source) { s =>
      assert(s.messages("base/Bar.cls").isEmpty)
      s.delete("app/A.page")
      assert(s.messages("base/Bar.cls").exists(_.contains("Unused class 'Bar'")))
      s.write("app/A.page", source)
      assert(s.messages("base/Bar.cls").isEmpty)
    }
  }

  Seq("Foo.cls" -> foo(";"), "Foo.trigger" -> trigger(";")).foreach { case (path, source) =>
    test(s"Class becomes unused when its last reference in $path is deleted") {
      session(path -> source, "Bar.cls" -> bar) { s =>
        assert(s.messages("Bar.cls").isEmpty)
        s.delete(path)
        assert(s.messages("Bar.cls").exists(_.contains("Unused class 'Bar'")))
      }
    }
  }

  test("Deleting Apex files in one batch updates cross-directory usage of their dependencies") {
    cachedSession(
      twoPackageDirectories,
      "base/Bar.cls"     -> bar,
      "base/Shared.cls"  -> bar.replace("Bar", "Shared"),
      "app/Foo.cls"      -> foo("; Shared.help();"),
      "app/Foo.trigger"  -> trigger("; Shared.help();"),
      "app/Keep.trigger" -> trigger(";").replace("Foo", "Keep").replace("Bar", "Shared")
    ) { s =>
      assert(s.messages("base/Bar.cls").isEmpty)
      assert(s.messages("base/Shared.cls").isEmpty)
      s.delete("app/Foo.cls", "app/Foo.trigger")
      assert(s.messages("base/Bar.cls").exists(_.contains("Unused class 'Bar'")))
      assert(s.messages("base/Shared.cls").isEmpty)
    }
  }

  test("Class becomes unused when an edit removes its last reference") {
    session("Foo.cls" -> foo(";"), "Bar.cls" -> bar) { s =>
      assert(s.messages("Bar.cls").isEmpty)
      s.write("Foo.cls", foo(";").replace("Bar.help();", ""))
      assert(s.messages("Bar.cls").exists(_.contains("Unused class 'Bar'")))
      s.write("Foo.cls", foo(";"))
      assert(s.messages("Bar.cls").isEmpty)
    }
  }

  test("Controller becomes unused when a page exposed by another module is deleted") {
    session(
      "sfdx-project.json" ->
        """{"packageDirectories": [{"path": "base"}, {"path": "app", "default": true}]}""",
      "base/Bar.cls" -> bar,
      "base/A.page"  -> "<apex:page controller='Bar'/>",
      "app/Foo.cls"  -> "public class Foo {}"
    ) { s =>
      assert(s.messages("base/Bar.cls").isEmpty)
      assert(s.apexDependencies(TypeNames.Page) == Set(TypeIdentifier(None, TypeName(Name("Bar")))))
      s.delete("base/A.page")
      assert(s.messages("base/Bar.cls").exists(_.contains("Unused class 'Bar'")))
    }
  }

  test("Class using an SObject that is refreshed") {
    def source(end: String): String =
      s"public class Foo {\n void a() { Foo__c f; Integer x = 1$end }\n}"
    val sobject = customObject("Foo", Seq())
    session("objects/Foo__c.object" -> sobject, "Foo.cls" -> source("")) { s =>
      s.write("objects/Foo__c.object", sobject)
      assert(s.messages("Foo.cls") == Seq("Syntax: line 2 at 36: missing ';' at '}'"))
      s.write("Foo.cls", source(""))
      s.write("objects/Foo__c.object", sobject)
      s.write("Foo.cls", source(";"))
    }
  }
}
