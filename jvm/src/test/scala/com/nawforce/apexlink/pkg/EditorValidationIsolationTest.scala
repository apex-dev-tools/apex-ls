/*
 * Copyright (c) 2027 Kevin Jones. All rights reserved.
 */
package com.nawforce.apexlink.pkg

import com.nawforce.apexlink.TestHelper
import com.nawforce.apexlink.cst.{ClassDeclaration, VerifyContext}
import com.nawforce.apexlink.names.TypeNames
import com.nawforce.apexlink.opcst.OutlineParserFullDeclaration
import com.nawforce.apexlink.org.{OPM, OrgInfo}
import com.nawforce.apexlink.plugins.UnusedPlugin
import com.nawforce.apexlink.types.apex.TriggerContext
import com.nawforce.apexlink.types.core.{BasicTypeDeclaration, MethodDeclaration}
import com.nawforce.pkgforce.diagnostics.IssueAnalysis
import com.nawforce.pkgforce.documents.ApexClassDocument
import com.nawforce.pkgforce.names.{Name, TypeName}
import com.nawforce.pkgforce.path.PathLike
import com.nawforce.runtime.FileSystemHelper
import com.nawforce.runtime.parsers.SourceData
import org.scalatest.funsuite.AnyFunSuite

import scala.collection.immutable.ArraySeq

class EditorValidationIsolationTest extends AnyFunSuite with TestHelper {
  private val helper     = "public virtual class Helper { public virtual void hit() {} }"
  private val saved      = "public class Caller { public void f() {} }"
  private val edit       = "public class Caller { public void f() { new Helper().hit(); } }"
  private val completion = "public class Caller { public void f() { new Helper().hi"
  private val trigger    = "trigger Caller on Account (before insert) { new Helper().hit(); }"
  private val triggerCompletion = "trigger Caller on Account (before insert) { new Helper().hi"

  private def withSources(files: (String, String)*)(run: (PathLike, OPM.OrgImpl) => Unit): Unit =
    withManualFlush {
      FileSystemHelper.run(files.toMap) { root => run(root, createOrg(root)) }
    }

  test("class hover never marks saved diagnostics as updated") {
    withSources(
      "Caller.cls" -> "public class Caller { void f() { missing(); } }",
      "Helper.cls" -> helper
    ) { (root, org) =>
      val path        = root.join("Caller.cls").toString
      val savedIssues = org.issues.issuesForFile(path).toSeq
      assert(savedIssues.nonEmpty)
      for (_ <- 1 to 2) {
        assert(org.getHover(path, 1, edit.indexOf("hit"), edit).content.exists(_.contains("hit()")))
        assert(!org.issues.hasUpdatedIssues.contains(path))
      }
      assert(org.issues.issuesForFile(path).toSeq == savedIssues)
    }
  }

  test("class definition and completion preserve saved method holders") {
    withSources("Caller.cls" -> saved, "Helper.cls" -> helper) { (root, org) =>
      val path   = root.join("Caller.cls").toString
      val method = unmanagedClass("Helper").get.localMethods.head
      for (_ <- 1 to 2) {
        val links = org.getDefinition(path, 1, edit.indexOf("hit"), edit)
        assert(links.exists(_.targetPath == root.join("Helper.cls").toString))
        assert(
          org.getCompletionItems(path, 1, completion.length, completion).exists(_.label == "hit()")
        )
        assert(method.getDependencyHolders.isEmpty)
      }
      assert(org.getReferences(root.join("Helper.cls").toString, 1, helper.indexOf("hit")).isEmpty)
    }
  }

  test("unused warnings still describe saved code after buffer hover") {
    val disk = "public class Helper { public static void used() {} public static void hit() {} }"
    withSources(
      "Helper.cls" -> disk,
      "Caller.cls" -> "public class Caller { public void f() { Helper.used(); } }"
    ) { (root, org) =>
      val td         = unmanagedClass("Helper").get.asInstanceOf[ClassDeclaration]
      val plugin     = new UnusedPlugin(td, isLibrary = false)
      val helperPath = root.join("Helper.cls").toString
      def unusedMessages: Seq[String] = {
        plugin.onClassValidated(td)
        org.issues.issuesForFile(helperPath).toSeq.map(_.message())
      }
      val before = unusedMessages
      assert(before.exists(_.contains("hit()")))
      val buffer = "public class Caller { public void f() { Helper.used(); Helper.hit(); } }"
      assert(
        org
          .getHover(root.join("Caller.cls").toString, 1, buffer.indexOf("hit"), buffer)
          .content
          .exists(_.contains("hit()"))
      )
      assert(unusedMessages == before)
    }
  }

  test("completion of a buffer override does not create a saved implementation") {
    withSources("Caller.cls" -> saved, "Helper.cls" -> helper) { (root, org) =>
      val basePath = root.join("Helper.cls").toString
      val method   = unmanagedClass("Helper").get.localMethods.head
      val input =
        "public class Caller extends Helper { public override void hit() {} void f() { this.hi"
      val before = org.getImplementation(basePath, 1, helper.indexOf("hit"), helper).toSeq
      assert(
        org
          .getCompletionItems(root.join("Caller.cls").toString, 1, input.length, input)
          .exists(_.label == "hit()")
      )
      assert(org.getImplementation(basePath, 1, helper.indexOf("hit"), helper).toSeq == before)
      assert(method.shadowedBy.isEmpty)
    }
  }

  test("trigger editor requests preserve diagnostics and an existing Trigger entry") {
    withSources(
      "Caller.trigger" -> "trigger Caller on Account (before insert) {}",
      "Helper.cls"     -> helper
    ) { (root, org) =>
      val m    = org.unmanaged.orderedModules.head
      val seed = TriggerContext(m, m.any)
      m.upsertMetadata(seed)
      val path = root.join("Caller.trigger").toString
      org.issues.issuesForFile(path)
      for (_ <- 1 to 2) {
        val offset = trigger.indexOf("hit")
        assert(org.getHover(path, 1, offset, trigger).content.exists(_.contains("hit()")))
        assert(
          org.getDefinition(path, 1, offset, trigger).exists(_.targetPath.endsWith("Helper.cls"))
        )
        assert(
          org
            .getCompletionItems(path, 1, triggerCompletion.length, triggerCompletion)
            .exists(_.label == "hit()")
        )
        assert(m.findModuleType(seed.typeName).contains(seed))
        assert(!org.issues.hasUpdatedIssues.contains(path))
        assert(unmanagedClass("Helper").get.localMethods.head.getDependencyHolders.isEmpty)
      }
    }
  }

  test("hover leaves a pre-parsed syntax error available to saved validation") {
    val source = "public class Caller { void f() { nothere(; } }"
    withSources("Caller.cls" -> source) { (root, org) =>
      val path = root.join("Caller.cls")
      val m    = org.unmanaged.orderedModules.head
      val full = OutlineParserFullDeclaration
        .toFullDeclaration(ApexClassDocument(path), SourceData(source), m)
        .get
      m.upsertMetadata(full)
      val statements = full.localMethods.head.deferredBlocks.head.preParse().get
      assert(statements.nonEmpty)
      org.issueManager.pop(path)

      org.unmanaged.getHover(path, 1, source.indexOf("nothere"), None)
      assert(!IssueAnalysis.hasSyntaxIssues(org.issueManager, path))

      OrgInfo.current.withValue(org) { full.safeValidate() }
      assert(IssueAnalysis.hasSyntaxIssues(org.issueManager, path))
      assert(statements.nonEmpty)
    }
  }

  test("a lazy saved subclass still resolves its saved superclass during a buffer lookup") {
    val disk = "public virtual class Caller { public void savedOnly() {} }"
    withSources("Caller.cls" -> disk, "Child.cls" -> "public class Child extends Caller {}") {
      (root, org) =>
        val caller = unmanagedClass("Caller").get
        val child  = unmanagedClass("Child").get
        child.preReValidate()
        val buffer =
          "public virtual class Caller { public void bufferOnly() {} void f() { new Child().savedOnly(); } }"
        val hover =
          org.getHover(root.join("Caller.cls").toString, 1, buffer.indexOf("savedOnly"), buffer)
        assert(hover.content.exists(_.contains("savedOnly()")))
        assert(child.superClassDeclaration.contains(caller))
        assert(child.methods.exists(_.name == Name("savedOnly")))
        assert(!child.methods.exists(_.name == Name("bufferOnly")))
    }
  }

  test("editor and saved SOQL resolve the same platform metadata") {
    val source =
      "public class Caller { void f() { List<Contact> rows = [SELECT Id FROM Contact]; } }"
    val contact   = TypeName(Name("Contact"), Nil, Some(TypeNames.Schema))
    val recordSet = TypeNames.recordSetOf(contact)

    def shape(m: OPM.Module) =
      Seq(contact, recordSet).map { name =>
        val td = m.findModuleType(name).get
        (td.getClass, td.typeName, td.paths, td.findField(Name("Id"), Some(false)).map(_.typeName))
      }

    withSources("Caller.cls" -> saved) { (root, org) =>
      val m    = org.unmanaged.orderedModules.head
      val path = root.join("Caller.cls")
      assert(m.findModuleType(contact).isEmpty)
      org.getHover(path.toString, 1, source.indexOf("rows"), source)
      val cachedContact   = m.findModuleType(contact).get
      val cachedRecordSet = m.findModuleType(recordSet).get
      val editorShape     = shape(m)
      org.getHover(path.toString, 1, source.indexOf("rows"), source)
      assert(m.findModuleType(contact).contains(cachedContact))
      assert(m.findModuleType(recordSet).contains(cachedRecordSet))
      withSources("Caller.cls" -> source) { (_, savedOrg) =>
        assert(shape(savedOrg.unmanaged.orderedModules.head) == editorShape)
      }
    }
  }

  test("a failure during buffer hover leaves saved issues and method holders intact") {
    withSources("Caller.cls" -> saved, "Helper.cls" -> helper) { (root, org) =>
      val m      = org.unmanaged.orderedModules.head
      val method = unmanagedClass("Helper").get.localMethods.head
      val path   = root.join("Caller.cls").toString
      var failed = false
      m.upsertMetadata(new BasicTypeDeclaration(ArraySeq.empty, m, TypeName(Name("Failure"))) {
        override def findMethod(
          name: Name,
          params: ArraySeq[TypeName],
          staticContext: Option[Boolean],
          context: VerifyContext
        ): Either[String, MethodDeclaration] = {
          failed = true
          assert(!method.hasHolders)
          throw new IllegalStateException("test exception during editor verification")
        }
      })
      org.issues.issuesForFile(path)
      val input = edit.replace("hit();", "hit(); Failure.fail();")
      org.getHover(path, 1, input.indexOf("hit"), input)
      assert(failed)
      assert(method.getDependencyHolders.isEmpty)
      assert(!org.issues.hasUpdatedIssues.contains(path))

      assert(org.getHover(path, 1, edit.indexOf("hit"), edit).content.exists(_.contains("hit()")))
    }
  }
}
