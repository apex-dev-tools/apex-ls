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
package com.nawforce.apexlink.org

import com.nawforce.apexlink.TestHelper
import com.nawforce.apexlink.types.apex.SummaryDeclaration
import com.nawforce.pkgforce.names.{Name, TypeName}
import com.nawforce.pkgforce.path.PathLike
import com.nawforce.runtime.FileSystemHelper
import org.scalatest.funsuite.AnyFunSuite

/** Classes are parsed on threads shared by every org in the process, so issues found while parsing
  * have to reach the org being loaded rather than the one that was loading when a thread started.
  */
class MultiOrgIssueTest extends AnyFunSuite with TestHelper {

  private def workspace(name: String, body: String): Map[String, String] =
    Map(
      s"$name/sfdx-project.json" -> FileSystemHelper.defaultSFDXProject,
      s"$name/$name.cls"         -> s"public class $name { $body }"
    )

  private def assertIssuesStayWithTheirOrg(body: String, message: String): Unit = {
    withManualFlush {
      FileSystemHelper.run(workspace("First", body) ++ workspace("Second", body)) {
        root: PathLike =>
          val first  = createOrg(root.join("First"))
          val second = createOrg(root.join("Second"))

          Seq((first, "First"), (second, "Second")).foreach { case (org, name) =>
            val issues = org.issues.issues
            assert(issues.map(_.path) == Seq(root.join(name).join(s"$name.cls")))
            assert(issues.head.diagnostic.message.contains(message))
          }
      }
    }
  }

  test("Field initialiser errors are logged against the org being loaded") {
    assertIssuesStayWithTheirOrg("String a = 'bad\\q';", "Invalid escape sequence '\\q'")
  }

  test("Property block errors are logged against the org being loaded") {
    assertIssuesStayWithTheirOrg("Integer a { get; foo; }", "mismatched input 'foo'")
  }

  test("Errors in a later org are kept in the parsed cache") {
    val body = "String a = 'bad\\q'; Integer b { get; foo; }"
    withManualFlush {
      FileSystemHelper.run(workspace("First", body) ++ workspace("Second", body)) {
        root: PathLike =>
          createOrg(root.join("First"))
          createOrg(root.join("Second")).flush()

          val reloaded = createOrg(root.join("Second"))
          assert(unmanagedType(TypeName(Name("Second"))).exists(_.isInstanceOf[SummaryDeclaration]))
          val messages = getMessages(reloaded)
          assert(messages.contains("Invalid escape sequence '\\q'"))
          assert(messages.contains("mismatched input 'foo'"))
      }
    }
  }
}
