/*
 Copyright (c) 2026 Kevin Jones, All rights reserved.
 */
package com.nawforce.apexlink.cst

import com.nawforce.apexlink.TestHelper
import com.nawforce.pkgforce.diagnostics.SYNTAX_CATEGORY
import com.nawforce.pkgforce.path.PathLike
import com.nawforce.runtime.FileSystemHelper
import org.scalatest.funsuite.AnyFunSuite

class OutlineDeclarationParityTest extends AnyFunSuite with TestHelper {

  private def check(source: String, expected: Seq[String], syntaxOnly: Boolean = false): Unit = {
    withClue(s"$source\n") {
      withManualFlush {
        FileSystemHelper.run(Map("Dummy.cls" -> source)) { root: PathLike =>
          val org  = createOrg(root, Some("OutlineSingle"))
          val path = root.join("Dummy.cls")
          def messages: Seq[String] =
            org.issues
              .issuesForFileInternal(path)
              .filter(issue => !syntaxOnly || issue.diagnostic.category == SYNTAX_CATEGORY)
              .map(_.asString())
              .sorted

          assert(messages == expected.sorted)
          org.unmanaged.refresh(path, highPriority = false)
          assert(org.flush())
          assert(messages == expected.sorted)
        }
      }
    }
  }

  test("Invalid annotation strings are reported once at the value") {
    Seq(
      "a\\qb"  -> "Invalid escape sequence '\\q' in string",
      "a\nb"   -> "line breaks are not allowed in string literals",
      "a\r\nb" -> "line breaks are not allowed in string literals"
    ).foreach { case (value, message) =>
      def expected(line: Int, offset: Int): Seq[String] =
        Seq(s"Syntax: line $line at $offset: $message")

      check(s"@RestResource(urlMapping='/$value') global class Dummy {}", expected(1, 25))
      check(
        s"public class Dummy {\n @InvocableMethod(label='$value')\n public static void run(List<Id> ids) {}\n}",
        expected(2, 24)
      )
      check(
        s"public class Dummy {\n @InvocableVariable(label='$value') public String a, b = 'ok';\n}",
        expected(2, 26)
      )
    }
  }

  test("Unexpected tokens after an uninitialized field name are reported") {
    check(
      "public class Dummy {\n Integer a 1;\n Integer last;\n}",
      Seq("Syntax: line 2 at 11: no viable alternative at input 'Integer a 1'")
    )
    // After reporting the syntax error, the full parser can recover by treating 'a' as a type.
    check(
      "public class Dummy {\n Integer a b;\n Integer last;\n}",
      Seq("Syntax: line 2 at 11: no viable alternative at input 'Integer a b'"),
      syntaxOnly = true
    )
    check(
      "public class Dummy {\n Integer a, b /* comment */ 1;\n}",
      Seq("Syntax: line 2 at 28: extraneous input '1' expecting ';'")
    )
  }

  test("Assignment errors span each initializer through its last token") {
    val error = "Incompatible types in assignment, from 'System.Integer' to 'System.String'"
    check("public class Dummy {\n String s = 1;\n}", Seq(s"Error: line 2 at 8-13: $error"))
    check(
      "public class Dummy {\n String s = 1, t =\n  (2) /* comment */, u;\n}",
      Seq(s"Error: line 2 at 8-13: $error", s"Error: line 2:15 to 3:5: $error")
    )
  }

  test("Initialized and uninitialized fields accept whitespace, comments and valid escapes") {
    check(
      "public class Dummy {\n @InvocableVariable(label='a\\sb\\u1234') public String a, b = 'ok';\n" +
        """| Integer x /* comment = */, y // comment
        |   , z /* comment */ ;
        |}""".stripMargin,
      Seq.empty
    )
  }
}
