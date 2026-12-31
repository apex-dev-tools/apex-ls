/*
 Copyright (c) 2017 Kevin Jones, All rights reserved.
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
package com.nawforce.apexlink.cst

import com.nawforce.apexlink.TestHelper
import com.nawforce.apexlink.names.TypeNames
import com.nawforce.pkgforce.names.{Name, Names, TypeName}
import com.nawforce.pkgforce.path.PathLike
import com.nawforce.runtime.FileSystemHelper
import com.nawforce.runtime.parsers.{CodeParser, Source, SourceData}
import com.nawforce.runtime.platform.Path
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class LiteralTypeTest extends AnyFunSuite with Matchers with TestHelper {
  def typeLiteral(data: String): Literal = {
    val source = Source(Path("Dummy.cls"), SourceData(""), 0, 0, None)
    CST.sourceContext.withValue(Some(source)) {
      val result = CodeParser(Path(""), SourceData(data)).parseLiteral()
      assert(result.issues.isEmpty)
      Literal.construct(result.value)
    }
  }

  def compareLiteral(p: String, r: TypeName): Unit = {
    val t = typeLiteral(p).getType
    assert(t != null)

    if (t.typeName != r) {
      System.out.println("Type mismatch:")
      System.out.println("Expected: " + r)
      System.out.println("Got: " + t)
      assert(false)
    }
  }

  def literal(value: String, r: TypeName = null): Unit =
    compareLiteral(value, r)

  test("Primary literal") {
    literal("0", TypeNames.Integer)
    literal("1", TypeNames.Integer)
    literal("0l", TypeNames.Long)
    literal("1l", TypeNames.Long)
    literal("0L", TypeNames.Long)
    literal("1L", TypeNames.Long)
    literal("''", TypeNames.String)
    literal("'a'", TypeNames.String)
    literal("'az'", TypeNames.String)
    literal("'\t'", TypeNames.String)
    literal("true", TypeNames.Boolean)
    literal("False", TypeNames.Boolean)
    literal("null", TypeName(Name("Null$"), Nil, Some(TypeName(Names.Internal))))
    literal("0.0", TypeNames.Decimal)
    literal("0.0d", TypeNames.Double)
    literal(".0", TypeNames.Decimal)
    literal(".0D", TypeNames.Double)
    literal("0.123", TypeNames.Decimal)
    literal("0.123D", TypeNames.Double)
    literal("0.123456789012345678901234567890123456789012345678", TypeNames.Decimal)
    literal("0.123456789012345678901234567890123456789012345678d", TypeNames.Double)
  }

  test("Multi-line string literal") {
    literal("'''\n'''", TypeNames.String)
    literal("'''\nabc'''", TypeNames.String)
    literal("'''\nabc\ndef'''", TypeNames.String)
    literal("'''\n'a'\n'''", TypeNames.String)
  }

  test("Strings the parser reports are still typed as String") {
    Seq("'a\nb'", "'a\\_b'", "'a\\qb'", "'a\\q\nb'", "'''\na\\qb'''").foreach { data =>
      val result = CodeParser(Path(""), SourceData(data)).parseLiteral()
      assert(result.issues.length == 1, data)
      assert(Literal.construct(result.value).getType.typeName == TypeNames.String, data)
    }
  }

  test("Reported string does not cause type errors") {
    typeDeclaration(
      "public class Dummy { void a() { Integer b = 'a\\_b'.length(); String c = 'a\nb'; } }"
    )
    assert(
      dummyIssues ==
        """Syntax: line 1 at 44: Invalid escape sequence '\_' in string
          |Syntax: line 1 at 72: line breaks are not allowed in string literals
          |""".stripMargin
    )
  }

  test("Multi-line bound string literal") {
    val aSet = Set(Name("a"))
    typeLiteral("'''\n:a\n'''") should matchPattern {
      case BoundStringLiteral(bound) if bound == aSet =>
    }
  }

  test("Max Decimal") {
    typeDeclaration(
      "public class Dummy { Object a = 0.123456789012345678901234567890123456789012345678; }"
    )
    assert(dummyIssues.isEmpty)
  }

  test("Oversize Decimal") {
    typeDeclaration(
      "public class Dummy { Object a = 0.1234567890123456789012345678901234567890123456789; }"
    )
    assert(
      dummyIssues == "Error: line 1 at 32-83: Decimal literals can only be up to 50 characters\n"
    )
  }

  test("Long Double") {
    typeDeclaration(
      "public class Dummy { Object a = 0.12345678901234567890123456789012345678901234567890123456789d; }"
    )
    assert(dummyIssues.isEmpty)
  }

  test("Max Integer") {
    typeDeclaration("public class Dummy { Object a = 1234567890; }")
    assert(dummyIssues.isEmpty)
  }

  test("Oversize Integer") {
    typeDeclaration("public class Dummy { Object a = 12345678901; }")
    assert(
      dummyIssues == "Error: line 1 at 32-43: Integer literals can only be up to 10 characters\n"
    )
  }

  test("Max Long") {
    typeDeclaration("public class Dummy { Object a = 1234567890123456789l; }")
    assert(dummyIssues.isEmpty)
  }

  test("Oversize Long") {
    typeDeclaration("public class Dummy { Object a = 12345678901234567890l; }")
    assert(dummyIssues == "Error: line 1 at 32-53: Long literals can only be up to 19 characters\n")
  }

  test("Bound string literal") {
    val aSet        = Set(Name("a"))
    val abSet       = Set(Name("a"), Name("b"))
    val abcSet      = Set(Name("a"), Name("b"), Name("c"))
    val abJoinedSet = Set(Name("ab"))
    val mixedSet    = Set(Name("1a2b3"))
    typeLiteral("':a'") should matchPattern {
      case BoundStringLiteral(bound) if bound == aSet =>
    }
    typeLiteral("' :a'") should matchPattern {
      case BoundStringLiteral(bound) if bound == aSet =>
    }
    typeLiteral("': a'") should matchPattern {
      case BoundStringLiteral(bound) if bound == aSet =>
    }
    typeLiteral("':a '") should matchPattern {
      case BoundStringLiteral(bound) if bound == aSet =>
    }
    typeLiteral("'  :  a  '") should matchPattern {
      case BoundStringLiteral(bound) if bound == aSet =>
    }
    typeLiteral("':ab'") should matchPattern {
      case BoundStringLiteral(bound) if bound == abJoinedSet =>
    }
    typeLiteral("':a b'") should matchPattern {
      case BoundStringLiteral(bound) if bound == aSet =>
    }
    typeLiteral("'b:a'") should matchPattern {
      case BoundStringLiteral(bound) if bound == aSet =>
    }
    typeLiteral("':1a2b3'") should matchPattern {
      case BoundStringLiteral(bound) if bound == mixedSet =>
    }
    typeLiteral("':a:b'") should matchPattern {
      case BoundStringLiteral(bound) if bound == abSet =>
    }
    typeLiteral("':a :b :c'") should matchPattern {
      case BoundStringLiteral(bound) if bound == abcSet =>
    }
  }

  test("Valid escape sequences") {
    // Valid escapes should not produce any issues
    typeDeclaration("public class Dummy { String a = '\\n'; }")
    assert(dummyIssues.isEmpty)
    typeDeclaration("public class Dummy { String a = '\\t'; }")
    assert(dummyIssues.isEmpty)
    typeDeclaration("public class Dummy { String a = '\\r'; }")
    assert(dummyIssues.isEmpty)
    typeDeclaration("public class Dummy { String a = '\\\\'; }")
    assert(dummyIssues.isEmpty)
    typeDeclaration("public class Dummy { String a = '\\''; }")
    assert(dummyIssues.isEmpty)
    typeDeclaration("public class Dummy { String a = '\\\"'; }")
    assert(dummyIssues.isEmpty)
    typeDeclaration("public class Dummy { String a = '\\u0041'; }")
    assert(dummyIssues.isEmpty)
  }

  private def syntaxErrors(statement: String): Seq[(Int, Int, String)] = {
    CodeParser(Path("Dummy.cls"), SourceData(s"public class Dummy {{\n$statement\n}}"))
      .parseClass()
      .issues
      .map(issue => {
        val location = issue.diagnostic.location
        (location.startLine, location.startPosition, issue.diagnostic.message)
      })
  }

  private def invalidEscape(position: Int, escape: String): Seq[(Int, Int, String)] =
    Seq((2, position, s"Invalid escape sequence '$escape' in string"))

  test("Space escape is valid") {
    assert(syntaxErrors("String a = 'a\\sb';").isEmpty)
    assert(syntaxErrors("String a = '''\na\\sb''';").isEmpty)
  }

  test("Invalid escape sequence reports offending escape at start of string") {
    assert(syntaxErrors("String a = '\\q';") == invalidEscape(11, "\\q"))
    assert(syntaxErrors("String a = 'abc\\n\\\\\\q';") == invalidEscape(11, "\\q"))
    assert(syntaxErrors("String a = 'a\\s\\_';") == invalidEscape(11, "\\_"))
    assert(syntaxErrors("String a = '\\u000';") == invalidEscape(11, "\\u"))
    assert(syntaxErrors("String a = '''\na\\\nb\\qc''';") == invalidEscape(11, "\\q"))
  }

  test("Invalid escape sequence in each string is reported") {
    assert(
      syntaxErrors("String a = '\\q' + '\\z';") ==
        invalidEscape(11, "\\q") ++ invalidEscape(18, "\\z")
    )
  }

  test("Invalid escape sequence in a query") {
    def query(where: String): Seq[(Int, Int, String)] =
      syntaxErrors(s"Object a = [SELECT Id FROM Account WHERE $where];")

    assert(query("Name LIKE 'a\\_b\\%'").isEmpty)
    assert(query("Name LIKE 'a\\_b\\q'") == invalidEscape(51, "\\q"))
    assert(query("Name LIKE 'a\\_b\\s'") == invalidEscape(51, "\\s"))
    assert(query("Name = 'a\\_b'") == invalidEscape(48, "\\_"))
    assert(query("Name = 'a\\sb'") == invalidEscape(48, "\\s"))
    assert(query("Name = :'a\\s\\_'") == invalidEscape(49, "\\_"))
  }

  test("Escaped line break in a query keeps the parser message") {
    assert(
      syntaxErrors("Object a = [SELECT Id FROM Account WHERE Name = 'a\\\nb'];") ==
        Seq((2, 48, "invalid string literal 'a\\\\nb'"))
    )
  }

  test("Unterminated string") {
    assert(syntaxErrors("String a = 'abc;").head == ((2, 11, "Unterminated string literal")))
    assert(syntaxErrors("String a = '\\';").head == ((2, 11, "Unterminated string literal")))
  }

  test("Malformed multi-line string with body") {
    val parser =
      CodeParser(Path("Dummy.cls"), SourceData("public class Dummy { String a = '''abc'''; }"))
    val result       = parser.parseClass()
    val syntaxErrors = result.issues.filter(_.diagnostic.category.name == "Syntax")
    assert(syntaxErrors.nonEmpty)
    assert(
      syntaxErrors.exists(
        _.diagnostic.message.contains(
          "Malformed multi-line string literal, the body of '''...''' must start on a new line"
        )
      )
    )
  }

  test("Malformed multi-line string six quotes") {
    val parser =
      CodeParser(Path("Dummy.cls"), SourceData("public class Dummy { String a = ''''''; }"))
    val result       = parser.parseClass()
    val syntaxErrors = result.issues.filter(_.diagnostic.category.name == "Syntax")
    assert(syntaxErrors.nonEmpty)
    assert(
      syntaxErrors.exists(
        _.diagnostic.message.contains(
          "Malformed multi-line string literal, the body of '''...''' must start on a new line"
        )
      )
    )
  }

  test("Malformed multi-line string is reported once when body has a line break or bad escape") {
    Seq("abc\ndef", "a\\qb").foreach { body =>
      val messages = syntaxErrors(s"String a = '''$body''';").filter(_._2 == 13).map(_._3)
      assert(
        messages ==
          Seq(
            "Malformed multi-line string literal, the body of '''...''' must start on a new line"
          ),
        body
      )
    }
  }

  test("Adjacent string literals with whitespace are not flagged as multi-line") {
    // '' 'abc' '' is three legitimate string literals — still a syntax error
    // (Apex has no string concatenation) but it should NOT trigger the
    // multi-line diagnostic because there is whitespace between the tokens.
    val parser =
      CodeParser(Path("Dummy.cls"), SourceData("public class Dummy { String a = '' 'abc' ''; }"))
    val result       = parser.parseClass()
    val syntaxErrors = result.issues.filter(_.diagnostic.category.name == "Syntax")
    assert(syntaxErrors.nonEmpty)
    assert(
      !syntaxErrors.exists(_.diagnostic.message.contains("Malformed multi-line string literal"))
    )
  }

  private def initialiserErrors(initialiser: String): Seq[(Int, String)] = {
    val source = s"public class Dummy {\nString a = $initialiser;\nInteger b;\n}"
    FileSystemHelper.run(Map("Dummy.cls" -> source)) { root: PathLike =>
      createOrg(root).issues
        .issuesForFileInternal(root.join("Dummy.cls"))
        .map(issue => (issue.diagnostic.location.startPosition - 11, issue.diagnostic.message))
    }
  }

  test("String after a complete initialiser is reported once") {
    def extraneous(column: Int, string: String) =
      Seq((column, s"extraneous input '$string' expecting ';'"))

    assert(initialiserErrors("'x' 'y'") == extraneous(4, "'y'"))
    assert(initialiserErrors("'x' 'bad\\q'") == extraneous(4, "'bad\\q'"))
    assert(initialiserErrors("'x' '''\nbad\\q'''") == extraneous(4, "'''\\nbad\\q'''"))
    assert(initialiserErrors("'é日本' 'é日本\\q'") == extraneous(6, "'é日本\\q'"))
    assert(initialiserErrors("'x' 'y' + '\\s\\q'").map(_._1) == Seq(4))
  }

  test("Malformed multi-line string in an initialiser is reported once") {
    Seq("a\\qb", "a\\q\nb", "a\\_\nb", "a\\\nb", "a\nb", "é日本\\q\nb").foreach { body =>
      assert(
        initialiserErrors(s"'''$body'''") ==
          Seq(
            (
              2,
              "Malformed multi-line string literal, the body of '''...''' must start on a new line"
            )
          ),
        body
      )
    }
  }

  test("Bad string in an initialiser is reported once") {
    assert(initialiserErrors("'bad\\q'").length == 1)
    assert(initialiserErrors("'bad\\q' + 'x'").length == 1)
  }

  test("Valid initialiser has no errors") {
    assert(initialiserErrors("'a' + 'b\\s'").isEmpty)
  }

  test("Well-formed multi-line string is not flagged") {
    Seq("\nabc\n", "\r\nabc", "\nab\rc", "\r\nab\rc").foreach { body =>
      assert(initialiserErrors(s"'''$body'''").isEmpty, body)
      assert(syntaxErrors(s"String a = '''$body''';").isEmpty, body)
    }
  }

  test("Multi-line string opened with a bare CR") {
    val message =
      "Malformed multi-line string literal, the opening ''' must be followed by LF or CRLF, not a bare CR"

    Seq("\rhello", "\r hello", "\rhello\n", "\ra\\qb").foreach { body =>
      assert(initialiserErrors(s"'''$body'''") == Seq((2, message)), body)
      assert(
        syntaxErrors(s"String a = '''$body''';").filter(_._2 == 13) == Seq((2, 13, message)),
        body
      )
    }
  }

}
