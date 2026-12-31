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

package com.nawforce.apexlink.cst

import com.nawforce.apexlink.TestHelper

import com.nawforce.pkgforce.path.PathLike
import com.nawforce.runtime.FileSystemHelper
import org.scalatest.funsuite.AnyFunSuite

class SwitchTest extends AnyFunSuite with TestHelper {

  test("Empty switch") {
    FileSystemHelper.run(Map("Dummy.cls" -> "public class Dummy {{switch on 'A' {}}}")) {
      root: PathLike =>
        createOrg(root)
        assert(
          getMessages(root.join("Dummy.cls")) ==
            "Syntax: line 1 at 36: mismatched input '}' expecting 'when'\n"
        )
    }
  }

  test("Bad switch type") {
    typeDeclaration("public class Dummy {{Object a; switch on a {when 'A' {} }}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 41-42: Switch expression must be a Integer, Long, String, SObject record or enum value, not 'Object'\n"
    )
  }

  test("Reported string literals are still string values") {
    typeDeclaration(
      "public class Dummy {{switch on 'A' {when 'a\\_b' {} when ('c\\qd') {} when 'e\nf' {}}}}"
    )
    assert(
      dummyIssues ==
        """Syntax: line 1 at 41: Invalid escape sequence '\_' in string
          |Syntax: line 1 at 57: Invalid escape sequence '\q' in string
          |Syntax: line 1 at 73: line breaks are not allowed in string literals
          |""".stripMargin
    )
  }

  test("Bad SObject type") {
    typeDeclaration("public class Dummy {{Account a; switch on a {when Account r {} }}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 42-43: Switch expression must be a Integer, Long, String, SObject record or enum value, not 'Schema.Account'\n"
    )
  }

  test("When else not last") {
    typeDeclaration("public class Dummy {{switch on 'A' {when else {} when 'A' {} }}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 36-48: 'when else' must be the last when block\n"
    )
  }

  test("Double null") {
    typeDeclaration("public class Dummy {{switch on 'A' {when null {} when null {} }}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 54-58: There should only be one 'when null' block in a switch\n"
    )
  }

  test("Enum single control") {
    typeDeclaration("public class Dummy {{ApexPages.Severity a;switch on a {when CONFIRM {} }}}")
  }

  test("Enum single control (bad value)") {
    typeDeclaration("public class Dummy {{ApexPages.Severity a;switch on a {when BAD {} }}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 60-63: Value must be a enum constant\n"
    )
  }

  test("Enum multi control") {
    typeDeclaration(
      "public class Dummy {{ApexPages.Severity a;switch on a {when CONFIRM {} when ERROR {}}}}"
    )
    assert(!hasIssues)
  }

  test("Enum multi control (duplicates)") {
    typeDeclaration(
      "public class Dummy {{ApexPages.Severity a;switch on a {when CONFIRM {} when CONFIRM {}}}}"
    )
    assert(dummyIssues == "Error: line 1 at 52-53: Duplicate when case for confirm\n")
  }

  test("Enum multi-part control") {
    typeDeclaration(
      "public class Dummy {{ApexPages.Severity a;switch on a {when CONFIRM, ERROR {} }}}"
    )
    assert(!hasIssues)
  }

  test("Enum multi-part control (duplicates)") {
    typeDeclaration(
      "public class Dummy {{ApexPages.Severity a;switch on a {when CONFIRM, Confirm {} }}}"
    )
    assert(dummyIssues == "Error: line 1 at 52-53: Duplicate when case for confirm\n")
  }

  test("Enum switch with Null") {
    typeDeclaration(
      "public class Dummy {{ApexPages.Severity a;switch on a {when null {} when else {}}}}"
    )
    assert(!hasIssues)
  }

  test("Enum switch with string") {
    typeDeclaration("public class Dummy {{ApexPages.Severity a;switch on a {when 'a' {}}}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 60-63: An Enum value is required for this value\n"
    )
  }

  test("Enum switch with typeRef id") {
    typeDeclaration(
      "public class Dummy {{ApexPages.Severity a;switch on a {when Account record {}}}}"
    )
    assert(
      dummyIssues ==
        "Error: line 1 at 68-74: Expecting an enum constant value\n"
    )
  }

  test("Enum switch with integer") {
    typeDeclaration("public class Dummy {{ApexPages.Severity a;switch on a {when 42 {}}}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 60-62: An Enum value is required for this value\n"
    )
  }

  test("Enum qualified control (same enum)") {
    typeDeclaration("public class Dummy {enum E {A,B} {E e;switch on e {when E.A {}}}}")
    assert(!hasIssues)
  }

  test("Enum qualified control (outer qualified)") {
    typeDeclaration("public class Dummy {enum E {A,B} {E e;switch on e {when Dummy.E.A {}}}}")
    assert(!hasIssues)
  }

  test("Enum qualified control (bad value)") {
    typeDeclaration("public class Dummy {enum E {A,B} {E e;switch on e {when E.BAD {}}}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 58-61: Value must be a enum constant\n"
    )
  }

  test("Enum qualified control (wrong enum)") {
    typeDeclaration(
      "public class Dummy {enum E {A,B} enum F {A,B} {E e;switch on e {when F.A {}}}}"
    )
    assert(
      dummyIssues ==
        "Error: line 1 at 69-70: Qualifier 'F' does not match switch expression type 'Dummy.E'\n"
    )
  }

  test("Enum qualified control (unknown qualifier)") {
    typeDeclaration("public class Dummy {enum E {A,B} {E e;switch on e {when Missing.A {}}}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 56-63: No type declaration found for 'Missing'\n"
    )
  }

  test("Enum qualified multi control") {
    typeDeclaration("public class Dummy {enum E {A,B} {E e;switch on e {when E.A, E.B {}}}}")
    assert(!hasIssues)
  }

  test("Enum qualified mixed unqualified") {
    typeDeclaration("public class Dummy {enum E {A,B} {E e;switch on e {when A, E.B {}}}}")
    assert(!hasIssues)
  }

  test("String single control") {
    typeDeclaration("public class Dummy {{switch on 'A' {when 'A' {} }}}")
    assert(!hasIssues)
  }

  test("String single control with brackets") {
    typeDeclaration("public class Dummy {{switch on 'A' {when ('A') {} }}}")
    assert(!hasIssues)
  }

  test("String single control with double brackets") {
    typeDeclaration("public class Dummy {{switch on 'A' {when (('A')) {} }}}")
    assert(!hasIssues)
  }

  test("String multi control") {
    typeDeclaration("public class Dummy {{switch on 'A' {when 'A' {} when 'B' {}}}}")
    assert(!hasIssues)
  }

  test("String multi control (duplicate)") {
    typeDeclaration("public class Dummy {{switch on 'A' {when 'A' {} when 'A' {}}}}")
    assert(dummyIssues == "Error: line 1 at 31-34: Duplicate when case for 'A'\n")
  }

  test("String multi-part control") {
    typeDeclaration("public class Dummy {{switch on 'A' {when 'A', 'B' {} }}}")
    assert(!hasIssues)
  }

  test("String multi-part control (duplicate)") {
    typeDeclaration("public class Dummy {{switch on 'A' {when 'A', 'A' {} }}}")
    assert(dummyIssues == "Error: line 1 at 31-34: Duplicate when case for 'A'\n")
  }

  test("Multi-line string single control") {
    typeDeclaration("public class Dummy {{switch on 'A' {when '''\nA''' {} }}}")
    assert(!hasIssues)
  }

  test("Multi-line string control on multi-line expression") {
    typeDeclaration("public class Dummy {{switch on '''\nA''' {when '''\nA''' {} }}}")
    assert(!hasIssues)
  }

  test("Multi-line string mixed control") {
    typeDeclaration("public class Dummy {{switch on 'A' {when 'A', '''\nB''' {} }}}")
    assert(!hasIssues)
  }

  test("String switch with Null") {
    typeDeclaration("public class Dummy {{switch on 'A' {when null {} when else {}}}}")
    assert(!hasIssues)
  }

  test("String switch with bracketed Null") {
    typeDeclaration("public class Dummy {{switch on 'A' {when (null) {} when else {}}}}")
    assert(!hasIssues)
  }

  test("String switch with id") {
    typeDeclaration("public class Dummy {{switch on 'A' {when Bar {}}}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 41-44: A System.String literal is required for this value\n"
    )
  }

  test("String switch with typeRef id") {
    typeDeclaration("public class Dummy {{switch on 'A' {when Account record {}}}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 49-55: A System.String literal is required for this value\n"
    )
  }

  test("String switch with integer") {
    typeDeclaration("public class Dummy {{switch on 'A' {when 42 {}}}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 41-43: A System.String literal is required for this value\n"
    )
  }

  test("Integer single control") {
    typeDeclaration("public class Dummy {{switch on 1 {when 1 {} }}}")
    assert(!hasIssues)
  }

  test("Integer control with brackets") {
    typeDeclaration("public class Dummy {{switch on 1 {when (1) {} }}}")
    assert(!hasIssues)
  }

  test("Integer control with double brackets") {
    typeDeclaration("public class Dummy {{switch on 1 {when ((1)) {} }}}")
    assert(!hasIssues)
  }

  test("Integer multi control") {
    typeDeclaration("public class Dummy {{switch on 1 {when 1 {} when 2 {}}}}")
    assert(!hasIssues)
  }

  test("Integer multi control (duplicate)") {
    typeDeclaration("public class Dummy {{switch on 1 {when 1 {} when 1 {}}}}")
    assert(dummyIssues == "Error: line 1 at 31-32: Duplicate when case for 1\n")
  }

  test("Integer multi-part control") {
    typeDeclaration("public class Dummy {{switch on 1 {when 1, 2 {} }}}")
    assert(!hasIssues)
  }

  test("Integer multi-part control (duplicate)") {
    typeDeclaration("public class Dummy {{switch on 1 {when 1, 1 {} }}}")
    assert(dummyIssues == "Error: line 1 at 31-32: Duplicate when case for 1\n")
  }

  test("Integer switch with Null") {
    typeDeclaration("public class Dummy {{switch on 1 {when null {} when else {}}}}")
    assert(!hasIssues)
  }

  test("Integer switch with id") {
    typeDeclaration("public class Dummy {{switch on 1 {when Bar {}}}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 39-42: A System.Integer literal is required for this value\n"
    )
  }

  test("Integer switch with typeRef id") {
    typeDeclaration("public class Dummy {{switch on 1 {when Account record {}}}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 47-53: A System.Integer literal is required for this value\n"
    )
  }

  test("Integer switch with string") {
    typeDeclaration("public class Dummy {{switch on 1 {when 'a' {}}}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 39-42: A System.Integer literal is required for this value\n"
    )
  }

  test("Integer switch with long") {
    typeDeclaration("public class Dummy {{switch on 1 {when 1l {} }}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 39-41: A System.Integer literal is required for this value\n"
    )
  }

  test("Long single control") {
    typeDeclaration("public class Dummy {{switch on 1l {when 1l {} }}}")
    assert(!hasIssues)
  }

  test("Long control with brackets") {
    typeDeclaration("public class Dummy {{switch on 1l {when (1l) {} }}}")
    assert(!hasIssues)
  }

  test("Long control with double brackets") {
    typeDeclaration("public class Dummy {{switch on 1l {when ((1l)) {} }}}")
    assert(!hasIssues)
  }

  test("Long multi control") {
    typeDeclaration("public class Dummy {{switch on 1l {when 1l {} when 2l {}}}}")
    assert(!hasIssues)
  }

  test("Long multi control (duplicate)") {
    typeDeclaration("public class Dummy {{switch on 1l {when 1l {} when 1l {}}}}")
    assert(dummyIssues == "Error: line 1 at 31-33: Duplicate when case for 1\n")
  }

  test("Long multi control (integer duplicate)") {
    typeDeclaration("public class Dummy {{switch on 1l {when 1l {} when 1 {}}}}")
    assert(dummyIssues == "Error: line 1 at 31-33: Duplicate when case for 1\n")
  }

  test("Long multi-part control") {
    typeDeclaration("public class Dummy {{switch on 1l {when 1l, 2l {} }}}")
    assert(!hasIssues)
  }

  test("Long multi-part control (duplicate)") {
    typeDeclaration("public class Dummy {{switch on 1l {when 1l, 1l {} }}}")
    assert(dummyIssues == "Error: line 1 at 31-33: Duplicate when case for 1\n")
  }

  test("Long multi-part control (integer duplicate)") {
    typeDeclaration("public class Dummy {{switch on 1l {when 1l, 1 {} }}}")
    assert(dummyIssues == "Error: line 1 at 31-33: Duplicate when case for 1\n")
  }

  test("Long switch with Null") {
    typeDeclaration("public class Dummy {{switch on 1l {when null {} when else {}}}}")
    assert(!hasIssues)
  }

  test("Long switch with id") {
    typeDeclaration("public class Dummy {{switch on 1l {when Bar {}}}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 40-43: A System.Long literal is required for this value\n"
    )
  }

  test("Long switch with typeRef id") {
    typeDeclaration("public class Dummy {{switch on 1l {when Account record {}}}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 48-54: A System.Long literal is required for this value\n"
    )
  }

  test("Long switch with string") {
    typeDeclaration("public class Dummy {{switch on 1l {when 'a' {}}}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 40-43: A System.Long literal is required for this value\n"
    )
  }

  test("Long switch with integer") {
    typeDeclaration("public class Dummy {{switch on 1l {when 1 {} }}}")
    assert(!hasIssues)
  }

  test("SObject single control") {
    typeDeclaration("public class Dummy {{SObject a; switch on a {when Account r{} }}}")
    assert(!hasIssues)
  }

  test("SObject multi control") {
    typeDeclaration(
      "public class Dummy {{SObject a; switch on a {when Account r1{} when Case r2{}}}}"
    )
    assert(!hasIssues)
  }

  test("SObject multi control (duplicate)") {
    typeDeclaration(
      "public class Dummy {{SObject a; switch on a {when Account r1{} when Account r2{}}}}"
    )
    assert(dummyIssues == "Error: line 1 at 42-43: Duplicate when case for account\n")
  }

  test("SObject without var") {
    typeDeclaration("public class Dummy {{SObject a; switch on a {when Account {} }}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 50-57: An SObject name and variable name are required for this value\n"
    )
  }

  test("SObject bad name") {
    typeDeclaration("public class Dummy {{SObject a; switch on a {when Foo r {} }}}")
    assert(
      dummyIssues ==
        "Missing: line 1 at 54-55: No type declaration found for 'Foo'\n"
    )
  }

  test("SObject switch with Null") {
    typeDeclaration("public class Dummy {{SObject a; switch on a {when null {} when else {}}}}")
    assert(!hasIssues)
  }

  test("SObject switch with string") {
    typeDeclaration("public class Dummy {{SObject a; switch on a {when 'a' {}}}}")
    assert(
      dummyIssues ==
        "Error: line 1 at 50-53: An SObject name and variable name are required for this value\n"
    )
  }

  test("SObject control introduces var") {
    typeDeclaration(
      "public class Dummy {{SObject a; switch on a {when Account r {Account s = r;} }}}"
    )
    assert(!hasIssues)
  }
}
