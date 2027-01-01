/*
 Copyright (c) 2026 Kevin Jones, All rights reserved.
 */
package com.nawforce.apexlink.cst

import com.nawforce.apexlink.TestHelper
import com.nawforce.pkgforce.path.PathLike
import com.nawforce.runtime.FileSystemHelper
import org.scalatest.funsuite.AnyFunSuite

class FieldInitializerTest extends AnyFunSuite with TestHelper {

  // The field after the declaration is there to check that an error does not run on into it
  private def classOf(declaration: String): String =
    s"public class Dummy {\n$declaration\nInteger last;\n}"

  private def loadErrors(source: String): String =
    FileSystemHelper.run(Map("Dummy.cls" -> source)) { root: PathLike =>
      createOrg(root)
      getMessages(root.join("Dummy.cls"))
    }

  private def refreshErrors(source: String): String =
    withManualFlush {
      FileSystemHelper.run(Map("Dummy.cls" -> "public class Dummy {}")) { root: PathLike =>
        val org  = createOrg(root)
        val path = root.join("Dummy.cls")
        path.write(source)
        org.unmanaged.refresh(path, highPriority = false)
        assert(org.flush())
        getMessages(path)
      }
    }

  private def methodErrors(declaration: String): String =
    loadErrors(s"public class Dummy {{\n$declaration\nInteger last;\n}}")

  private def assertFieldSyntaxError(declaration: String, column: Int, message: String): String = {
    val errors = loadErrors(classOf(declaration))
    assert(errors.startsWith(s"Syntax: line 2 at $column: $message"), declaration)
    assert(errors.linesIterator.length == 1, declaration)
    assert(refreshErrors(classOf(declaration)) == errors, declaration)
    errors
  }

  private def assertSyntaxError(declaration: String, column: Int, message: String): Unit = {
    val errors = assertFieldSyntaxError(declaration, column, message)
    assert(methodErrors(declaration) == errors, declaration)
  }

  private def assertNoErrors(declaration: String): Unit = {
    assert(loadErrors(classOf(declaration)).isEmpty, declaration)
    assert(refreshErrors(classOf(declaration)).isEmpty, declaration)
  }

  test("Leftover tokens are reported") {
    assertSyntaxError("Integer a = 1 2;", 14, "extraneous input '2' expecting ';'")
    assertSyntaxError("Integer a = 1 /* c */ 2;", 22, "extraneous input '2' expecting ';'")
    assertSyntaxError("Integer a = 1 );", 14, "extraneous input ')' expecting ';'")
    assertSyntaxError("Integer a = 1 return;", 14, "extraneous input 'return' expecting ';'")
    assertSyntaxError("Integer a = 1 Integer b = 2;", 14, "missing ';' at 'Integer'")
    assertSyntaxError("Integer[] a = new Integer[]{1} 3;", 31, "extraneous input '3' expecting ';'")
    assertSyntaxError("String a = 'é日本' 2;", 17, "extraneous input '2' expecting ';'")
  }

  test("Missing initializer is reported once") {
    assertFieldSyntaxError("Integer a = ;", 12, "mismatched input ';' expecting {")
    assertFieldSyntaxError("Integer a =;", 11, "mismatched input ';' expecting {")
    assertFieldSyntaxError("Integer a = 1, b = ;", 19, "mismatched input ';' expecting {")
    assertFieldSyntaxError("Integer a = ; @TestVisible", 12, "mismatched input ';' expecting {")
  }

  test("End of the text parsed for a declaration is not reported") {
    val errors = loadErrors(classOf("Dummy(Integer a) this.last = a;"))
    assert(
      errors.linesIterator.filter(_.startsWith("Syntax")).toSeq ==
        Seq("Syntax: line 2 at 17: missing '{' at 'this'")
    )
  }

  test("Each field in a declaration is checked") {
    assertSyntaxError("Integer a = 1, b = 2 3;", 21, "extraneous input '3' expecting ';'")
    assertSyntaxError("Integer a, b = 2 3;", 17, "extraneous input '3' expecting ';'")
    assertSyntaxError("Integer a = 1, b 2;", 17, "extraneous input '2' expecting ';'")
    assertSyntaxError(
      "Boolean a = 1 < 2, b = true false;",
      28,
      "extraneous input 'false' expecting ';'"
    )
    assertSyntaxError("Integer a = 8 >> 1, b = 2 3;", 26, "extraneous input '3' expecting ';'")

    val errors = loadErrors(classOf("Integer a = 1 2, b = 3 4;"))
    assert(errors.startsWith("Syntax: line 2 at 14: mismatched input '2' expecting {"))
    assert(refreshErrors(classOf("Integer a = 1 2, b = 3 4;")) == errors)
  }

  test("Initializer is checked when there is no space after the equals") {
    assertSyntaxError("Integer a =-1 2;", 14, "extraneous input '2' expecting ';'")
    assertSyntaxError("Integer a =(1 + 2) 3;", 19, "extraneous input '3' expecting ';'")
    assert(
      loadErrors(classOf("Integer a =-foo;")) ==
        "Missing: line 2 at 12-15: No variable or type found for 'foo' on 'Dummy'\n"
    )
  }

  test("Leftover tokens do not hide other errors in the initializer") {
    assert(
      loadErrors(classOf("Integer a = foo 2;")) ==
        """Missing: line 2 at 12-15: No variable or type found for 'foo' on 'Dummy'
          |Syntax: line 2 at 16: extraneous input '2' expecting ';'
          |""".stripMargin
    )
  }

  test("Broken initializer does not lose the class") {
    Seq("[Id FROM Account]", "foo(1, )", "[SELECT Id FROM ]", "new List<Integer").foreach {
      initializer =>
        val errors = loadErrors(classOf(s"Object a = $initializer;"))
        assert(errors.linesIterator.forall(_.startsWith("Syntax: ")), initializer)
        assert(unmanagedClass("Dummy").exists(_.fields.exists(_.name.value == "last")), initializer)
    }
  }

  test("Valid initializers") {
    assertNoErrors("Integer a = 1, b = 2; Integer c = a + b;")
    assertNoErrors("static final Integer A = 1, B;")
    assertNoErrors("Integer a = 1 /* c */ ; // 2")
    assertNoErrors("Integer a = Math.max(1, 2), b =-1;")
    assertNoErrors("List<Integer> a = new List<Integer>{1, 2}, b = new List<Integer>{3};")
    assertNoErrors("Map<String, Integer> a = new Map<String, Integer>{'=' => 1}, b;")
    assertNoErrors("Integer a,\n  b\n = 2; Integer c = b;")
  }

  test("Stray semicolon does not end the enclosing block or class") {
    def assertIntact(member: String, column: Int): Unit = {
      // The call fails if the class has lost the method after the error
      val source =
        s"public class Dummy {\n$member\nvoid after() {}\nvoid user() { after(); }\n}"
      val errors = refreshErrors(source)
      assert(
        errors.startsWith(s"Syntax: line 2 at $column: extraneous input ';' expecting"),
        member
      )
      assert(errors.linesIterator.length == 1, member)
      assert(loadErrors(source).linesIterator.length == 1, member)
      assert(loadErrors(source).startsWith(s"Syntax: line 2 at $column: "), member)
    }

    assertIntact("Integer f() { return 1;; }", 23)
    assertIntact("void f() { ; }", 11)
    assertIntact("void f() { Integer a = 1;; }", 25)
    assertIntact("void f() { if (true) { return;; } }", 30)
    assertIntact("class Inner { void f() { return;; } }", 32)
    assertIntact("void f(Integer a ; ) {}", 17)
    assertIntact("void f(Integer a, ; Integer b) {}", 18)
    assertIntact("Integer p { get;; }", 16)
  }
}
