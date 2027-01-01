/*
 Copyright (c) 2025 Kevin Jones, All rights reserved.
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

/** Utility functions to replace node-ignore regex patterns that use lookahead/lookbehind
  * These patterns are not compatible with Java/Scala regex engines on both JVM and ScalaJS
  */
object PatternUtils {

  private val ESCAPE = "\\"

  // Matches the end of a path, or the final slash that marks the path as a directory
  private val END_OR_DIRECTORY = "(?=$|\\/$)"

  /** Replace question marks with [^/]
    * Replaces node-ignore pattern: (?!\\)\? with [^/]. That lookahead tests the question mark itself
    * so never fails, which means an escaped question mark is replaced as well.
    */
  def replaceQuestionMarks(source: String): String = {
    source.replace("?", "[^/]")
  }

  /** Add starting anchor based on slash detection
    * Replaces node-ignore lookahead pattern with conditional logic
    */
  def addStartingAnchor(source: String, originalPattern: String): String = {
    if (source.isEmpty || source.startsWith("^")) {
      source // Nothing to anchor, or already has anchor
    } else {
      // Check if ORIGINAL pattern has slash not just at the end
      // !/\/(?!$)/.test(this) means: does NOT have slash except possibly at end
      val firstSlash           = originalPattern.indexOf('/')
      val hasSlashNotJustAtEnd = firstSlash >= 0 && firstSlash < originalPattern.length - 1

      if (!hasSlashNotJustAtEnd) {
        // For patterns without slashes, node-ignore uses (?:^|\/)
        s"^(?:.*\\/)?$source"
      } else {
        s"^$source"
      }
    }
  }

  /** Replace two globstars double-star patterns
    * Replaces node-ignore globstar pattern with lookahead
    */
  def replaceTwoGlobstars(source: String): String = {
    val globstar = "\\/\\*\\*"
    val builder  = new StringBuilder()
    var i        = 0

    while (i < source.length) {
      val next = i + globstar.length
      if (source.startsWith(globstar, i) && next == source.length) {
        // Pattern 1: /** at end -> /.+
        builder.append("\\/.+")
        i = next
      } else if (source.startsWith(globstar, i) && source.startsWith("\\/", next)) {
        // Pattern 2: /**/ in middle -> (?:\/[^\/]+)*\/
        builder.append("(?:\\/[^\\/]+)*")
        i = next
      } else {
        builder.append(source.charAt(i))
        i += 1
      }
    }
    var result = builder.toString

    // Pattern 3: ^\*\*\/ -> ^(?:.*\/)?
    if (result.startsWith("^\\*\\*\\/")) {
      result = result.replace("^\\*\\*\\/", "^(?:.*\\/)?")
    }

    result
  }

  /** Replace intermediate wildcards with lookahead logic
    * Replaces node-ignore wildcard pattern with lookahead
    */
  def replaceIntermediateWildcards(source: String): String = {
    val result = new StringBuilder()
    var i      = 0

    while (i < source.length) {
      // A \* following another backslash is an escaped star
      if (source.startsWith("\\*", i) && (i == 0 || source.charAt(i - 1) != '\\')) {
        while (source.startsWith("\\*", i) && i + 2 < source.length) {
          result.append("[^\\/]*")
          i += 2
        }
        if (source.startsWith("\\*", i)) {
          // No more content, leave the last star to be handled by trailing wildcard
          result.append("\\*")
          i += 2
        }
      } else {
        result.append(source.charAt(i))
        i += 1
      }
    }

    result.toString
  }

  /** Replace unescape pattern with lookahead logic
    * Replaces node-ignore backslash escape pattern with lookahead
    */
  def replaceUnescapePattern(source: String): String = {
    val result         = new StringBuilder()
    var i              = 0
    val metacharacters = Set('$', '.', '|', '*', '+', '(', ')', '{', '^')

    while (i < source.length) {
      // Look for three backslashes followed by a metacharacter (lookahead equivalent)
      if (
        source.startsWith("\\\\\\", i) &&
        i + 3 < source.length && metacharacters.contains(source.charAt(i + 3))
      ) {
        result.append(ESCAPE)
        i += 3
      } else {
        result.append(source.charAt(i))
        i += 1
      }
    }

    result.toString
  }

  /** Add ending pattern with conditional logic
    * Replaces node-ignore ending pattern with replacement function logic
    */
  def addEndingPattern(source: String): String = {
    if (source.isEmpty || source.last == '*') {
      source
    } else if (source.last == '/') {
      // foo/ will not match 'foo'
      source + "$"
    } else {
      // foo matches 'foo' and 'foo/'
      source + END_OR_DIRECTORY
    }
  }

  /** Handle trailing wildcard pattern
    * Replaces node-ignore trailing wildcard pattern
    */
  def replaceTrailingWildcard(source: String): String = {
    if (source.endsWith("\\*")) {
      val beforeStar = source.dropRight(2) // Remove \*

      if (beforeStar.endsWith("^") || beforeStar.endsWith("\\/")) {
        // Must match something, so ^* -> ^[^/]+ and /* -> /[^/]+
        beforeStar + "[^/]+" + END_OR_DIRECTORY
      } else {
        // * -> [^/]*
        beforeStar + "[^/]*" + END_OR_DIRECTORY
      }
    } else {
      source
    }
  }

  /** Convert the JavaScript regex produced by node-ignore to the equivalent Java regex
    * JavaScript ignores a backslash before a letter with no special meaning, where Java rejects it or
    * gives it another one. The two also differ on [, & and an empty range inside a range.
    */
  def toJavaSyntax(source: String): String = {
    val result  = new StringBuilder()
    var inRange = false
    var i       = 0

    while (i < source.length) {
      val char = source.charAt(i)
      if (char == '\\' && i + 1 < source.length) {
        val (escape, length) = toJavaEscape(source, i + 1, inRange)
        result.append(escape)
        i += 1 + length
      } else if (inRange) {
        if (char == '[' || char == '&') result.append(ESCAPE)
        if (char == ']') inRange = false
        result.append(char)
        i += 1
      } else if (source.startsWith("[]", i)) {
        result.append("(?!)") // Matches nothing
        i += 2
      } else {
        inRange = char == '['
        result.append(char)
        i += 1
      }
    }

    result.toString
  }

  private def isLetter(char: Char): Boolean =
    (char >= 'a' && char <= 'z') || (char >= 'A' && char <= 'Z')

  private def isOctal(char: Char): Boolean = char >= '0' && char <= '7'

  private def toHexEscape(code: Int): String = f"\\x$code%02x"

  /** Convert the JavaScript escape after a backslash, returns Java regex & length of source used */
  private def toJavaEscape(source: String, index: Int, inRange: Boolean): (String, Int) = {
    def isHex(length: Int): Boolean = {
      val digits = source.slice(index + 1, index + 1 + length)
      digits.length == length && digits.forall(c => "0123456789abcdefABCDEF".indexOf(c.toInt) >= 0)
    }

    val next = source.charAt(index)
    next match {
      case 'b' if inRange => ("\\x08", 1)
      case 'B' if inRange => ("B", 1)
      case 'v'            => ("\\x0B", 1)
      case 'c' if source.lift(index + 1).exists(isLetter) =>
        (toHexEscape(source.charAt(index + 1) % 32), 2) // Control character
      case 'c' => ("\\\\", 0) // Just a backslash, c is then a normal character
      case _ if isOctal(next) =>
        val digits = source.substring(index).take(if (next <= '3') 3 else 2).takeWhile(isOctal)
        (toHexEscape(Integer.parseInt(digits, 8)), digits.length)
      case 'x' if isHex(2)                 => (source.substring(index - 1, index + 3), 3)
      case 'u' if isHex(4)                 => (source.substring(index - 1, index + 5), 5)
      case c if "dDwWsSbBtnrf".contains(c) => (s"$ESCAPE$c", 1)
      case c if c.isLetterOrDigit          => (c.toString, 1)
      case c                               => (s"$ESCAPE$c", 1)
    }
  }
}
