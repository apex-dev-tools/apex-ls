/*
 Copyright (c) 2025 Kevin Jones, All rights reserved.
 */
package com.nawforce.pkgforce.sfdx

import scala.util.matching.Regex

/** EXACT port of node-ignore 5.3.2 regex transformation using hybrid approach */
object NodeIgnoreExact {

  private val EMPTY          = ""
  private val SPACE          = " "
  private val ESCAPE         = "\\"
  private val METACHARACTERS = "\\$.|*+(){^"

  /** The characters matched by \s in JavaScript, in Java it only matches the ASCII ones */
  private[sfdx] val WHITESPACE =
    "[\\s\\u00A0\\u1680\\u2000-\\u200A\\u2028\\u2029\\u202F\\u205F\\u3000\\uFEFF]"

  def makeRegex(pattern: String): String = {
    var source = pattern

    // Keep original pattern for reference in some transformations
    val originalPattern = pattern

    // REPLACER 1: Remove BOM
    source = source.replaceFirst("^\\uFEFF", EMPTY)

    // REPLACER 2: Trailing spaces
    val trailingSpaceRegex = s"((?:\\\\\\\\)*?)(\\\\?$WHITESPACE+)$$".r
    source = trailingSpaceRegex.replaceAllIn(
      source,
      m => {
        val m1 = m.group(1)
        val m2 = m.group(2)
        Regex.quoteReplacement(m1 + (if (m2.indexOf('\\') == 0) SPACE else EMPTY))
      }
    )

    // REPLACER 3: Replace (\ ) with ' '
    val escapeSpaceRegex = s"(\\\\+?)$WHITESPACE".r
    source = escapeSpaceRegex.replaceAllIn(
      source,
      m => {
        val m1     = m.group(1)
        val length = m1.length
        Regex.quoteReplacement(m1.substring(0, length - length % 2) + SPACE)
      }
    )

    // REPLACER 4: Escape metacharacters
    source = source.flatMap { char =>
      if (METACHARACTERS.indexOf(char.toInt) >= 0) s"$ESCAPE$char" else char.toString
    }

    // REPLACER 5: ? -> [^/] (CUSTOM IMPLEMENTATION)
    source = PatternUtils.replaceQuestionMarks(source)

    // REPLACER 6: Leading slash
    val leadingSlashRegex = "^/".r
    source = leadingSlashRegex.replaceFirstIn(source, "^")

    // REPLACER 7: Replace other slashes
    source = source.replace("/", "\\/")

    // REPLACER 8: Leading **/ pattern
    val leadingDoubleStarRegex = "^\\^*\\\\\\*\\\\\\*\\\\/".r
    source = leadingDoubleStarRegex.replaceFirstIn(source, Regex.quoteReplacement("^(?:.*\\/)?"))

    // REPLACER 9: Starting replacer (CUSTOM IMPLEMENTATION)
    source = PatternUtils.addStartingAnchor(source, originalPattern)

    // REPLACER 10: Two globstars /** (CUSTOM IMPLEMENTATION)
    source = PatternUtils.replaceTwoGlobstars(source)

    // REPLACER 11: Normal intermediate wildcards (CUSTOM IMPLEMENTATION)
    source = PatternUtils.replaceIntermediateWildcards(source)

    // REPLACER 12: Unescape (first one) (CUSTOM IMPLEMENTATION)
    source = PatternUtils.replaceUnescapePattern(source)

    // REPLACER 13: Unescape (second one)
    source = source.replace("\\\\", ESCAPE)

    // REPLACER 14: Range notation [a-z]
    val rangeRegex = "(\\\\)?\\[([^\\]/]*?)(\\\\*)($|\\])".r
    source = rangeRegex.replaceAllIn(
      source,
      m => {
        val range     = m.group(2)
        val endEscape = m.group(3)
        val close     = m.group(4)

        Regex.quoteReplacement(
          if (m.group(1) == ESCAPE)
            s"\\[$range${cleanRangeBackSlash(endEscape)}$close"
          else if (close == "]" && endEscape.length % 2 == 0)
            s"[${sanitizeRange(range)}$endEscape]"
          else
            "[]"
        )
      }
    )

    // REPLACER 15: Ending (CUSTOM IMPLEMENTATION)
    source = PatternUtils.addEndingPattern(source)

    // REPLACER 16: Trailing wildcard (CUSTOM IMPLEMENTATION)
    source = PatternUtils.replaceTrailingWildcard(source)

    // node-ignore defaults to case-insensitive matching (like git ignore), for any alphabet.
    // Scala.js does not support the Unicode flag with \b, so only use it when it is needed.
    val isAscii         = source.forall(_ < 128)
    val hasWordBoundary = source.contains("\\b") || source.contains("\\B")
    val flags           = if (isAscii || hasWordBoundary) "(?i)" else "(?iu)"
    flags + PatternUtils.toJavaSyntax(source)
  }

  private def cleanRangeBackSlash(endEscape: String): String = {
    endEscape.substring(0, endEscape.length - endEscape.length % 2)
  }

  /** Remove out of order ranges such as z-a, they match nothing but are not valid in a regex */
  private def sanitizeRange(range: String): String = {
    "([0-z])-([0-z])".r.replaceAllIn(
      range,
      m => Regex.quoteReplacement(if (m.group(1) <= m.group(2)) m.matched else EMPTY)
    )
  }
}
