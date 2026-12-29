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
package com.nawforce.runtime.parsers

import io.github.apexdevtools.apexparser.ApexParser.{LiteralContext, WhenLiteralContext}
import org.antlr.v4.runtime.{Parser, Recognizer, Token}

/** Rewrites the parser's `invalid string literal <text>` to name the escape that was rejected, as
  * the text can be long and does not say what is wrong with it.
  */
private[parsers] object InvalidEscapeMessage {
  private final val ParserPrefix = "invalid string literal "

  private val escapes =
    """(?is)\\(?:[ \t]*(?:\r\n|[\r\n\f\x0B\x85\x{2028}\x{2029}])|u[0-9a-f]{4}|.)""".r
  private val commonEscape = """(?i)\\(?:[btnfr"'\\]|u[0-9a-f]{4})""".r
  private val spaceEscape  = """(?i)\\s""".r
  private val likeEscape   = """\\[_%]""".r

  def apply(recognizer: Recognizer[_, _], offendingSymbol: Any, message: String): Option[String] = {
    (recognizer, offendingSymbol) match {
      case (parser: Parser, token: Token) if message.startsWith(ParserPrefix) =>
        rejectedEscape(token.getText, isApexString(parser))
          .map(escape => s"Invalid escape sequence '$escape' in string")
      case _ => None
    }
  }

  private def isApexString(parser: Parser): Boolean = parser.getContext match {
    case _: LiteralContext | _: WhenLiteralContext => true
    case _                                         => false
  }

  private def rejectedEscape(text: String, isApex: Boolean): Option[String] = {
    // An escaped line break is either a valid continuation or can't be shown on one line
    val candidates = escapes
      .findAllIn(text)
      .filterNot(escape => commonEscape.matches(escape) || escape.exists(isLineBreak))
      .toSeq
    if (isApex)
      candidates.find(!spaceEscape.matches(_))
    else
      // The LIKE escapes are allowed after LIKE, so only blame them when nothing else is wrong
      candidates.find(!likeEscape.matches(_)).orElse(candidates.headOption)
  }

  private def isLineBreak(char: Char): Boolean = "\r\n\f\u000B\u0085\u2028\u2029".contains(char)
}
