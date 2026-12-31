/*
 Copyright (c) 2020 Kevin Jones, All rights reserved.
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

import com.nawforce.pkgforce.diagnostics.{Diagnostic, DiagnosticId, Issue, SYNTAX_CATEGORY}
import com.nawforce.pkgforce.path.{Location, PathLike}
import io.github.apexdevtools.apexparser.ApexLexer
import org.antlr.v4.runtime.{BaseErrorListener, Parser, RecognitionException, Recognizer, Token}

import scala.collection.compat.immutable.ArraySeq
import scala.collection.mutable

class CollectingErrorListener(path: PathLike) extends BaseErrorListener {
  var _issues: mutable.ArrayBuffer[Issue] = _

  private val verboseEofPattern = """mismatched input '<EOF>' expecting \{.*""".r

  private final val MalformedMultilineMessage =
    "Malformed multi-line string literal, the body of '''...''' must start on a new line"

  private final val BareCRMultilineMessage =
    "Malformed multi-line string literal, the opening ''' must be followed by LF or CRLF, not a bare CR"

  private final val MaxUsefulEofMessageLength = 160

  override def syntaxError(
    recognizer: Recognizer[_, _],
    offendingSymbol: Any,
    line: Int,
    charPositionInLine: Int,
    msg: String,
    e: RecognitionException
  ): Unit = {
    if (_issues == null)
      _issues = new mutable.ArrayBuffer[Issue]()
    else if (isMalformedMultilineAt(Location(line, charPositionInLine)))
      return

    val improvedMsg = malformedMultilineStringMessage(recognizer, offendingSymbol)
      .orElse(InvalidEscapeMessage(recognizer, offendingSymbol, msg))
      .orElse(unterminatedStringMessage(recognizer, msg))
      .orElse(conciseEofMessage(msg))
      .getOrElse(msg)

    _issues.addOne(
      new Issue(
        path,
        Diagnostic(
          SYNTAX_CATEGORY,
          Location(line, charPositionInLine),
          improvedMsg,
          DiagnosticId.SyntaxError
        )
      )
    )
  }

  private def conciseEofMessage(message: String): Option[String] = {
    message match {
      case verboseEofPattern() if message.length > MaxUsefulEofMessageLength =>
        Some("Unexpected end of input")
      case _ => None
    }
  }

  // The body of a malformed multi-line string is a string token of its own, so the parser can also
  // report a bad escape in it. The opening has to be corrected first.
  private def isMalformedMultilineAt(location: Location): Boolean =
    _issues.lastOption.map(_.diagnostic).exists { previous =>
      previous.location == location &&
      (previous.message == MalformedMultilineMessage || previous.message == BareCRMultilineMessage)
    }

  // Any closed Apex string is a token, so a lexer error at a quote means it was not closed. The
  // original message holds the rest of the file.
  private def unterminatedStringMessage(
    recognizer: Recognizer[_, _],
    message: String
  ): Option[String] = {
    recognizer match {
      case _: ApexLexer if message.startsWith("token recognition error at: ''") =>
        Some("Unterminated string literal")
      case _ => None
    }
  }

  // Detect the `'''abc'''` / `''''''` shape — three textually adjacent string
  // tokens where the outer two are empty `''`. The lexer can't fold these into a
  // MultilineStringLiteral because the body must start on a new line, so they
  // surface as a generic "mismatched input" parser error on the middle token.
  // A WS token between the literals breaks adjacency and skips the rewrite.
  private def malformedMultilineStringMessage(
    recognizer: Recognizer[_, _],
    offendingSymbol: Any
  ): Option[String] = {
    (recognizer, offendingSymbol) match {
      case (parser: Parser, token: Token) if StringTokens.isSingleQuoted(token) =>
        val tokens = parser.getTokenStream
        val idx    = token.getTokenIndex
        if (idx > 0 && idx < tokens.size - 1) {
          val prev = tokens.get(idx - 1)
          val next = tokens.get(idx + 1)
          if (
            prev.getType == ApexLexer.StringLiteral &&
            next.getType == ApexLexer.StringLiteral &&
            prev.getText == "''" &&
            next.getText == "''" &&
            prev.getStopIndex + 1 == token.getStartIndex &&
            token.getStopIndex + 1 == next.getStartIndex
          )
            Some(
              if (token.getText.startsWith("'\r")) BareCRMultilineMessage
              else MalformedMultilineMessage
            )
          else
            None
        } else None
      case _ => None
    }
  }

  def issues: ArraySeq[Issue] = {
    if (_issues != null)
      ArraySeq.unsafeWrapArray(_issues.toArray)
    else
      Issue.emptyArray
  }
}
