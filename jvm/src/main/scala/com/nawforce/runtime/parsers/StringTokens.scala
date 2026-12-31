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

import com.nawforce.runtime.parsers.CodeParser.{ParserRuleContext, TerminalNode}
import io.github.apexdevtools.apexparser.ApexLexer
import org.antlr.v4.runtime.Token

/** The lexer names a string token for what it contains, so any of these can hold a string. The
  * parser reports the ones not allowed at their position but still keeps them in the parse tree.
  */
object StringTokens {
  private val singleQuoted: Set[Int] = Set(
    ApexLexer.StringLiteral,
    ApexLexer.LineBreakStringLiteral,
    ApexLexer.LikeEscapeStringLiteral,
    ApexLexer.InvalidStringLiteral
  )

  private val multiline: Set[Int] =
    Set(ApexLexer.MultilineStringLiteral, ApexLexer.InvalidMultilineStringLiteral)

  val all: Set[Int] = singleQuoted ++ multiline

  def isSingleQuoted(token: Token): Boolean = singleQuoted.contains(token.getType)

  def isValidInApex(token: Token): Boolean =
    token.getType == ApexLexer.StringLiteral || token.getType == ApexLexer.MultilineStringLiteral

  /** Text, including quotes, of the string held by a literal context, valid or not. */
  def textOf(literal: ParserRuleContext): Option[String] = {
    CodeParser.toScala(literal.children).collectFirst {
      case node: TerminalNode if all.contains(node.getSymbol.getType) => node.getText
    }
  }
}
