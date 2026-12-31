/*
 Copyright (c) 2026 Kevin Jones, All rights reserved.
 */
package com.nawforce.runtime.parsers

import io.github.apexdevtools.apexparser.{ApexLexer, ApexParser}
import io.github.apexdevtools.apexparser.ApexParser.{
  BlockContext,
  ClassBodyContext,
  FieldDeclarationContext
}
import org.antlr.v4.runtime.{DefaultErrorStrategy, Parser, RuleContext, Token}

/** Keeps the `;` of a field declaration that has nothing after its `=`. The default is to discard an
  * unexpected token if the one after it would fit. After `Integer x = ;` that discards the `;` and
  * reads the next declaration as the missing expression, so it is reported as well.
  *
  * This is only for fields, and only when another class member could follow. Otherwise a `;` is more
  * likely to be a stray one, and keeping it causes further errors or ends the enclosing block early.
  */
private[parsers] class ApexErrorStrategy extends DefaultErrorStrategy {
  override protected def singleTokenDeletion(recognizer: Parser): Token = {
    val tokens = recognizer.getInputStream
    val isFieldEnd = tokens.LA(1) == ApexLexer.SEMI && tokens.LA(-1) == ApexLexer.ASSIGN &&
      isInField(recognizer.getContext) && canStartMember(recognizer, tokens.LA(2))
    if (isFieldEnd) null else super.singleTokenDeletion(recognizer)
  }

  private def canStartMember(recognizer: Parser, tokenType: Int): Boolean = {
    val atn = recognizer.getInterpreter.atn
    atn.nextTokens(atn.ruleToStartState(ApexParser.RULE_classBodyDeclaration)).contains(tokenType)
  }

  @scala.annotation.tailrec
  private def isInField(context: RuleContext): Boolean = context match {
    case null | _: BlockContext | _: ClassBodyContext => false
    case _: FieldDeclarationContext                   => true
    case _                                            => isInField(context.parent)
  }
}
