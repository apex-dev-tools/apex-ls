/*
 Copyright (c) 2026 Kevin Jones, All rights reserved.
 */
package com.nawforce.runtime.parsers

import io.github.apexdevtools.apexparser.ApexLexer
import io.github.apexdevtools.apexparser.ApexParser.{BlockContext, ClassBodyContext}
import org.antlr.v4.runtime.atn.RuleTransition
import org.antlr.v4.runtime.{DefaultErrorStrategy, Parser, RuleContext, Token}

/** Keeps a `;` that can end the statement or declaration being parsed. The default is to discard an
  * unexpected token if the one after it would fit. After `Integer x = ;` that discards the `;` and
  * reads the next declaration as the missing expression, so it is reported as well.
  */
private[parsers] class ApexErrorStrategy extends DefaultErrorStrategy {
  override protected def singleTokenDeletion(recognizer: Parser): Token = {
    if (recognizer.getInputStream.LA(1) == ApexLexer.SEMI && isTerminatorExpected(recognizer)) null
    else super.singleTokenDeletion(recognizer)
  }

  // Only looks within the current statement or class member. A `;` is also a class member of its own,
  // so looking further would keep a stray one and end the enclosing block or class early.
  private def isTerminatorExpected(recognizer: Parser): Boolean = {
    val atn = recognizer.getInterpreter.atn
    Iterator
      .iterate[RuleContext](recognizer.getContext)(_.parent)
      .takeWhile(context => context.parent != null && !isBody(context) && !isBody(context.parent))
      .exists(context => {
        val call = atn.states.get(context.invokingState).transition(0).asInstanceOf[RuleTransition]
        atn.nextTokens(call.followState).contains(ApexLexer.SEMI)
      })
  }

  private def isBody(context: RuleContext): Boolean = context match {
    case _: BlockContext | _: ClassBodyContext => true
    case _                                     => false
  }
}
