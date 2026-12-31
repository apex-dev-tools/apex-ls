/*
 Copyright (c) 2026 Kevin Jones, All rights reserved.
 */
package com.nawforce.runtime.parsers

import io.github.apexdevtools.apexparser.ApexLexer
import org.antlr.v4.runtime.{DefaultErrorStrategy, Parser, Token}

/** Keeps a `;` that can end the statement or declaration being parsed. The default is to discard an
  * unexpected token if the one after it would fit. After `Integer x = ;` that discards the `;` and
  * reads the next declaration as the missing expression, so it is reported as well.
  */
private[parsers] class ApexErrorStrategy extends DefaultErrorStrategy {
  override protected def singleTokenDeletion(recognizer: Parser): Token = {
    val isTerminator = recognizer.getInputStream.LA(1) == ApexLexer.SEMI &&
      getErrorRecoverySet(recognizer).contains(ApexLexer.SEMI)
    if (isTerminator) null else super.singleTokenDeletion(recognizer)
  }
}
