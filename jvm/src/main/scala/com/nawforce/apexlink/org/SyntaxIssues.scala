/*
 Copyright (c) 2026 Kevin Jones, All rights reserved.
 */
package com.nawforce.apexlink.org

import com.nawforce.pkgforce.diagnostics.{Diagnostic, Issue, IssueLogger, SYNTAX_CATEGORY}
import com.nawforce.pkgforce.path.PathLike

private[org] object SyntaxIssues {

  /** Run an operation that clears the issues of paths whose source has not changed, keeping their
    * syntax issues. These are logged when a source is parsed so validating again can not be relied
    * on to restore them.
    *
    * Kept issues replace any logged by the operation. Validation may have to parse a method body
    * again, and that can report the same error with a different message or location.
    */
  def retain[T](logger: IssueLogger, paths: Iterable[PathLike])(op: => T): T = {
    val retained = paths.toSeq.distinct
      .map(path => (path, logger.getDiagnostics(path).filter(isSyntax)))
      .filter(_._2.nonEmpty)

    val result = op

    retained.foreach { case (path, diagnostics) =>
      val others = logger.pop(path).filterNot(issue => isSyntax(issue.diagnostic))
      logger.push(path, diagnostics.map(Issue(path, _)) ++ others)
    }
    result
  }

  private def isSyntax(diagnostic: Diagnostic): Boolean = diagnostic.category == SYNTAX_CATEGORY
}
