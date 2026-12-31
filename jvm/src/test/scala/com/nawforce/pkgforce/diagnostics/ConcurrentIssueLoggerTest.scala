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
package com.nawforce.pkgforce.diagnostics

import com.nawforce.pkgforce.path.{Location, PathLike}
import com.nawforce.runtime.platform.Path
import org.scalatest.funsuite.AnyFunSuite

import java.util.concurrent.{CyclicBarrier, Executors, TimeUnit}

class ConcurrentIssueLoggerTest extends AnyFunSuite {

  private val workers         = 8
  private val issuesPerWorker = 2000
  private val sharedPath      = Path("/project/Shared.cls")

  private def issue(path: PathLike, category: DiagnosticCategory, message: String): Issue =
    Issue(path, Diagnostic(category, Location(1), message))

  /** Run an operation many times on each of several threads, starting them together. */
  private def concurrently(op: (Int, Int) => Unit): Unit = {
    val barrier  = new CyclicBarrier(workers)
    val executor = Executors.newFixedThreadPool(workers)
    try {
      val futures = (0 until workers).map(worker =>
        executor.submit(new Runnable {
          override def run(): Unit = {
            barrier.await()
            (0 until issuesPerWorker).foreach(op(worker, _))
          }
        })
      )
      futures.foreach(_.get(60, TimeUnit.SECONDS))
    } finally {
      executor.shutdownNow()
    }
  }

  test("Issues added to one path by several threads are all kept") {
    val logger = new IssueLogger()
    concurrently((worker, index) =>
      logger.add(issue(sharedPath, SYNTAX_CATEGORY, s"$worker-$index"))
    )

    assert(logger.issues.map(_.diagnostic.message).toSet.size == workers * issuesPerWorker)
  }

  test("Issues added to different paths by several threads are all kept") {
    val logger = new IssueLogger()
    concurrently((worker, index) =>
      logger.add(issue(Path(s"/project/C${worker}_$index.cls"), MISSING_CATEGORY, "Missing"))
    )

    assert(logger.issues.size == workers * issuesPerWorker)
    assert(logger.hasUpdatedIssues.length == workers * issuesPerWorker)
    assert(IssueAnalysis.getMissing(logger).size == workers * issuesPerWorker)
  }

  test("Issues added while unused issues are being replaced are all kept") {
    val logger = new IssueLogger()
    concurrently((worker, index) =>
      if (worker == 0)
        IssueProviderOps.replaceUnusedIssues(
          logger,
          sharedPath,
          Seq(issue(sharedPath, UNUSED_CATEGORY, "Unused"))
        )
      else
        logger.add(issue(sharedPath, SYNTAX_CATEGORY, s"$worker-$index"))
    )

    val syntaxIssues = logger.issues.filter(_.diagnostic.category == SYNTAX_CATEGORY)
    assert(syntaxIssues.size == (workers - 1) * issuesPerWorker)
  }
}
