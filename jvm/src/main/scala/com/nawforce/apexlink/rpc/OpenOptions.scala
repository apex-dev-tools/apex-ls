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
package com.nawforce.apexlink.rpc

/** Options for opening a workspace, see Org.newOrg. */
case class OpenOptions private (
  parser: Option[String] = None,
  loggingLevel: Option[String] = None,
  cache: Option[Boolean] = None,
  cacheDirectory: Option[String] = None,
  indexerConfiguration: Option[(Long, Long)] = None,
  autoFlush: Option[Boolean] = None,
  unused: Option[Boolean] = None,
  unusedOnError: Option[Boolean] = None,
  blockPrefetchThreads: Option[Int] = None
) {
  def withParser(name: String): OpenOptions = {
    copy(parser = Some(name))
  }

  def withLoggingLevel(level: String): OpenOptions = {
    copy(loggingLevel = Some(level))
  }

  def withCacheDirectory(path: String): OpenOptions = {
    copy(cacheDirectory = Option(path).filter(_.nonEmpty))
  }

  def withCache(enabled: Boolean): OpenOptions = {
    copy(cache = Some(enabled))
  }

  def withIndexerConfiguration(
    rescanTriggerTimeMs: Long,
    quietPeriodForRescanMs: Long
  ): OpenOptions = {
    copy(indexerConfiguration = Some((rescanTriggerTimeMs, quietPeriodForRescanMs)))
  }

  def withAutoFlush(enabled: Boolean): OpenOptions = {
    copy(autoFlush = Some(enabled))
  }

  def withUnused(enabled: Boolean): OpenOptions = {
    copy(unused = Some(enabled))
  }

  /** Configure whether unused diagnostics are reported when a contributing source file has an
    * error. Disabled by default to reduce diagnostic noise while editing in an IDE.
    */
  def withUnusedOnError(enabled: Boolean): OpenOptions = {
    copy(unusedOnError = Some(enabled))
  }

  /** Configure how many threads parse method bodies ahead of validation during a load, zero to
    * disable. See ServerOps.setBlockPrefetchThreads, only 0, 2 or 4 are accepted. When omitted the
    * current process-wide ServerOps setting is retained. It starts at 4 when
    * APEXLS_BLOCK_PREFETCH_THREADS is unset.
    */
  def withBlockPrefetchThreads(threads: Int): OpenOptions = {
    copy(blockPrefetchThreads = Some(threads))
  }
}

object OpenOptions {
  def default(): OpenOptions = {
    new OpenOptions()
  }

  // Java compatibility method - 'default' is a reserved keyword in Java
  def create(): OpenOptions = {
    new OpenOptions()
  }
}
