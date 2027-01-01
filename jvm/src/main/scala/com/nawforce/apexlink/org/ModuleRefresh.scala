/*
 Copyright (c) 2022 Kevin Jones, All rights reserved.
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

package com.nawforce.apexlink.org

import com.nawforce.apexlink.finding.TypeResolver.TypeCache
import com.nawforce.apexlink.names.TypeNames
import com.nawforce.apexlink.names.TypeNames.TypeNameUtils
import com.nawforce.apexlink.opcst.OutlineParserFullDeclaration
import com.nawforce.apexlink.types.apex.{
  ApexClassDeclaration,
  FullDeclaration,
  SummaryDeclaration,
  TriggerDeclaration
}
import com.nawforce.apexlink.types.core.{DependencyHolder, DependentType, TypeId}
import com.nawforce.apexlink.types.other.{
  Component,
  ComponentDeclaration,
  InterviewDeclaration,
  LabelDeclaration,
  PageDeclaration
}
import com.nawforce.apexlink.types.platform.PlatformTypes
import com.nawforce.pkgforce.diagnostics.LoggerOps
import com.nawforce.pkgforce.documents._
import com.nawforce.pkgforce.names.{EncodedName, Name, TypeName}
import com.nawforce.pkgforce.path.PathLike
import com.nawforce.pkgforce.stream._
import com.nawforce.runtime.parsers.SourceData

import scala.collection.immutable.ArraySeq
import scala.collection.mutable

trait ModuleRefresh {
  self: OPM.Module =>

  def refreshInternal(existingLabels: LabelDeclaration): Seq[(TypeId, Set[TypeId])] = {
    val newLabels = createLabelDeclaration()
    val holders   = existingLabels.getTypeDependencyHolders
    newLabels.setTypeDependencyHolders(holders)
    replaceType(newLabels.typeName, Some(newLabels))
    newLabels.safeValidate()
    Seq((newLabels.typeId, holders.toSet))
  }

  /* Replace a path, returns the TypeId of the type that was updated and a Set of TypeIds for the dependency
   * holders of that type. */
  def refreshInternal(path: PathLike): Seq[(TypeId, Set[TypeId])] = {
    PlatformTypes.withLoadingObserver(schemaSObjectType) {

      checkPathInPackageOrThrow(path)
      val doc = MetadataDocument(path).getOrElse(
        throw new IllegalArgumentException(s"Metadata type is not supported for '$path'")
      )
      refreshDocument(doc)
    }
  }

  /* Other files for the same class or trigger. Updating the index clears their issues as well, but they
   * generally are not parsed again. */
  private def relatedApexPaths(doc: MetadataDocument): Seq[PathLike] = {
    doc match {
      case _: ApexClassDocument | _: ApexClassMetaDocument | _: ApexTriggerDocument |
          _: ApexTriggerMetaDocument =>
        val typeName = doc.controllingTypeName(namespace)
        val cachedPath = getDependentType(typeName).collect { case summary: SummaryDeclaration =>
          summary.location.path
        }
        index
          .get(doc.controllingNature, typeName)
          .map(_.path)
          .filterNot(path => path == doc.path || cachedPath.contains(path))
      case _ => Seq.empty
    }
  }

  private def refreshDocument(doc: MetadataDocument): Seq[(TypeId, Set[TypeId])] = {
    val (sourceOpt, deleted) = doc match {
      case _: LabelsDocument | _: PageDocument | _: ComponentDocument | _: FlowDocument =>
        // Their generators read the source and report any read errors.
        (None, !doc.path.isFile)
      case _ =>
        val source = resolveSource(doc.path)
        (source, source.isEmpty)
    }
    val replacement = if (deleted) remainingApexSource(doc) else None
    val retainedPaths =
      relatedApexPaths(doc).filterNot(path => replacement.exists(_._1.path == path))
    SyntaxIssues.retain(pkg.org.issues, retainedPaths) {
      updateDocument(doc, sourceOpt, deleted, replacement)
    }
  }

  private def remainingApexSource(doc: MetadataDocument): Option[(MetadataDocument, SourceData)] = {
    doc match {
      case _: ApexClassDocument | _: ApexTriggerDocument =>
        val remaining = index
          .get(doc.nature, doc.typeName(namespace))
          .filter(other => other.path != doc.path && other.path.exists)
        val metaDocs = remaining.collect { case meta: MetaMetadataDocument => meta }
        if (metaDocs.isEmpty || metaDocs.exists(_.isActive)) {
          remaining
            .find(_.nature == doc.nature)
            .flatMap(other => resolveSource(other.path).map(source => (other, source)))
        } else {
          None
        }
      case _ => None
    }
  }

  private def updateDocument(
    doc: MetadataDocument,
    sourceOpt: Option[SourceData],
    deleted: Boolean,
    replacement: Option[(MetadataDocument, SourceData)]
  ): Seq[(TypeId, Set[TypeId])] = {
    // Update internal document tracking
    if (deleted) {
      pkg.org.issueManager.pop(doc.path)
      if (!index.remove(doc)) {
        LoggerOps.debug(s"Refresh of deleted ${doc.path} was not in use, ignoring.")
        return Seq()
      }
    } else if (!index.upsert(doc)) {
      LoggerOps.debug(s"Refresh of non-index file ${doc.path}.")
      return Seq()
    }

    doc match {
      case _: ApexClassDocument | _: ApexTriggerDocument =>
        getDependentType(doc.typeName(namespace)).foreach(detachApexHolders)
      case _ => ()
    }

    // Create type & forward holders to limit need for invalidation chaining
    replacement match {
      case Some((survivor: ApexClassDocument, source)) => restoreClass(doc, survivor, source)
      case Some((survivor, source)) => updateTypes(doc, createTypes(survivor, Some(source)))
      case None                     => updateTypes(doc, createTypes(doc, sourceOpt))
    }
  }

  /* Load as StreamDeployer does, so that the same classes are available as after a cold load. The outline
   * parser accepts errors in method bodies, the full parser is used if it, or validation, fails. */
  private def restoreClass(
    doc: MetadataDocument,
    survivor: ApexClassDocument,
    source: SourceData
  ): Seq[(TypeId, Set[TypeId])] = {
    OutlineParserFullDeclaration
      .toFullDeclaration(survivor, source, this)
      .flatMap(newType => {
        val holders = replaceWithHolders(newType)
        Option.when(newType.tryValidate())(Seq((TypeId(this, doc.typeName(namespace)), holders)))
      })
      .getOrElse(
        updateTypes(
          doc,
          Some(FullDeclaration.create(this, survivor, source, forceConstruct = false).toSeq)
        )
      )
  }

  private def updateTypes(
    doc: MetadataDocument,
    newDeclarations: Option[Seq[DependentType]]
  ): Seq[(TypeId, Set[TypeId])] = {
    newDeclarations match {
      case None => reValidateControllingType(doc) // doc can't create a type (i.e. meta files)
      case Some(newTypes) =>
        val typeId = TypeId(this, doc.typeName(namespace))
        if (newTypes.nonEmpty) {
          newTypes.map(newType => {
            val previousControllers =
              getDependentType(newType.typeName).map(detachVisualforceHolders).getOrElse(Set.empty)
            val holders = replaceWithHolders(newType)
            newType.safeValidate()
            updateControllerUsage(newType, previousControllers)
            (typeId, holders)
          })
        } else {
          val holders = typeHolders(typeId.typeName)
          removeTypes(doc)
          Seq((typeId, holders.toSet))
        }
    }
  }

  private def typeHolders(typeName: TypeName) =
    getDependentType(typeName)
      .map(_.getTypeDependencyHolders)
      .getOrElse(DependentType.emptyTypeDependencyHolders)

  /* Replace a type, forwarding the holders of the existing type, which are returned. */
  private def replaceWithHolders(newType: DependentType): Set[TypeId] = {
    val holders = typeHolders(newType.typeName)
    newType.setTypeDependencyHolders(holders)
    replaceType(newType.typeName, Some(newType))
    holders.toSet
  }

  private def detachApexHolders(td: DependentType): Unit = {
    val affectedTypes = mutable.Set[TypeId]()

    def detach(holder: DependencyHolder): Unit = {
      holder.dependencies().foreach { dependent =>
        dependent.removeDependencyHolder(holder)
        dependent match {
          case apex: ApexClassDeclaration => affectedTypes.add(apex.outerTypeId)
          case member: DependencyHolder =>
            member.thisTypeIdOpt.foreach(id =>
              id.module.moduleType(id.typeName).collect { case apex: ApexClassDeclaration =>
                affectedTypes.add(apex.outerTypeId)
              }
            )
          case _ => ()
        }
      }
    }

    def detachClass(apex: ApexClassDeclaration): Unit = {
      detach(apex)
      apex.blocks.foreach(detach)
      apex.localFields.foreach(detach)
      apex.localConstructors.foreach(detach)
      apex.localMethods.foreach(detach)
      apex.nestedTypes.foreach(detachClass)
    }

    td match {
      case apex: ApexClassDeclaration  => detachClass(apex)
      case trigger: TriggerDeclaration => detach(trigger)
      case _                           => ()
    }

    affectedTypes -= td.typeId
    affectedTypes.foreach { id =>
      id.module.moduleType(id.typeName).collect { case apex: ApexClassDeclaration =>
        apex.removeTypeDependencyHolder(td.typeId)
      }
      pkg.org.pluginsManager.scheduleTypeAnalysis(id)
    }
  }

  private[org] def visualforceControllers(td: DependentType): Set[TypeId] = {
    td match {
      case pages: PageDeclaration => pages.localControllerDependencies
      case _: ComponentDeclaration =>
        val controllers = mutable.Set[TypeId]()
        td.gatherDependencies(controllers, apexOnly = true, outerTypesOnly = true, new TypeCache())
        controllers.toSet
      case _ => Set.empty
    }
  }

  private def detachVisualforceHolders(td: DependentType): Set[TypeId] = {
    val holders: Seq[DependencyHolder] = td match {
      case pages: PageDeclaration => pages.localPages
      case components: ComponentDeclaration =>
        components.components.collect { case component: Component => component }
      case _ => Seq.empty
    }
    holders.foreach(holder => holder.dependencies().foreach(_.removeDependencyHolder(holder)))
    visualforceControllers(td)
  }

  private def updateControllerUsage(td: DependentType, previous: Set[TypeId]): Unit = {
    val current = visualforceControllers(td)
    val removed = previous diff current
    (removed ++ (current diff previous)).foreach { id =>
      if (removed.contains(id)) {
        id.module.moduleType(id.typeName).collect { case controller: DependentType =>
          controller.removeTypeDependencyHolder(td.typeId)
        }
      }
      pkg.org.pluginsManager.scheduleTypeAnalysis(id)
    }
  }

  /* Hack: we don't need to revalidate here but MetadataValidator wipes out all diagnostics so if we don't
   * validate we can save to cache without important diagnostics, especially the Missing ones which will
   * break invalidation handling. */
  private def reValidateControllingType(doc: MetadataDocument): Seq[(TypeId, Set[TypeId])] = {
    getDependentType(doc.controllingTypeName(namespace)) match {
      case Some(summary: SummaryDeclaration) =>
        // Validating a summary does not log its issues, they were restored from the cache on loading
        refreshInternal(summary.location.path)
      case other =>
        other.foreach(_.safeValidate())
        Seq()
    }
  }

  private def getDependentType(typeName: TypeName): Option[DependentType] = {
    types
      .get(typeName)
      .flatMap {
        case dt: DependentType => Some(dt)
        case _                 => None
      }
  }

  private def removeTypes(doc: MetadataDocument): Unit = {
    doc match {
      case doc: SObjectDocument =>
        if (doc.path.toString.endsWith("object-meta.xml"))
          removeSObjectTypes(doc.path.parent.basename)
        else
          removeSObjectTypes(doc.path.basename.replaceFirst("\\.object$", ""))
      case _: SObjectFieldDocument | _: SObjectFieldSetDocument | _: SObjectSharingReasonDocument =>
        val sObjectDir = doc.path.parent.parent
        removeSObjectTypes(sObjectDir.basename)
      case _ =>
        types.remove(doc.typeName(namespace)).foreach(_.dead = true)
    }
  }

  private def removeSObjectTypes(sobjectName: String): Unit = {
    val name = EncodedName(sobjectName)
    if (name.ext.contains(Name("c"))) {
      val typeName = TypeName(name.fullName, Nil, Some(TypeNames.Schema))
      val objectNames = Seq(
        typeName,
        typeName.withNameReplace("__c$", "__Share"),
        typeName.withNameReplace("__c$", "__Feed"),
        typeName.withNameReplace("__c$", "__History")
      )
      objectNames.foreach(typeName => schemaSObjectType.remove(typeName.name))
      objectNames.foreach(typeName => types.remove(typeName).foreach(_.dead = true))
    }
  }

  private def createLabelDeclaration(): LabelDeclaration = {
    LabelDeclaration(this).merge(metadataStream(LabelNature, LabelGenerator.iterator(index)))
  }

  private def metadataStream(
    nature: MetadataNature,
    events: => Iterator[PackageEvent]
  ): PackageStream = {
    index.revalidate(nature)
    val stream = new PackageStream(ArraySeq.unsafeWrapArray(events.toArray))
    stream.issues.foreach(_.issues.foreach(pkg.org.issues.add))
    stream
  }

  private def createTypes(
    doc: MetadataDocument,
    source: Option[SourceData]
  ): Option[Seq[DependentType]] = {
    doc match {
      case _: ApexTriggerMetaDocument | _: ApexClassMetaDocument => None
      case _ => Some(createSupportedTypes(doc, source))
    }
  }

  private def createSupportedTypes(
    doc: MetadataDocument,
    source: Option[SourceData]
  ): Seq[DependentType] = {
    doc match {
      case doc: ApexClassDocument =>
        source.flatMap(s => FullDeclaration.create(this, doc, s, forceConstruct = true)).toSeq

      case _: ApexTriggerDocument =>
        source.flatMap(s => TriggerDeclaration.create(this, doc.path, s)).toSeq

      case _: SObjectLike | _: SObjectFieldDocument | _: SObjectFieldSetDocument |
          _: SObjectSharingReasonDocument =>
        val controllingTypeName = doc.controllingTypeName(namespace)
        val docs                = index.get(SObjectNature, controllingTypeName)
        if (docs.nonEmpty) {
          val deployer = new SObjectDeployer(this)
          val sobjects = deployer.createSObjects(
            SObjectGenerator
              .toEvents(docs)
              .buffered
          )
          sobjects.foreach(sobject =>
            schemaSObjectType.add(sobject.typeName.name, hasFieldSets = true)
          )
          sobjects.toIndexedSeq
        } else {
          Seq()
        }
      case _: LabelsDocument =>
        Seq(createLabelDeclaration())

      case _: PageDocument =>
        Seq(PageDeclaration(this).merge(metadataStream(PageNature, PageGenerator.iterator(index))))

      case _: ComponentDocument =>
        Seq(
          ComponentDeclaration(this)
            .merge(metadataStream(ComponentNature, ComponentGenerator.iterator(index)))
        )

      case _: FlowDocument =>
        Seq(
          InterviewDeclaration(this)
            .merge(metadataStream(FlowNature, FlowGenerator.iterator(index)))
        )
    }
  }

  private def checkPathInPackageOrThrow(path: PathLike): Unit = {
    if (!index.isVisibleFile(path))
      throw new IllegalArgumentException(s"Metadata is not part of this package for '$path'")
  }

  private def resolveSource(path: PathLike): Option[SourceData] = {
    path.readSourceData() match {
      case Left(_)     => None
      case Right(data) => Some(data)
    }
  }
}
