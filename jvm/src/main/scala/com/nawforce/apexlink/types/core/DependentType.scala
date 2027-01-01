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

package com.nawforce.apexlink.types.core

import com.nawforce.apexlink.finding.TypeResolver
import com.nawforce.apexlink.finding.TypeResolver.TypeCache
import com.nawforce.apexlink.memory.SkinnySet
import com.nawforce.apexlink.names.TypeNames
import com.nawforce.apexlink.org.OPM
import com.nawforce.apexlink.types.apex.ApexClassDeclaration
import com.nawforce.apexlink.types.other.{Component, Interview, Label, Page}
import com.nawforce.apexlink.types.schema.SObjectDeclaration

import scala.collection.mutable

/** Base for supporting type level dependency analysis. This builds on the fine grained dependency
  * handling found in Dependency & DependencyHolder. Type level analysis is more useful for the API
  * as it more directly maps to file updates that drive invalidation handling.
  *
  * The holders of dependencies on this type are stored to allow them to be queried as needed.
  *
  * This supports both side of type level dependencies. As as a type with dependencies you must
  * implement the gatherDependents methods which enables the calling of propagateOuterDependencies
  * to inform dependents of the dependency.
  */
trait DependentType extends TypeDeclaration {

  /** The owning package, this is needed to disambiguate but restricts where DependentType can be
    * used currently.
    */
  val module: OPM.Module

  /** TypeId for this type */
  lazy val typeId: TypeId = TypeId(module, typeName)

  /** TypeId for outer type (might be self) */
  lazy val outerTypeId: TypeId = outerTypeName.map(TypeId(module, _)).getOrElse(typeId)

  /** Current set of holders from this TypeDeclaration */
  private var typeDependencyHolders: SkinnySet[TypeId] = _

  /** Get current dependency holders */
  def getTypeDependencyHolders: SkinnySet[TypeId] = {
    Option(typeDependencyHolders).getOrElse(DependentType.emptyTypeDependencyHolders)
  }

  /** Set type dependency holders, useful when carrying forward dependencies when a type if being
    * replaced.
    */
  def setTypeDependencyHolders(holders: SkinnySet[TypeId]): Unit = {
    typeDependencyHolders = holders
  }

  def removeTypeDependencyHolder(typeId: TypeId): Unit = {
    getTypeDependencyHolders.remove(typeId)
  }

  /** Add a single type dependency holders for this type.
    */
  def addTypeDependencyHolder(typeId: TypeId): Unit = {
    if (typeId != this.typeId) {
      if (
        typeDependencyHolders == null || typeDependencyHolders == DependentType.emptyTypeDependencyHolders
      )
        typeDependencyHolders = new SkinnySet()
      typeDependencyHolders.add(typeId)
    }
  }

  /** Collect set of TypeIds that this declaration is dependent on.
    *
    * You can filter to include only Apex dependencies and only outer classes of those. If
    * outerTypesOnly is false then a dependency on an inner class will add both the TypeId for the
    * inner class and it's outer class to make determining if a class is a dependency easier for
    * callers.
    */
  def gatherDependencies(
    dependents: mutable.Set[TypeId],
    apexOnly: Boolean,
    outerTypesOnly: Boolean,
    typeCache: TypeCache
  ): Unit

  /** Helper to update other types that you hold a dependency on them. Typically this need to be
    * called after first creating a new type.
    */
  def propagateOuterDependencies(typeCache: TypeCache): Unit = {
    val dependsOn = mutable.Set[TypeId]()
    gatherDependencies(dependsOn, apexOnly = false, outerTypesOnly = true, typeCache)
    propagateOuterDependencies(dependsOn)
  }

  protected def propagateOuterDependencies(dependsOn: Iterable[TypeId]): Unit = {
    dependsOn.foreach(dependentTypeName =>
      getOutermostDeclaration(dependentTypeName).map(_.addTypeDependencyHolder(this.typeId))
    )
  }

  private def getOutermostDeclaration(typeId: TypeId): Option[DependentType] = {
    TypeResolver(typeId.typeName, typeId.module) match {
      case Right(td: DependentType) =>
        td.outerTypeName
          .map(ot => getOutermostDeclaration(TypeId(typeId.module, ot)))
          .getOrElse(Some(td))
      case Right(_) => None
      case Left(_)  => None
    }
  }
}

object DependentType {
  val emptyTypeDependencyHolders: SkinnySet[TypeId] = new SkinnySet[TypeId]()

  /** Helper for converting a set of Dependents into a set of TypeIds */
  def dependentsToTypeIds(
    module: OPM.Module,
    dependents: mutable.Set[Dependent],
    apexOnly: Boolean,
    outerTypesOnly: Boolean,
    dependsOn: mutable.Set[TypeId]
  ): Unit = {
    dependents.foreach {
      case ad: ApexClassDeclaration =>
        dependsOn.add(ad.outerTypeId)
        if (!outerTypesOnly) dependsOn.add(ad.typeId)
      case co: SObjectDeclaration if !apexOnly => dependsOn.add(co.typeId)
      case _: Label if !apexOnly               => dependsOn.add(TypeId(module, TypeNames.Label))
      case _: Interview if !apexOnly           => dependsOn.add(TypeId(module, TypeNames.Interview))
      case _: Page if !apexOnly                => dependsOn.add(TypeId(module, TypeNames.Page))
      case _: Component if !apexOnly           => dependsOn.add(TypeId(module, TypeNames.Component))
      case _                                   => ()
    }
  }

}
