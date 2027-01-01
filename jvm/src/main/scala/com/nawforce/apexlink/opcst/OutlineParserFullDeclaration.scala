/*
 * Copyright (c) 2022 FinancialForce.com, inc. All rights reserved
 */
package com.nawforce.apexlink.opcst

import io.github.apexdevtools.oparser.OutlineParser
import com.nawforce.apexlink.cst.{ClassDeclaration, EnumDeclaration, InterfaceDeclaration}
import com.nawforce.apexlink.names.TypeNames.TypeNameUtils
import com.nawforce.apexlink.org.OPM
import com.nawforce.apexlink.types.apex.{FullDeclaration, ThisType}
import com.nawforce.pkgforce.diagnostics.LoggerOps
import com.nawforce.pkgforce.documents.ClassDocument
import com.nawforce.pkgforce.modifiers.ApexModifiers
import com.nawforce.pkgforce.names.TypeName
import com.nawforce.runtime.parsers.{Source, SourceData}
import com.nawforce.runtime.platform.OutlineParserModifierOps.{
  classModifiers,
  enumModifiers,
  interfaceModifiers
}

object OutlineParserFullDeclaration {

  def toFullDeclaration(
    cls: ClassDocument,
    srcData: SourceData,
    module: OPM.Module
  ): Option[FullDeclaration] = {

    val contentsString: String = srcData.asString

    val (success, reason, td) =
      OutlineParser.parse(cls.path.toString, contentsString, ModuleClassFactory, null)
    val rv =
      if (!success) {
        LoggerOps.info(
          s"FAILED to parse ${cls.path.toString}: ${reason.getOrElse("Unknown reason")}"
        )
        None
      } else {
        try {
          td.get match {
            case ctd: ClassTypeDeclaration => toClassDeclaration(ctd, cls, srcData, module, None)
            case itd: InterfaceTypeDeclaration =>
              toInterfaceDeclaration(itd, cls, srcData, module, None)
            case etd: EnumTypeDeclaration => toEnumDeclaration(etd, cls, srcData, module, None)
            case _                        => None
          }
        } catch {
          case ex: Throwable =>
            module.log(cls.path, "CST construction from Outline parser failed", ex)
            None
        }
      }
    rv
  }

  private def toClassDeclaration(
    ctd: ClassTypeDeclaration,
    cls: ClassDocument,
    srcData: SourceData,
    module: OPM.Module,
    outerTypeName: Option[TypeName]
  ): Option[ClassDeclaration] = {

    val source: Source     = Source(cls.path, srcData, 0, 0, None)
    val thisTypeNameWithNS = TypeName(cls.name).withNamespace(module.namespace)

    OutlineParserAnnotationStrings.check(source, ctd.annotations)

    val modifierResults =
      classModifiers(
        cls.path,
        ctd.id,
        ctd.location,
        ctd.annotations,
        ctd.modifiers,
        outerTypeName.isEmpty
      )

    val thisType =
      ThisType(
        module,
        thisTypeNameWithNS,
        ApexModifiers.hasTestClassModifier(modifierResults.modifiers)
      )

    val rv = OutlineParserClassDeclaration.construct(
      cls.path,
      ctd,
      source,
      thisType,
      outerTypeName,
      modifierResults
    )
    Some(rv)
  }

  private def toInterfaceDeclaration(
    itd: InterfaceTypeDeclaration,
    cls: ClassDocument,
    srcData: SourceData,
    module: OPM.Module,
    outerTypeName: Option[TypeName]
  ): Option[InterfaceDeclaration] = {
    val source: Source     = Source(cls.path, srcData, 0, 0, None)
    val thisTypeNameWithNS = TypeName(cls.name).withNamespace(module.namespace)

    OutlineParserAnnotationStrings.check(source, itd.annotations)

    val modifierResults =
      interfaceModifiers(
        cls.path,
        itd.id,
        itd.location,
        itd.annotations,
        itd.modifiers,
        outerTypeName.isEmpty
      )

    val thisType =
      ThisType(
        module,
        thisTypeNameWithNS,
        ApexModifiers.hasTestClassModifier(modifierResults.modifiers)
      )

    val rv = OutlineParserInterfaceDeclaration.construct(
      cls.path,
      itd,
      source,
      thisType,
      outerTypeName,
      modifierResults
    )
    Some(rv)
  }

  private def toEnumDeclaration(
    etd: EnumTypeDeclaration,
    cls: ClassDocument,
    srcData: SourceData,
    module: OPM.Module,
    outerTypeName: Option[TypeName]
  ): Option[EnumDeclaration] = {
    val source: Source     = Source(cls.path, srcData, 0, 0, None)
    val thisTypeNameWithNS = TypeName(cls.name).withNamespace(module.namespace)

    OutlineParserAnnotationStrings.check(source, etd.annotations)

    val modifierResults =
      enumModifiers(
        cls.path,
        etd.id,
        etd.location,
        etd.annotations,
        etd.modifiers,
        outerTypeName.isEmpty
      )

    val thisType =
      ThisType(
        module,
        thisTypeNameWithNS,
        ApexModifiers.hasTestClassModifier(modifierResults.modifiers)
      )

    val rv =
      OutlineParserEnumDeclaration.construct(etd, source, thisType, outerTypeName, modifierResults)
    Some(rv)
  }
}
