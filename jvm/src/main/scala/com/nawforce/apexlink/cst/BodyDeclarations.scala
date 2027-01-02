/*
 Copyright (c) 2019 Kevin Jones, All rights reserved.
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

package com.nawforce.apexlink.cst

import com.nawforce.apexlink.finding.{RelativeTypeContext, RelativeTypeName}
import com.nawforce.apexlink.org.OrgInfo
import com.nawforce.apexlink.memory.SkinnySet
import com.nawforce.apexlink.names.{AuraEnabledTypes, TypeNames}
import com.nawforce.apexlink.types.apex.{
  ApexBlockLike,
  ApexConstructorLike,
  ApexFieldLike,
  ApexMethodLike,
  ThisType
}
import com.nawforce.apexlink.types.core._
import com.nawforce.pkgforce.diagnostics.{ERROR_CATEGORY, Issue}
import com.nawforce.pkgforce.modifiers._
import com.nawforce.pkgforce.names.{Name, TypeName}
import com.nawforce.pkgforce.parsers._
import com.nawforce.pkgforce.path.Location
import com.nawforce.runtime.parsers.CodeParser
import io.github.apexdevtools.apexparser.ApexParser._

import scala.collection.immutable.ArraySeq
import scala.collection.mutable

abstract class ClassBodyDeclaration(modifierResults: ModifierResults)
    extends CST
    with DependencyHolder
    with DocumentedDeclaration
    with ApexNode {

  val modifiers: ArraySeq[Modifier] = modifierResults.modifiers

  def modifierIssues: ArraySeq[Issue] = modifierResults.issues

  // For ApexNode, not used yet used in CST
  override val parseIssues: ArraySeq[Issue] = null
  override lazy val signature: String       = null
  override val description: String          = null

  protected var depends: Option[SkinnySet[Dependent]] = None

  override def dependencies(): Iterable[Dependent] = {
    depends.map(_.toIterable).getOrElse(Array[Dependent]())
  }

  def setDepends(dependencies: SkinnySet[Dependent]): Unit = {
    if (!OrgInfo.isEditorValidation) {
      depends = Option.when(!dependencies.isEmpty)(dependencies)
      propagateDependencies()
    }
  }

  def collectDependencies(dependsOn: mutable.Set[Dependent]): Unit = {
    dependencies().foreach(dependsOn.add)
  }

  def validate(context: BodyDeclarationVerifyContext): Unit = {
    modifierIssues.foreach(context.log)
    verify(context)
  }

  protected def verify(context: BodyDeclarationVerifyContext): Unit

  /** Blocks held by this declaration whose statements are parsed lazily on first verify. */
  def deferredBlocks: Seq[Block] = Seq.empty
}

object ClassBodyDeclaration {
  private object Member {
    object Method {
      def unapply(c: MemberDeclarationContext): Option[MethodDeclarationContext] = Option(
        c.methodDeclaration()
      )
    }
    object Field {
      def unapply(c: MemberDeclarationContext): Option[FieldDeclarationContext] = Option(
        c.fieldDeclaration()
      )
    }
    object Constructor {
      def unapply(c: MemberDeclarationContext): Option[ConstructorDeclarationContext] = Option(
        c.constructorDeclaration()
      )
    }
    object Interface {
      def unapply(c: MemberDeclarationContext): Option[InterfaceDeclarationContext] = Option(
        c.interfaceDeclaration()
      )
    }
    object Enum {
      def unapply(c: MemberDeclarationContext): Option[EnumDeclarationContext] = Option(
        c.enumDeclaration()
      )
    }
    object Property {
      def unapply(c: MemberDeclarationContext): Option[PropertyDeclarationContext] = Option(
        c.propertyDeclaration()
      )
    }
    object Class {
      def unapply(c: MemberDeclarationContext): Option[ClassDeclarationContext] = Option(
        c.classDeclaration()
      )
    }
  }

  def construct(
    parser: CodeParser,
    thisType: ThisType,
    typeContext: RelativeTypeContext,
    classOwnerInfo: ClassOwnerInfo,
    isOuter: Boolean,
    modifiers: ArraySeq[ModifierContext],
    memberDeclarationContext: MemberDeclarationContext
  ): Seq[ClassBodyDeclaration] = {

    val declarations: Seq[ClassBodyDeclaration] = memberDeclarationContext match {
      case Member.Method(x) =>
        Seq(
          ApexMethodDeclaration.construct(
            parser,
            thisType,
            typeContext,
            MethodModifiers
              .classMethodModifiers(parser, modifiers, x.id(), classOwnerInfo, isOuter),
            x
          )
        )
      case Member.Field(x) =>
        ApexFieldDeclaration.construct(
          thisType,
          FieldModifiers.fieldModifiers(
            parser,
            modifiers,
            isOuter,
            CodeParser.toScala(x.variableDeclarators().variableDeclarator()).head.id(),
            AnnotationTarget.Fields
          ),
          x
        )
      case Member.Constructor(x) =>
        ApexConstructorDeclaration
          .construct(
            parser,
            thisType,
            typeContext,
            ApexModifiers.constructorModifiers(parser, modifiers, x),
            x
          )
          .toSeq
      case Member.Interface(x) =>
        Seq(
          InterfaceDeclaration.constructInner(
            parser,
            thisType,
            ApexModifiers.interfaceModifiers(parser, modifiers, outer = false, x.id()),
            x
          )
        )
      case Member.Enum(x) =>
        Seq(
          EnumDeclaration.constructInner(
            parser,
            thisType,
            ApexModifiers.enumModifiers(parser, modifiers, outer = false, x.id()),
            x
          )
        )
      case Member.Property(x) =>
        Seq(
          ApexPropertyDeclaration.construct(
            parser,
            thisType,
            FieldModifiers
              .fieldModifiers(parser, modifiers, isOuter, x.id(), AnnotationTarget.Properties),
            x
          )
        )
      case Member.Class(x) =>
        Seq(
          ClassDeclaration.constructInner(
            parser,
            thisType,
            ApexModifiers.classModifiers(parser, modifiers, outer = false, x.id()),
            x
          )
        )
      case _ => Seq()
    }

    val docComment =
      DocComment.find(parser, modifiers.headOption.getOrElse(memberDeclarationContext))
    declarations.map(declaration => {
      declaration.docComment = docComment
      declaration.withContext(memberDeclarationContext)
    })
  }
}

final case class ApexInitializerBlock(_modifiers: ModifierResults, block: Block, thisType: ThisType)
    extends ClassBodyDeclaration(_modifiers)
    with ApexBlockLike {

  override def idLocation: Location = location.location

  override val isStatic: Boolean            = modifiers.contains(STATIC_MODIFIER)
  override val nature: Nature               = INIT_NATURE
  override val children: ArraySeq[ApexNode] = ArraySeq.empty
  override val name: Name                   = Name.empty
  override val thisTypeId: TypeId           = thisType.typeId
  override val inTest: Boolean              = thisType.inTest

  override def deferredBlocks: Seq[Block] = Seq(block)

  override def verify(context: BodyDeclarationVerifyContext): Unit = {
    val blockContext = new OuterScopeVerifyContext(context, isStatic)
    block.verify(blockContext)
    context.typePlugin.foreach(_.onScopeValidated(isStatic, blockContext))

    setDepends(context.dependencies)
  }
}

object ApexInitializerBlock {
  def construct(
    parser: CodeParser,
    thisType: ThisType,
    modifiers: ModifierResults,
    block: BlockContext
  ): ApexInitializerBlock = {
    ApexInitializerBlock(modifiers, Block.constructOuterFromANTLR(parser, block), thisType)
      .withContext(block)
  }
}

class ApexMethodDeclaration(
  thisType: ThisType,
  _modifiers: ModifierResults,
  returnTypeName: RelativeTypeName,
  id: Id,
  override val parameters: ArraySeq[FormalParameter],
  val block: Option[Block]
) extends ClassBodyDeclaration(_modifiers)
    with ApexMethodLike {

  override def idLocation: Location = id.location.location

  override val name: Name                   = id.name
  override val thisTypeId: TypeId           = thisType.typeId
  override val hasBlock: Boolean            = block.nonEmpty
  override def typeName: TypeName           = returnTypeName.typeName
  override val nature: Nature               = METHOD_NATURE
  override val children: ArraySeq[ApexNode] = ArraySeq.empty
  override lazy val signature: String       = super[ApexMethodLike].signature
  override val inTest: Boolean              = thisType.inTest

  override def deferredBlocks: Seq[Block] = block.toSeq

  // If using a fake block then consider synthetic, we need to use a block to avoid confusion with abstract
  override def isSynthetic: Boolean = block.contains(Block.empty)

  override def verify(context: BodyDeclarationVerifyContext): Unit = {

    if (returnTypeName.outerNature == CLASS_NATURE) {
      if (isAbstract && block.nonEmpty)
        context.logError(id.location, "Abstract methods can not have an implementation")
      else if (!isAbstract && block.isEmpty)
        context.logError(id.location, "Method must have an implementation or be marked abstract")
      else if (isAbstract && isVirtual)
        context.logError(id.location, "Abstract methods do not need virtual keyword")
    }

    if (
      modifiers.contains(AURA_ENABLED_ANNOTATION) && !isStatic &&
      !name.value.toLowerCase.startsWith("get")
    ) {
      context.logError(
        id.location,
        "Non static AuraEnabled methods must be named with a prefix 'get'"
      )
    }

    if (modifiers.contains(BEFORE_CLASS_ANNOTATION)) {
      if (parameters.nonEmpty)
        context.logError(id.location, "@BeforeClass methods must have no parameters")
      if (typeName != TypeName.Void)
        context.logError(id.location, "@BeforeClass methods must return void")
    }

    returnTypeName.dependOn(id.location, context)
    id.validateForMethod(context)
    parameters.foreach(_.verify(context))

    val blockContext =
      new OuterScopeVerifyContext(context, modifiers.contains(STATIC_MODIFIER), typeName)
    parameters.foreach(param => {
      blockContext.addVar(
        param.name,
        param.id,
        param.modifiers.modifiers.contains(FINAL_MODIFIER),
        param.typeName,
        context.thisType
      )
    })
    block.foreach(block => {
      block.verify(blockContext)
    })
    blockContext.logControlFlowIssues()

    setDepends(context.dependencies)
  }
}

object ApexMethodDeclaration {
  def construct(
    parser: CodeParser,
    thisType: ThisType,
    typeContext: RelativeTypeContext,
    modifiers: ModifierResults,
    from: MethodDeclarationContext
  ): ApexMethodDeclaration = {
    val block = Option(from.block())
      .map(b => Block.constructOuterFromANTLR(parser, b))

    val (returnTypeName, occurrences) = TypeReference.constructWithOccurrences(from.typeRef())
    new ApexMethodDeclaration(
      thisType,
      modifiers,
      RelativeTypeName(typeContext, returnTypeName, occurrences),
      Id.construct(from.id()),
      FormalParameters.construct(parser, typeContext, from.formalParameters()),
      block
    ).withContext(from)
  }

  def construct(
    parser: CodeParser,
    thisType: ThisType,
    typeContext: RelativeTypeContext,
    modifiers: ModifierResults,
    from: InterfaceMethodDeclarationContext
  ): ApexMethodDeclaration = {
    val (typeName, occurrences) = Option(from.typeRef())
      .map(tr => TypeReference.constructWithOccurrences(tr))
      .getOrElse((TypeNames.Void, SourceTypeOccurrence.empty))
    new ApexMethodDeclaration(
      thisType,
      modifiers,
      RelativeTypeName(typeContext, typeName, occurrences),
      Id.construct(from.id()),
      FormalParameters.construct(parser, typeContext, from.formalParameters()),
      None
    ).withContext(from)
  }
}

final case class ApexFieldDeclaration(
  thisType: ThisType,
  _modifiers: ModifierResults,
  typeName: TypeName,
  variableDeclarator: VariableDeclarator,
  isEnumConstant: Boolean = false,
  typeOccurrences: ArraySeq[SourceTypeOccurrence] = SourceTypeOccurrence.empty
) extends ClassBodyDeclaration(_modifiers)
    with ApexFieldLike {

  def id: Id = variableDeclarator.id

  override def idLocation: Location = id.location.location

  override val name: Name                   = id.name
  override val readAccess: Modifier         = visibility.getOrElse(PRIVATE_MODIFIER)
  override val writeAccess: Modifier        = readAccess
  override val children: ArraySeq[ApexNode] = ArraySeq.empty
  override val nature: Nature               = FIELD_NATURE
  override val thisTypeId: TypeId           = thisType.typeId
  override val inTest: Boolean              = thisType.inTest

  override def verify(context: BodyDeclarationVerifyContext): Unit = {
    // Ignore enum constants so they don't become dependency holders on defining enum type
    // We need better handling of dependency holders to determine if internal
    if (isEnumConstant)
      return

    val staticContext = if (isStatic) Some(true) else None

    if (isStatic && modifiers.contains(PROTECTED_MODIFIER)) {
      context.log(Issue(ERROR_CATEGORY, location, s"protected field '${id.name}' cannot be static"))
    }

    SourceTypeAccess.validate(typeOccurrences, context)

    val resolvedType = variableDeclarator.verify(
      ExprContext(staticContext, context.thisType),
      new OuterScopeVerifyContext(context, modifiers.contains(STATIC_MODIFIER))
    )

    // Both rules are specific to fields, an AuraEnabled property may be static and may use any type
    if (modifiers.contains(AURA_ENABLED_ANNOTATION)) {
      if (isStatic)
        context.logError(id.location, "AuraEnabled fields cannot be static")

      resolvedType
        .map(_.typeName)
        .filter(AuraEnabledTypes.isDisallowed)
        .foreach(typeName =>
          context.logError(id.location, s"AuraEnabled fields do not support type of $typeName")
        )
    }

    setDepends(context.dependencies)
  }
}

object ApexFieldDeclaration {
  def construct(
    thisType: ThisType,
    modifiers: ModifierResults,
    fieldDeclaration: FieldDeclarationContext
  ): Seq[ApexFieldDeclaration] = {
    val (typeName, occurrences) =
      TypeReference.constructWithOccurrences(fieldDeclaration.typeRef())
    VariableDeclarators
      .construct(
        typeName,
        modifiers.modifiers.contains(FINAL_MODIFIER),
        fieldDeclaration.variableDeclarators()
      )
      .declarators
      .map(vd => {
        ApexFieldDeclaration(thisType, modifiers, typeName, vd, typeOccurrences = occurrences)
          .withContext(fieldDeclaration)
      })
  }
}

final case class ApexConstructorDeclaration(
  _modifiers: ModifierResults,
  qualifiedName: QualifiedName,
  parameters: ArraySeq[FormalParameter],
  thisType: ThisType,
  block: Block
) extends ClassBodyDeclaration(_modifiers)
    with ApexConstructorLike {

  override def idLocation: Location = qualifiedName.location.location

  override val name: Name                   = Name(qualifiedName.names.mkString("."))
  override val children: ArraySeq[ApexNode] = ArraySeq.empty
  override val nature: Nature               = CONSTRUCTOR_NATURE
  override val thisTypeId: TypeId           = thisType.typeId
  override val inTest: Boolean              = thisType.inTest

  override def deferredBlocks: Seq[Block] = Seq(block)

  override def verify(context: BodyDeclarationVerifyContext): Unit = {
    parameters.foreach(_.verify(context))

    val blockContext = new OuterScopeVerifyContext(context, isStaticContext = false)
    parameters.foreach(param =>
      blockContext.addVar(
        param.name,
        param.id,
        param.modifiers.modifiers.contains(FINAL_MODIFIER),
        param.typeName,
        context.thisType
      )
    )
    block.verify(blockContext)
    context.typePlugin.foreach(_.onScopeValidated(isStatic = false, blockContext))

    setDepends(context.dependencies)
  }
}

object ApexConstructorDeclaration {
  def construct(
    parser: CodeParser,
    thisType: ThisType,
    typeContext: RelativeTypeContext,
    modifiers: ModifierResults,
    from: ConstructorDeclarationContext
  ): Option[ApexConstructorDeclaration] = {

    QualifiedName
      .construct(from.qualifiedName())
      .map(qname => {
        ApexConstructorDeclaration(
          modifiers,
          qname,
          FormalParameters.construct(parser, typeContext, from.formalParameters()),
          thisType,
          Block.constructOuterFromANTLR(parser, from.block())
        ).withContext(from)
      })
  }
}

final case class FormalParameter(
  modifiers: ModifierResults,
  relativeTypeName: RelativeTypeName,
  id: Id
) extends ParameterDeclaration {

  override val name: Name = id.name

  override def typeName: TypeName = relativeTypeName.typeName

  def verify(context: BodyDeclarationVerifyContext): Unit = {
    id.validate(context)
    modifiers.issues.foreach(context.log)
    relativeTypeName.validateAccess(context)
  }
}

object FormalParameter {
  def construct(
    parser: CodeParser,
    typeContext: RelativeTypeContext,
    items: ArraySeq[FormalParameterContext]
  ): ArraySeq[FormalParameter] = {
    items.map(x => FormalParameter.construct(parser, typeContext, x))
  }

  def construct(
    parser: CodeParser,
    typeContext: RelativeTypeContext,
    from: FormalParameterContext
  ): FormalParameter = {
    val (typeName, occurrences) = TypeReference.constructWithOccurrences(from.typeRef)
    FormalParameter(
      ApexModifiers.parameterModifiers(parser, CodeParser.toScala(from.modifier()), from),
      RelativeTypeName(typeContext, typeName, occurrences),
      Id.construct(from.id())
    )
  }
}

object FormalParameterList {
  private val noParams: ArraySeq[FormalParameter] = ArraySeq()

  def construct(
    parser: CodeParser,
    typeContext: RelativeTypeContext,
    from: FormalParameterListContext
  ): ArraySeq[FormalParameter] = {
    if (from.formalParameter() != null) {
      FormalParameter.construct(parser, typeContext, CodeParser.toScala(from.formalParameter()))
    } else {
      noParams
    }
  }
}

object FormalParameters {
  val empty: ArraySeq[FormalParameter] = ArraySeq()

  def construct(
    parser: CodeParser,
    typeContext: RelativeTypeContext,
    from: FormalParametersContext
  ): ArraySeq[FormalParameter] = {
    Option(from)
      .map(from => {
        Option(from.formalParameterList())
          .map(x => FormalParameterList.construct(parser, typeContext, x))
          .getOrElse(empty)
      })
      .getOrElse(empty)
  }
}
