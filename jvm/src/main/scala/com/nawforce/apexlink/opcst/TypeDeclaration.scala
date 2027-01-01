/*
 * Copyright (c) 2022 FinancialForce.com, inc. All rights reserved
 */
package com.nawforce.apexlink.opcst

import io.github.apexdevtools.oparser.Tokens
import io.github.apexdevtools.types.base.{
  Annotation => OPAnnotation,
  UnresolvedTypeRef,
  IdWithLocation => OPId,
  Location => OPLocation,
  PropertyBlock => OPPropertyBlock
}
import io.github.apexdevtools.types.{
  IConstructorDeclaration => OPConstructorDeclaration,
  IFieldDeclaration => OPFieldDeclaration,
  IFormalParameter => OPFormalParameter,
  IInitializer => OPInitializer,
  IMethodDeclaration => OPMethodDeclaration,
  IPropertyDeclaration => OPPropertyDeclaration
}
import com.nawforce.apexlink.cst.{
  ApexConstructorDeclaration,
  ApexFieldDeclaration,
  ApexInitializerBlock,
  ApexMethodDeclaration,
  ApexPropertyDeclaration,
  Block,
  CST,
  ClassBodyDeclaration,
  ClassDeclaration,
  DocumentedDeclaration,
  EnumDeclaration,
  Expression,
  FormalParameter,
  Id,
  InterfaceDeclaration,
  PropertyBlock,
  QualifiedName,
  SourceTypeOccurrence,
  VariableDeclarator
}
import com.nawforce.apexlink.finding.{RelativeTypeContext, RelativeTypeName}
import com.nawforce.apexlink.names.TypeNames
import com.nawforce.apexlink.org.OrgInfo
import com.nawforce.apexlink.types.apex.ThisType
import com.nawforce.pkgforce.modifiers.{
  AnnotationTarget,
  ClassOwnerInfo,
  FINAL_MODIFIER,
  InterfaceOwnerInfo,
  ModifierResults
}
import com.nawforce.pkgforce.names.{Names, TypeName}
import com.nawforce.pkgforce.path.{Location, PathLike}
import com.nawforce.runtime.parsers.{CodeParser, Source, SourceData}
import com.nawforce.runtime.platform.OutlineParserLocationOps.stampLocation
import com.nawforce.runtime.platform.OutlineParserModifierOps.{
  classMethodModifiers,
  classModifiers,
  constructorModifiers,
  enumConstantModifiers,
  enumModifiers,
  fieldModifiers,
  initializerBlockModifiers,
  interfaceMethodModifiers,
  interfaceModifiers,
  parameterModifiers
}

import scala.collection.immutable.ArraySeq
import scala.util.chaining.scalaUtilChainingOps

private[opcst] object OutlineParserId {

  def construct(src: Option[OPId], path: PathLike): Id = {
    construct(src.get, path)
  }

  def construct(src: OPId, path: PathLike): Id = {
    val id = Id(Names(src.name))
    id.setLocation(
      path,
      src.location.startLine,
      src.location.startLineOffset,
      src.location.endLine,
      src.location.endLineOffset
    )
    id
  }
}

private[opcst] object OutlineParserDocComment {

  /** Attach the doc comment the outline parser located before a declaration as a slice of the
    * source bytes, leaving the declaration undocumented when there is none.
    */
  def attach(
    declaration: DocumentedDeclaration,
    docLocation: Option[OPLocation],
    source: Source
  ): Unit = {
    docLocation.foreach(location => {
      val code = source.code
      declaration.docComment = Some(
        SourceData(
          code.source,
          code.offset + location.startByteOffset,
          location.endByteOffset - location.startByteOffset,
          code.sourceHash,
          code.isASCII
        )
      )
    })
  }
}

private[opcst] object OutlineParserClassDeclaration {

  def construct(
    path: PathLike,
    ctd: ClassTypeDeclaration,
    source: Source,
    thisType: ThisType,
    outerTypeName: Option[TypeName],
    modifierResults: ModifierResults,
    endLineOffset: Option[Int] = None
  ): ClassDeclaration = {

    val id = OutlineParserId.construct(ctd.id, source.path)
    val (extendType, extendOccurrences) =
      Option(ctd.extendsTypeRef)
        .map(tr => TypeReference.constructWithOccurrences(tr, source.path))
        .getOrElse((TypeNames.InternalObject, SourceTypeOccurrence.empty))
    val (implementsType, implementsOccurrences) =
      Option(ctd.implementsTypeList)
        .map(TypeList.constructWithOccurrences(_, source.path))
        .getOrElse((TypeNames.emptyTypeNames, SourceTypeOccurrence.empty))

    val typeContext = new RelativeTypeContext

    val constructors = ctd.constructors.flatMap(c =>
      OutlineParserClassBodyDeclaration.constructConstructorDeclaration(
        path,
        c,
        source,
        typeContext,
        outerTypeName.isEmpty,
        thisType
      )
    )

    val methods = ctd.methods.flatMap(m =>
      OutlineParserClassBodyDeclaration.constructClassMethodDeclaration(
        path,
        m,
        source,
        typeContext,
        ClassOwnerInfo(modifierResults.modifiers, extendType != TypeNames.InternalObject),
        outerTypeName.isEmpty,
        thisType
      )
    )

    val fieldInitializers = new OutlineParserFieldInitializers(source, outerTypeName.isEmpty)
    val fields = ctd.fields.flatMap(f =>
      OutlineParserClassBodyDeclaration
        .constructFieldDeclaration(
          path,
          f,
          source,
          fieldInitializers,
          outerTypeName.isEmpty,
          thisType
        )
    )

    val initializers = ctd.initializers.flatMap(i =>
      OutlineParserClassBodyDeclaration
        .constructInitializerBlock(i, source, outerTypeName.isEmpty, thisType)
    )

    val properties = ctd.properties.flatMap(p =>
      OutlineParserClassBodyDeclaration
        .constructPropertyDeclaration(path, p, source, outerTypeName.isEmpty, thisType)
    )

    val innerTypes = ctd.innerTypes.flatMap {
      case ic: ClassTypeDeclaration => constructInner(path, ic, source, thisType)
      case ii: InterfaceTypeDeclaration =>
        OutlineParserInterfaceDeclaration.constructInner(path, ii, source, thisType)
      case ie: EnumTypeDeclaration =>
        OutlineParserEnumDeclaration.constructInner(path, ie, source, thisType)
      case _ => None
    }

    val bodyDeclarations = ArraySeq[
      ClassBodyDeclaration
    ]() ++ constructors ++ methods ++ fields ++ initializers ++ properties ++ innerTypes

    val declaration = ClassDeclaration(
      source,
      thisType.module,
      typeContext,
      thisType.typeName,
      outerTypeName,
      id,
      modifierResults,
      thisType.inTest,
      Some(extendType),
      implementsType,
      bodyDeclarations
    )
    declaration.superTypeOccurrences =
      SourceTypeOccurrence.concat(extendOccurrences, implementsOccurrences)
    OutlineParserDocComment.attach(declaration, ctd.docLocation, source)
    stampLocation(
      declaration,
      ctd.location.copy(
        startLineOffset = ctd.location.startLineOffset,
        endLineOffset = ctd.location.endLineOffset + endLineOffset.getOrElse(0)
      ),
      source.path
    )
    typeContext.freeze(declaration)
    declaration
  }

  private def constructInner(
    path: PathLike,
    ic: ClassTypeDeclaration,
    source: Source,
    outerType: ThisType
  ): Option[ClassDeclaration] = {

    OutlineParserAnnotationStrings.check(source, ic.annotations)
    val modifierResults =
      classModifiers(path, ic.id, ic.location, ic.annotations, ic.modifiers, outer = false)
    val thisType = outerType.asInner(ic.id.name)
    val rv = OutlineParserClassDeclaration.construct(
      path,
      ic,
      source,
      thisType,
      Some(outerType.typeName),
      modifierResults
    )
    Some(rv)
  }
}

private[opcst] object OutlineParserInterfaceDeclaration {

  def constructInner(
    path: PathLike,
    ii: InterfaceTypeDeclaration,
    source: Source,
    outerType: ThisType
  ): Option[InterfaceDeclaration] = {

    val thisType = outerType.asInner(ii.id.name)
    OutlineParserAnnotationStrings.check(source, ii.annotations)
    val modifierResults =
      interfaceModifiers(path, ii.id, ii.location, ii.annotations, ii.modifiers, outer = false)
    val rv =
      construct(path, ii, source, thisType, Some(outerType.typeName), modifierResults)
    Some(rv)
  }

  def construct(
    path: PathLike,
    itd: InterfaceTypeDeclaration,
    source: Source,
    thisType: ThisType,
    outerTypeName: Option[TypeName],
    modifierResults: ModifierResults,
    endLineOffset: Option[Int] = None
  ): InterfaceDeclaration = {

    val (implementsType, implementsOccurrences) =
      Option(itd.implementsTypeList)
        .map(TypeList.constructWithOccurrences(_, source.path))
        .getOrElse((ArraySeq(TypeNames.InternalInterface), SourceTypeOccurrence.empty))
    val typeContext = new RelativeTypeContext
    val id          = OutlineParserId.construct(itd.id, source.path)

    val methods = itd.methods.flatMap(m =>
      OutlineParserClassBodyDeclaration.constructInterfaceMethodDeclaration(
        path,
        m,
        source,
        typeContext,
        InterfaceOwnerInfo(modifierResults.modifiers),
        thisType
      )
    )

    val declaration = InterfaceDeclaration(
      source,
      thisType.module,
      typeContext,
      thisType.typeName,
      outerTypeName,
      id,
      modifierResults,
      thisType.inTest,
      implementsType,
      ArraySeq.from(methods)
    )
    declaration.superTypeOccurrences = implementsOccurrences
    OutlineParserDocComment.attach(declaration, itd.docLocation, source)
    stampLocation(
      declaration,
      itd.location.copy(
        startLineOffset = itd.location.startLineOffset,
        endLineOffset = itd.location.endLineOffset + endLineOffset.getOrElse(0)
      ),
      source.path
    )
    typeContext.freeze(declaration)
    declaration
  }
}

private[opcst] object OutlineParserEnumDeclaration {

  def constructInner(
    path: PathLike,
    ie: EnumTypeDeclaration,
    source: Source,
    outerType: ThisType
  ): Option[EnumDeclaration] = {
    OutlineParserAnnotationStrings.check(source, ie.annotations)
    val modifierResults =
      enumModifiers(path, ie.id, ie.location, ie.annotations, ie.modifiers, outer = false)
    val thisType = outerType.asInner(ie.id.name)
    val rv       = construct(ie, source, thisType, Some(outerType.typeName), modifierResults)
    Some(rv)
  }

  def construct(
    etd: EnumTypeDeclaration,
    source: Source,
    thisType: ThisType,
    outerTypeName: Option[TypeName],
    modifierResults: ModifierResults,
    endLineOffset: Option[Int] = None
  ): EnumDeclaration = {

    val id = OutlineParserId.construct(etd.id, source.path)

    val typeContext = new RelativeTypeContext

    val fields = etd.fields.flatMap(f => constructEnumConstant(f, source, thisType))

    val declaration = EnumDeclaration(
      source,
      thisType.module,
      typeContext,
      thisType.typeName,
      outerTypeName,
      id,
      modifierResults,
      thisType.inTest,
      ArraySeq.from(fields)
    )
    OutlineParserDocComment.attach(declaration, etd.docLocation, source)
    stampLocation(
      declaration,
      etd.location.copy(
        startLineOffset = etd.location.startLineOffset,
        endLineOffset = etd.location.endLineOffset + endLineOffset.getOrElse(0)
      ),
      source.path
    )
    typeContext.freeze(declaration)
    declaration
  }

  private def constructEnumConstant(
    fd: OPFieldDeclaration,
    source: Source,
    thisType: ThisType
  ): Option[ClassBodyDeclaration] = {

    val id = fd.id

    val modifierResults = enumConstantModifiers()
    val vd =
      OutlineParserClassBodyDeclaration.constructVariableDeclarator(
        id,
        source,
        thisType.typeName,
        isReadOnly = true
      )

    val declaration =
      ApexFieldDeclaration(thisType, modifierResults, thisType.typeName, vd, isEnumConstant = true)
    OutlineParserDocComment.attach(declaration, fd.docLocation, source)
    stampLocation(
      declaration,
      id.location.copy(startLineOffset = id.location.startLineOffset),
      source.path
    )
    Some(declaration)
  }
}

private[opcst] object OutlineParserClassBodyDeclaration {

  def constructConstructorDeclaration(
    path: PathLike,
    cd: OPConstructorDeclaration,
    source: Source,
    typeContext: RelativeTypeContext,
    isOuter: Boolean,
    thisType: ThisType
  ): Option[ClassBodyDeclaration] = {

    OutlineParserAnnotationStrings.check(source, cd.annotations)
    val modifierResults =
      constructorModifiers(path, cd.id, cd.annotations, cd.modifiers)
    val qualifiedName = QualifiedName(cd.qname.parts.map(id => Names(id.name)).toIndexedSeq)
    stampLocation(
      qualifiedName,
      cd.id.location.copy(startLineOffset = cd.id.location.startLineOffset),
      source.path
    )

    val parameters = cd.formalParameters
      .flatMap(OutlineParserFormalParameter.construct(path, _, source, typeContext))
      .pipe(ArraySeq.from)

    val block = OutlineParserBlock.construct(
      source,
      cd.blockLocation.get,
      if (isOuter) Some(source) else None
    )

    val declaration =
      ApexConstructorDeclaration(modifierResults, qualifiedName, parameters, thisType, block)
    OutlineParserDocComment.attach(declaration, cd.docLocation, source)
    val location = OPLocation(
      cd.id.location.startLine,
      cd.id.location.startLineOffset,
      0,
      cd.bodyLocation.get.endLine,
      cd.bodyLocation.get.endLineOffset,
      0
    )
    stampLocation(declaration, location, source.path)
    Some(declaration)
  }

  def constructClassMethodDeclaration(
    path: PathLike,
    md: OPMethodDeclaration,
    source: Source,
    typeContext: RelativeTypeContext,
    ownerInfo: ClassOwnerInfo,
    isOuter: Boolean,
    thisType: ThisType
  ): Option[ClassBodyDeclaration] = {

    OutlineParserAnnotationStrings.check(source, md.annotations)
    val modifierResults =
      classMethodModifiers(path, md.id, md.annotations, md.modifiers, ownerInfo, isOuter)

    val block =
      if (md.blockLocation.isEmpty) None
      else
        Some(
          OutlineParserBlock
            .construct(source, md.blockLocation.get, if (isOuter) Some(source) else None)
        )

    val parameters = md.formalParameters
      .flatMap(OutlineParserFormalParameter.construct(path, _, source, typeContext))
      .pipe(ArraySeq.from)

    val (methodTypeName, methodTypeOccurrences) = TypeReference.constructWithOccurrences(
      md.typeRef.asInstanceOf[Option[UnresolvedTypeRef]],
      source.path
    )

    val declaration = new ApexMethodDeclaration(
      thisType,
      modifierResults,
      RelativeTypeName(typeContext, methodTypeName, methodTypeOccurrences),
      OutlineParserId.construct(md.id, source.path),
      parameters,
      block
    )
    OutlineParserDocComment.attach(declaration, md.docLocation, source)

    val location = OPLocation(
      md.typeRef
        .asInstanceOf[Option[UnresolvedTypeRef]]
        .get
        .typeNameSegments(0)
        .id
        .location
        .startLine,
      md.typeRef
        .asInstanceOf[Option[UnresolvedTypeRef]]
        .get
        .typeNameSegments(0)
        .id
        .location
        .startLineOffset,
      0,
      md.bodyLocation.get.endLine,
      md.bodyLocation.get.endLineOffset,
      0
    )

    stampLocation(declaration, location, source.path)
    Some(declaration)
  }

  def constructInterfaceMethodDeclaration(
    path: PathLike,
    md: OPMethodDeclaration,
    source: Source,
    typeContext: RelativeTypeContext,
    ownerInfo: InterfaceOwnerInfo,
    thisType: ThisType
  ): Option[ClassBodyDeclaration] = {

    OutlineParserAnnotationStrings.check(source, md.annotations)
    val modifierResults =
      interfaceMethodModifiers(path, md.id, md.annotations, md.modifiers, ownerInfo)

    val parameters = md.formalParameters
      .flatMap(OutlineParserFormalParameter.construct(path, _, source, typeContext))
      .pipe(ArraySeq.from)

    val (methodTypeName, methodTypeOccurrences) = TypeReference.constructWithOccurrences(
      md.typeRef.asInstanceOf[Option[UnresolvedTypeRef]],
      source.path
    )

    val declaration = new ApexMethodDeclaration(
      thisType,
      modifierResults,
      RelativeTypeName(typeContext, methodTypeName, methodTypeOccurrences),
      OutlineParserId.construct(md.id, source.path),
      parameters,
      None
    )
    OutlineParserDocComment.attach(declaration, md.docLocation, source)

    val location = OPLocation(
      md.typeRef
        .asInstanceOf[Option[UnresolvedTypeRef]]
        .get
        .typeNameSegments(0)
        .id
        .location
        .startLine,
      md.typeRef
        .asInstanceOf[Option[UnresolvedTypeRef]]
        .get
        .typeNameSegments(0)
        .id
        .location
        .startLineOffset,
      0,
      md.bodyLocation.get.endLine,
      md.bodyLocation.get.endLineOffset,
      0
    )

    stampLocation(declaration, location, source.path)
    Some(declaration)
  }

  def constructFieldDeclaration(
    path: PathLike,
    fd: OPFieldDeclaration,
    source: Source,
    initializers: OutlineParserFieldInitializers,
    isOuter: Boolean,
    thisType: ThisType
  ): Option[ClassBodyDeclaration] = {

    val modifierResults =
      fieldModifiers(path, fd.id, fd.annotations, fd.modifiers, isOuter, AnnotationTarget.Fields)
    val (fieldTypeName, fieldTypeOccurrences) =
      TypeReference.constructWithOccurrences(
        fd.typeRef.asInstanceOf[UnresolvedTypeRef],
        source.path
      )
    val vd = constructVariableDeclarator(
      fd.id,
      source,
      fieldTypeName,
      modifierResults.modifiers.contains(FINAL_MODIFIER),
      initializers.of(fd)
    )

    val declaration = ApexFieldDeclaration(
      thisType,
      modifierResults,
      fieldTypeName,
      vd,
      typeOccurrences = fieldTypeOccurrences
    )
    OutlineParserDocComment.attach(declaration, fd.docLocation, source)
    val location = OPLocation(
      fd.typeRef.asInstanceOf[UnresolvedTypeRef].typeNameSegments(0).id.location.startLine,
      fd.typeRef
        .asInstanceOf[UnresolvedTypeRef]
        .typeNameSegments(0)
        .id
        .location
        .startLineOffset,
      0,
      if (fd.blockLocation.isDefined) fd.blockLocation.get.endLine else fd.id.location.endLine,
      if (fd.blockLocation.isDefined) fd.blockLocation.get.endLineOffset + 1
      else fd.id.location.endLineOffset + 1,
      0
    )
    stampLocation(declaration, location, source.path)
    Some(declaration)
  }

  def constructVariableDeclarator(
    id: OPId,
    source: Source,
    typeName: TypeName,
    isReadOnly: Boolean,
    init: Option[OutlineParserFieldInitializer] = None
  ): VariableDeclarator = {
    val identifier = OutlineParserId.construct(id, source.path)
    val vd         = VariableDeclarator(typeName, isReadOnly, identifier, init.map(_.expression))
    val location   = init.fold(identifier.location.location)(_.location)
    vd.setLocation(
      source.path,
      location.startLine,
      location.startPosition,
      location.endLine,
      location.endPosition
    )
    vd
  }

  def constructInitializerBlock(
    i: OPInitializer,
    source: Source,
    isOuter: Boolean,
    thisType: ThisType
  ): Option[ClassBodyDeclaration] = {

    val modifierResults = initializerBlockModifiers(i.isStatic)
    val declaration = ApexInitializerBlock(
      modifierResults,
      OutlineParserBlock
        .construct(source, i.blockLocation.get, if (isOuter) Some(source) else None),
      thisType
    )
    stampLocation(
      declaration,
      i.bodyLocation.get.copy(startLineOffset = i.bodyLocation.get.startLineOffset),
      source.path
    )
    Some(declaration)
  }

  def constructPropertyDeclaration(
    path: PathLike,
    pd: OPPropertyDeclaration,
    source: Source,
    isOuter: Boolean,
    thisType: ThisType
  ): Option[ClassBodyDeclaration] = {

    val (propertyTypeName, propertyTypeOccurrences) =
      TypeReference.constructWithOccurrences(
        pd.typeRef.asInstanceOf[UnresolvedTypeRef],
        source.path
      )

    def parsePropertyBlock(pb: OPPropertyBlock): Option[PropertyBlock] = {

      SourceOps.withSource(source, pb.location, 0, if (isOuter) Some(source) else None) {
        propertyBlockSource =>
          val parser = new CodeParser(propertyBlockSource)
          val result = parser.parsePropertyBlock()
          result.issues.foreach(OrgInfo.log)
          if (result.issues.nonEmpty) return None

          var rv: Option[PropertyBlock] = None
          CST.sourceContext.withValue(Some(propertyBlockSource)) {
            rv = PropertyBlock.construct(parser, result.value, propertyTypeName)
          }
          rv
      }
    }

    OutlineParserAnnotationStrings.check(source, pd.annotations)
    val modifierResults =
      fieldModifiers(
        path,
        pd.id,
        pd.annotations,
        pd.modifiers,
        isOuter,
        AnnotationTarget.Properties
      )
    val propertyBlocks = ArraySeq.from(pd.propertyBlocks.flatMap(parsePropertyBlock))

    val declaration =
      ApexPropertyDeclaration(
        thisType,
        modifierResults,
        propertyTypeName,
        OutlineParserId.construct(pd.id, source.path),
        propertyBlocks,
        propertyTypeOccurrences
      )
    OutlineParserDocComment.attach(declaration, pd.docLocation, source)

    val location = OPLocation(
      pd.typeRef.asInstanceOf[UnresolvedTypeRef].typeNameSegments(0).id.location.startLine,
      pd.typeRef
        .asInstanceOf[UnresolvedTypeRef]
        .typeNameSegments(0)
        .id
        .location
        .startLineOffset,
      0,
      pd.bodyLocation.get.endLine,
      pd.bodyLocation.get.endLineOffset,
      0
    )

    stampLocation(declaration, location, source.path)
    Some(declaration)
  }
}

private[opcst] final case class OutlineParserFieldInitializer(
  expression: Expression,
  location: Location
)

/** Reparse field declarations with initializers or a suspicious name or separator. The outline
  * parser returns one field per name, so all names in a declaration share a parse.
  */
private[opcst] class OutlineParserFieldInitializers(source: Source, isOuter: Boolean) {
  private type Position = (Int, Int)

  private var declarationStart                                           = -1
  private var parsed                                                     = false
  private var initializers: Map[Position, OutlineParserFieldInitializer] = Map.empty

  def of(fd: OPFieldDeclaration): Option[OutlineParserFieldInitializer] = {
    val from = fd.typeRef.asInstanceOf[UnresolvedTypeRef].typeNameSegments(0).id.location
    if (from.startByteOffset != declarationStart) {
      declarationStart = from.startByteOffset
      parsed = false
      initializers = Map.empty
      OutlineParserAnnotationStrings.check(source, fd.annotations)
    }
    val id  = fd.id.location
    val end = fd.bodyLocation.get
    if (!parsed && needsParse(fd.id, end.endByteOffset)) {
      initializers = parse(from, end)
      parsed = true
    }
    initializers.get((id.startLine, id.startLineOffset))
  }

  private def needsParse(id: OPId, end: Int): Boolean = {
    // During recovery the outline parser can supply a non-identifier token as a field name.
    if (!id.name.headOption.exists(isIdStart)) return true

    val bytes = source.code.source
    val limit = source.code.offset + end

    @scala.annotation.tailrec
    def nextToken(index: Int, afterComma: Boolean): Boolean = {
      if (index >= limit) return true

      bytes(index) match {
        case ',' if !afterComma       => nextToken(index + 1, afterComma = true)
        case ';'                      => afterComma
        case ' ' | '\t' | '\r' | '\n' => nextToken(index + 1, afterComma)
        case '/' if index + 1 < limit && bytes(index + 1) == '/' =>
          var pos = index + 2
          while (pos < limit && bytes(pos) != '\r' && bytes(pos) != '\n') pos += 1
          nextToken(pos, afterComma)
        case '/' if index + 1 < limit && bytes(index + 1) == '*' =>
          var pos = index + 2
          while (pos + 1 < limit && !(bytes(pos) == '*' && bytes(pos + 1) == '/')) pos += 1
          nextToken(pos + 2, afterComma)
        case c => !afterComma || !isIdStart(c.toChar)
      }
    }

    nextToken(source.code.offset + id.location.endByteOffset, afterComma = false)
  }

  private def isIdStart(c: Char): Boolean = Tokens.isIdChar(c) && !c.isDigit

  private def parse(
    from: OPLocation,
    end: OPLocation
  ): Map[Position, OutlineParserFieldInitializer] = {
    val base = source.code.offset
    val declaration =
      source.code.source.slice(base + from.startByteOffset, base + end.endByteOffset)
    val classBody = '{'.toByte +: declaration :+ '}'.toByte
    val fieldSource = Source(
      source.path,
      SourceData(classBody, 0, classBody.length, None, source.code.isASCII),
      0,
      0,
      if (isOuter) Some(source) else None,
      Some(from.startLine),
      Some(from.startLineOffset - 1)
    )
    val result = new CodeParser(fieldSource).parseClassBody()

    // Recovery from an earlier error can use up the added '}', the end of input that is then reported
    // is not in the file
    val (atAddedEnd, inDeclaration) = result.issues.partition(issue => {
      val location = issue.diagnostic.location
      location.startLine == end.endLine && location.startPosition > end.endLineOffset
    })
    (if (inDeclaration.nonEmpty) inDeclaration else atAddedEnd).foreach(OrgInfo.log)

    CST.sourceContext.withValue(Some(fieldSource)) {
      (for {
        member <- CodeParser.toScala(result.value.classBodyDeclaration())
        field <- Option(member.memberDeclaration()).flatMap(m => Option(m.fieldDeclaration())).toSeq
        declarators <- Option(field.variableDeclarators()).toSeq
        declarator  <- CodeParser.toScala(declarators.variableDeclarator())
        id          <- Option(declarator.id())
        expression  <- Option(declarator.expression())
        if result.issues.isEmpty || !CodeParser.isRecovered(expression)
      } yield (id.start.getLine, id.start.getCharPositionInLine) -> OutlineParserFieldInitializer(
        Expression.construct(expression),
        fieldSource.getLocation(declarator).location
      )).toMap
    }
  }
}

/** The outline parser records annotation values without validating string escapes or line breaks. */
private[opcst] object OutlineParserAnnotationStrings {

  def check(source: Source, annotations: Array[OPAnnotation]): Unit = {
    annotations.foreach { annotation =>
      val needsParse = annotation.parameterList.exists(_.exists(parameter => {
        val value = parameter.value
        value.startsWith("'") && value.exists(c => c == '\\' || c == '\r' || c == '\n')
      }))
      if (needsParse) {
        annotation.location.foreach { location =>
          val code = SourceData(
            source.code.source,
            source.code.offset + location.startByteOffset,
            location.endByteOffset - location.startByteOffset,
            None,
            source.code.isASCII
          )
          val annotationSource = Source(
            source.path,
            code,
            0,
            0,
            None,
            Some(location.startLine),
            Some(location.startLineOffset)
          )
          new CodeParser(annotationSource).parse(_.annotation()).issues.foreach(OrgInfo.log)
        }
      }
    }
  }
}

private[opcst] object OutlineParserFormalParameter {

  def construct(
    path: PathLike,
    src: OPFormalParameter,
    source: Source,
    typeContext: RelativeTypeContext
  ): Option[FormalParameter] = {

    val (typeName, occurrences) =
      TypeReference.constructWithOccurrences(src.typeRef, source.path)
    OutlineParserAnnotationStrings.check(source, src.annotations)
    val fp = FormalParameter(
      parameterModifiers(path, src.location, src.annotations, src.modifiers),
      RelativeTypeName(typeContext, typeName, occurrences),
      OutlineParserId.construct(src, source.path)
    )
    Some(fp)
  }
}

private[opcst] object OutlineParserBlock {
  def construct(src: Source, blockLocation: OPLocation, outer: Option[Source]): Block = {
    SourceOps.withSource(src, blockLocation, 1, outer) { source =>
      Block.constructOuterFromOutline(source, blockLocation)
    }
  }
}

private[opcst] object SourceOps {

  def withSource[T](base: Source, blockLocation: OPLocation, offset: Int, outer: Option[Source])(
    f: Source => T
  ): T = {

    val newSrcData = SourceData(
      base.code.source,
      blockLocation.startByteOffset - offset,
      blockLocation.endByteOffset - blockLocation.startByteOffset + 1,
      None,
      base.code.isASCII
    )
    val source: Source = Source(
      base.path,
      newSrcData,
      0,
      0,
      outer,
      Some(blockLocation.startLine),
      Some(blockLocation.startLineOffset - offset)
    )
    f(source)
  }
}
