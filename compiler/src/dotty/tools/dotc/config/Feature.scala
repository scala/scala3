package dotty.tools
package dotc
package config

import core.*
import Contexts.*, Symbols.*, Names.*
import StdNames.nme
import Decorators.*
import util.{SrcPos, NoSourcePosition}
import SourceVersion.*
import reporting.Message
import NameKinds.QualifiedName
import Annotations.ExperimentalAnnotation
import Annotations.PreviewAnnotation
import Settings.Setting.ChoiceWithHelp
import ast.untpd

object Feature:

  def experimental(str: PreName): TermName =
    QualifiedName(nme.experimental, str.toTermName)

  private def deprecated(str: PreName): TermName =
    QualifiedName(nme.deprecated, str.toTermName)

  private val namedTypeArguments = experimental("namedTypeArguments")
  private val genericNumberLiterals = experimental("genericNumberLiterals")
  val scala2macros = experimental("macros")

  val dependent = experimental("dependent")
  val erasedDefinitions = experimental("erasedDefinitions")
  val strictEqualityPatternMatching = experimental("strictEqualityPatternMatching")
  val relaxedNullChecks = experimental("relaxedNullChecks")
  val symbolLiterals = deprecated("symbolLiterals")
  val saferExceptions = experimental("saferExceptions")
  val pureFunctions = experimental("pureFunctions")
  val captureChecking = experimental("captureChecking")
  val separationChecking = experimental("separationChecking")
  val qualifiedTypes = experimental("qualifiedTypes")
  val qualifiedTypesRuntimeChecks = QualifiedName(qualifiedTypes, "runtimeChecks".toTermName)
  val qualifiedTypesWarn = QualifiedName(qualifiedTypes, "warn".toTermName)
  val qualifiedTypesSilent = QualifiedName(qualifiedTypes, "silent".toTermName)
  val modularity = experimental("modularity")
  val quotedPatternsWithPolymorphicFunctions = experimental("quotedPatternsWithPolymorphicFunctions")
  val multiSpreads = experimental("multiSpreads")
  val subCases = experimental("subCases")
  val relaxedLambdaSyntax = experimental("relaxedLambdaSyntax")
  val safe = experimental("safe")
  val dedentedStringLiterals = experimental("dedentedStringLiterals")
  val magic = experimental("magic")
  val inlineTraits = experimental("inlineTraits")
  val specializedTraits = experimental("specializedTraits")
  val methodBlockEndMarkers = experimental("methodBlockEndMarkers")

  val nonViralExperimentalFeatures: Set[TermName] =
    Set(captureChecking, separationChecking, safe)

  /** Experimental language imports that imply that the importing unit
   *  is experimental.
   */
  def experimentalAutoEnableFeatures(using Context): List[TermName] =
    defn.languageExperimentalFeatures
      .map(sym => experimental(sym.name))
      .filterNot(nonViralExperimentalFeatures.contains(_))

  val values = List(
    (nme.help, "Display all available features"),
    (nme.noAutoTupling, "Disable automatic tupling"),
    (nme.dynamics, "Allow direct or indirect subclasses of scala.Dynamic"),
    (nme.unsafeNulls, "Enable unsafe nulls for explicit nulls"),
    (nme.postfixOps, "Allow postfix operators (not recommended)"),
    (nme.strictEquality, "Enable strict equality (disable canEqualAny)"),
    (nme.implicitConversions, "Allow implicit conversions without warnings"),
    (nme.adhocExtensions, "Allow ad-hoc extension methods"),
    (namedTypeArguments, "Allow named type arguments"),
    (genericNumberLiterals, "Allow generic number literals"),
    (scala2macros, "Allow Scala 2 macros"),
    (dependent, "Allow dependent method types"),
    (erasedDefinitions, "Allow erased definitions"),
    (relaxedNullChecks, "Allow comparisons with null under strictEquality (SIP-79)"),
    (strictEqualityPatternMatching, "relaxed CanEqual checks for ADT pattern matching"),
    (symbolLiterals, "Allow symbol literals"),
    (saferExceptions, "Enable safer exceptions"),
    (pureFunctions, "Enable pure functions for capture checking"),
    (captureChecking, "Enable experimental capture checking"),
    (separationChecking, "Enable experimental separation checking (implies captureChecking)"),
    (qualifiedTypes, "Enable experimental qualified types"),
    (qualifiedTypesRuntimeChecks, "Auto-insert runtime checks for qualified type conversions"),
    (qualifiedTypesWarn, "Warn on unverified qualified type conversions"),
    (qualifiedTypesSilent, "Silently accept unverified qualified type conversions"),
    (modularity, "Enable experimental modularity features"),
    (multiSpreads, "Enable experimental varargs with multi-spreads"),
    (subCases, "Enable experimental match expressions with sub-cases"),
    (relaxedLambdaSyntax, "Enable experimental relaxed lambda syntax"),
    (safe, "Require safe mode"),
    (dedentedStringLiterals, "Enable experimental dedented string literals"),
    (magic, "Enable extensions for working with coding agents"),
    (inlineTraits, "Allow inline traits"),
    (specializedTraits, "Allow specialized traits"),
    (methodBlockEndMarkers, "Enable experimental end markers for method blocks"),
  )

  /** Features that are now standard; the language import / -language choice is
   *  still accepted but deprecated and has no effect. name -> deprecation message. */
  val deprecatedFeatures: List[(TermName, String)] = List(
    (strictEqualityPatternMatching,
     "`strictEqualityPatternMatching` is now standard, no language import is needed"),
    (experimental("fewerBraces"),
     "`fewerBraces` is now standard, no language import is needed"),
    (experimental("relaxedExtensionImports"),
     "`experimental.relaxedExtensionImports` is now standard, no language import is needed"),
    (experimental("clauseInterleaving"),
     "`clauseInterleaving` is now standard, no language import is needed"),
    (experimental("betterMatchTypeExtractors"),
     "`experimental.betterMatchTypeExtractors` is now standard, no language import is needed"),
    (experimental("namedTuples"),
     "`experimental.namedTuples` is now standard, no language import is needed"),
    (experimental("betterFors"),
     "`experimental.betterFors` is now standard, no language import is needed"),
    (experimental("into"),
     "`experimental.into` is now standard, no language import is needed"),
    (experimental("packageObjectValues"),
     "The `experimental.packageObjectValues` language import is no longer needed; the feature is now in preview and can be enabled with the -preview flag"),
    (experimental("relaxedLambdaSyntax"),
     "The `experimental.relaxedLambdaSyntax` language import is no longer needed; the feature is now in preview and can be enabled with the -preview flag"),
  )

  /** Deprecated features that were enabled via the -language command-line setting. */
  def deprecatedSettingFeatures(using Context): List[(TermName, String)] =
    deprecatedFeatures.filter((n, _) => enabledBySetting(n))

  /** Emit a deprecation warning for each deprecated feature enabled via -language. */
  def checkDeprecatedSettingFeatures(using Context): Unit =
    for (name, msg) <- deprecatedSettingFeatures do
      report.deprecationWarning(em"Option -language:$name is deprecated: $msg", NoSourcePosition)

  /** Warn when a deprecated language feature is imported. */
  def warnDeprecatedLanguageImports(prefix: TermName, selectors: List[untpd.ImportSelector])(using Context): Unit =
    for sel <- selectors if !sel.isWildcard && !sel.isUnimport do
      val feature = QualifiedName(prefix, sel.name)
      deprecatedFeatures.collectFirst:
        case (`feature`, msg) => report.deprecationWarning(em"$msg", sel.srcPos)

  // legacy language features from Scala 2 that are no longer supported.
  val legacyFeatures = List(
    "higherKinds",
    "existentials",
    "reflectiveCalls"
  )

  private def enabledLanguageFeaturesBySetting(using Context): List[String] =
    ctx.settings.language.value.asInstanceOf

  /** Is `feature` enabled by by a command-line setting? The enabling setting is
   *
   *       -language:<prefix>feature
   *
   *  where <prefix> is the fully qualified name of `owner`, followed by a ".",
   *  but subtracting the prefix `scala.language.` at the front.
   */
  def enabledBySetting(feature: TermName)(using Context): Boolean =
    enabledLanguageFeaturesBySetting.contains(feature.toString)

  /** Is `feature` enabled by by an import? This is the case if the feature
   *  is imported by a named import
   *
   *       import owner.feature
   *
   *  and there is no visible nested import that excludes the feature, as in
   *
   *       import owner.{ feature => _ }
   */
  def enabledByImport(feature: TermName)(using Context): Boolean =
    //atPhase(typerPhase) {
      val info = ctx.importInfo
      info != null && info.featureImported(feature)
    //}

  /** Is `feature` enabled by either a command line setting or an import?
   *  @param  feature   The name of the feature
   *  @param  owner     The prefix symbol (nested in `scala.language`) where the
   *                    feature is defined.
   */
  def enabled(feature: TermName)(using Context): Boolean =
    enabledBySetting(feature) || enabledByImport(feature)

  /** Is auto-tupling enabled? */
  def autoTuplingEnabled(using Context): Boolean = !enabled(nme.noAutoTupling)

  def dynamicsEnabled(using Context): Boolean = enabled(nme.dynamics)

  def dependentEnabled(using Context) = enabled(dependent)

  def namedTypeArgsEnabled(using Context) = enabled(namedTypeArguments)

  def genericNumberLiteralsEnabled(using Context) = enabled(genericNumberLiterals)

  def scala2ExperimentalMacroEnabled(using Context) = enabled(scala2macros)

  def quotedPatternsWithPolymorphicFunctionsEnabled(using Context) =
    enabled(quotedPatternsWithPolymorphicFunctions)
  
  def inlineTraitsEnabled(using Context) = 
    enabledBySetting(inlineTraits)
    || enabledBySetting(specializedTraits)
    || ctx.compilationUnit.knowsInlineTraits
  
  /** Is pureFunctions enabled for this compilation unit? */
  def pureFunsEnabled(using Context) =
    enabledBySetting(pureFunctions)
    || ctx.compilationUnit.knowsPureFuns
    || ccEnabled

  /** Is capture checking enabled by a command-line setting? */
  def ccEnabledBySetting(using Context): Boolean =
    enabledBySetting(captureChecking)
    || enabledBySetting(separationChecking)
    || enabledBySetting(safe)

  /** Is capture checking enabled for this compilation unit? */
  def ccEnabled(using Context) =
    ccEnabledBySetting
    || ctx.originalCompilationUnit.needsCaptureChecking

  /** Is separation checking enabled for this compilation unit? */
  def sepChecksEnabled(using Context) =
    enabledBySetting(separationChecking)
    || ctx.originalCompilationUnit.needsSeparationChecking

  /** Is safe mode set for this compilation unit? */
  def safeEnabled(using Context) =
    enabledBySetting(safe)
    || ctx.originalCompilationUnit.safeMode

  /** Is magic enabled for this compilation unit? */
  def magicEnabled(using Context) =
    enabledBySetting(magic)
    || ctx.originalCompilationUnit.magic

  /** Are inline traits enabled for this compilation unit */
  def inlineTraitsEnabledSomewhere(using Context) =
    enabledBySetting(inlineTraits)
    || enabledBySetting(specializedTraits)
    || ctx.run != null && ctx.run.nn.inlineTraitsImportEncountered

  /** Is pureFunctions enabled for any of the currently compiled compilation units? */
  def pureFunsEnabledSomewhere(using Context) =
    enabledBySetting(pureFunctions)
    || ctx.run != null && ctx.run.nn.pureFunsImportEncountered
    || ccEnabledSomewhere

  /** Is captureChecking enabled for any of the currently compiled compilation units? */
  def ccEnabledSomewhere(using Context) =
    if ctx.run != null then ctx.run.nn.ccEnabledSomewhere
    else ccEnabled

  /** Is qualifiedTypes enabled for this compilation unit? */
  def qualifiedTypesEnabled(using Context) =
    enabledBySetting(qualifiedTypes)

  enum QualifiedTypesMode:
    case Error, Warn, Silent, RuntimeChecks

  /** The active qualified types mode in the current scope. */
  def qualifiedTypesMode(using Context): QualifiedTypesMode =
    if enabled(qualifiedTypesRuntimeChecks) then QualifiedTypesMode.RuntimeChecks
    else if enabled(qualifiedTypesSilent) then QualifiedTypesMode.Silent
    else if enabled(qualifiedTypesWarn) then QualifiedTypesMode.Warn
    else QualifiedTypesMode.Error

  def sourceVersionSetting(using Context): SourceVersion =
    SourceVersion.valueOf(ctx.settings.source.value)

  def sourceVersion(using Context): SourceVersion =
    ctx.compilationUnit.sourceVersion match
      case Some(v) => v
      case none => sourceVersionSetting

  /* Should we behave as scala 2? */
  def shouldBehaveAsScala2(using Context): Boolean =
    sourceVersion.isScala2

  def migrateTo3(using Context): Boolean =
    sourceVersion == `3.0-migration`

  /** If current source migrates to `version`, issue given warning message
   *  and return `true`, otherwise return `false`.
   */
  def warnOnMigration(msg: Message, pos: SrcPos, version: SourceVersion)(using Context): Boolean =
    if sourceVersion.isMigrating && sourceVersion.stable == version
       || (version == `3.0` || version == `3.1`) && migrateTo3
    then
      report.migrationWarning(msg, pos)
      true
    else
      false

  def checkExperimentalFeature(which: String, srcPos: SrcPos, note: => String = "")(using Context) =
    if !isExperimentalEnabled then
      report.error(experimentalUseSite(which) + note, srcPos)

  private def ccException(sym: Symbol)(using Context): Boolean =
    ccEnabledSomewhere && (defn.ccExperimental.contains(sym)
      || sym.exists && defn.ccExperimental.contains(sym.owner))

  def checkExperimentalDef(sym: Symbol, srcPos: SrcPos)(using Context) =
    val experimentalSym =
      if sym.hasAnnotation(defn.ExperimentalAnnot) then sym
      else if sym.owner.hasAnnotation(defn.ExperimentalAnnot) then sym.owner
      else NoSymbol
    if !isExperimentalEnabled && !ccException(experimentalSym) then
      val msg =
        experimentalSym.getAnnotation(defn.ExperimentalAnnot).map {
          case ExperimentalAnnotation(msg) if msg.nonEmpty => s": $msg"
          case _ => ""
        }.getOrElse("")
      val markedExperimental =
        if experimentalSym.exists
        then i"$experimentalSym is marked @experimental$msg"
        else i"$sym inherits @experimental$msg"
      report.error(markedExperimental + "\n\n" + experimentalUseSite("definition"), srcPos)

  private def experimentalUseSite(which: String): String =
    s"""Experimental $which may only be used under experimental mode:
       |  1. in a definition marked as @experimental, or
       |  2. an experimental feature is imported at the package level, or
       |  3. compiling with the -experimental compiler flag.
       |""".stripMargin

  def isExperimentalEnabled(using Context): Boolean =
    ctx.settings.experimental.value ||
    experimentalAutoEnableFeatures.exists(enabled)

  def experimentalEnabledByLanguageSetting(using Context): Option[TermName] =
    experimentalAutoEnableFeatures.find(enabledBySetting)

  def isExperimentalEnabledByImport(using Context): Boolean =
    experimentalAutoEnableFeatures.exists(enabledByImport)

  /** Global language imports that affect parsing and must be handled specially.
   *  These need per-compilation-unit flags (set in `handleGlobalLanguageImport`)
   *  and also require propagation to rootCtx in the REPL and hoisting in the
   *  snippet compiler so they take effect across inputs (i16250).
   */
  val globalLanguageImports: Set[TermName] =
    Set(pureFunctions, captureChecking, separationChecking, safe, inlineTraits)

  /** Handle a global language import `import language.<prefix>.<imported>`.
   *  Sets the compilation unit's and current run's fields accordingly.
   *  @return true iff the import was handled
   */
  def handleGlobalLanguageImport(prefix: TermName, imported: Name)(using Context): Boolean =
    QualifiedName(prefix, imported.asTermName) match
      case `pureFunctions` =>
        ctx.compilationUnit.knowsPureFuns = true
        if ctx.run != null then ctx.run.nn.pureFunsImportEncountered = true
        true
      case `captureChecking` =>
        ctx.compilationUnit.needsCaptureChecking = true
        if ctx.run != null then ctx.run.nn.ccEnabledSomewhere = true
        true
      case `separationChecking` =>
        ctx.compilationUnit.needsCaptureChecking = true
        ctx.compilationUnit.needsSeparationChecking = true
        if ctx.run != null then ctx.run.nn.ccEnabledSomewhere = true
        true
      case `safe` =>
        ctx.compilationUnit.needsCaptureChecking = true
        ctx.compilationUnit.safeMode = true
        if ctx.run != null then ctx.run.nn.ccEnabledSomewhere = true
        true
      case `magic` =>
        ctx.compilationUnit.magic = true
        true
      case `inlineTraits` =>
        ctx.compilationUnit.knowsInlineTraits = true 
        if ctx.run != null then ctx.run.nn.inlineTraitsImportEncountered = true
        true
      case _ =>
        false

  def isPreviewEnabled(using Context): Boolean =
    ctx.settings.preview.value

  def checkPreviewFeature(which: String, srcPos: SrcPos, note: => String = "")(using Context) =
    if !isPreviewEnabled then
      report.error(previewUseSite(which) + note, srcPos)

  def checkPreviewDef(sym: Symbol, srcPos: SrcPos)(using Context) = if !isPreviewEnabled then
    val previewSym =
      if sym.hasAnnotation(defn.PreviewAnnot) then sym
      else if sym.owner.hasAnnotation(defn.PreviewAnnot) then sym.owner
      else NoSymbol
    val msg =
      previewSym.getAnnotation(defn.PreviewAnnot).collectFirst {
        case PreviewAnnotation(msg) if msg.nonEmpty => s": $msg"
      }.getOrElse("")
    val markedPreview =
      if previewSym.exists
      then i"$previewSym is marked @preview$msg"
      else i"$sym inherits @preview$msg"
    report.error(i"${markedPreview}\n\n${previewUseSite("definition")}", srcPos)

  private def previewUseSite(which: String): String =
    s"Preview $which may only be used when compiling with the `-preview` compiler flag"
end Feature
