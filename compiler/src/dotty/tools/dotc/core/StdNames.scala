package dotty.tools.dotc
package core

import scala.collection.mutable
import scala.annotation.switch
import scala.annotation.internal.sharable
import Names.*
import Symbols.*
import Contexts.*

object StdNames {

/** Base strings from which synthetic names are derived. */

  object str {
    inline val SETTER_SUFFIX            = "_="
    inline val EXPAND_SEPARATOR         = "$$"
    inline val TRAIT_SETTER_SEPARATOR   = "$_setter_$"
    inline val SUPER_PREFIX             = "super$"
    inline val INITIALIZER_PREFIX       = "initial$"
    inline val AVOID_CLASH_SUFFIX       = "$_avoid_name_clash_$"
    inline val MODULE_SUFFIX            = "$"
    inline val TOPLEVEL_SUFFIX          = "$package"
    inline val NAME_JOIN                = "$"
    inline val DEFAULT_GETTER           = "$default$"
    inline val LOCALDUMMY_PREFIX        = "<local "       // owner of local blocks
    inline val ANON_CLASS               = "$anon"
    inline val ANON_FUN                 = "$anonfun"
    inline val SPECIALIZED_TRAIT_SUFFIX = "$$sp"
    inline val SPECIALIZED_TRAIT_IMPL_SUFFIX = "$impl"
    inline val SPECIALIZED_TRAIT_TYPE_SEP = "$"

    inline val REPL_SESSION_LINE  = "rs$line$"
    inline val REPL_ASSIGN_SUFFIX = "$assign"
    inline val REPL_RES_PREFIX    = "res"

    inline val MODULE_INSTANCE_FIELD      = "MODULE$"

    inline val Function                   = "Function"
    inline val ContextFunction            = "ContextFunction"
    inline val ErasedContextFunction      = "ErasedContextFunction"
    inline val AbstractFunction           = "AbstractFunction"
    inline val Tuple                      = "Tuple"
    inline val Product                    = "Product"

    @sharable
    private val disallowed = java.util.regex.Pattern.compile("""[<>]""")
    def sanitize(str: String): String = disallowed.matcher(str).replaceAll("""\$""")
  }

  abstract class DefinedNames[N <: Name] {
    extension (s: String) def N: N
    protected def fromName(name: Name): N = name.toString.N

    private val kws = mutable.Set.empty[N]
    protected def kw(name: N): N = { kws += name; name }

    final val keywords: collection.Set[N] = kws
  }

  abstract class ScalaNames[N <: Name] extends DefinedNames[N] {
    protected def encode(s: String): N = fromName(s.N.encode)

// Keywords, need to come first -----------------------

    final val ABSTRACTkw  = kw("abstract".N)
    final val CASEkw      = kw("case".N)
    final val CLASSkw     = kw("class".N)
    final val CATCHkw     = kw("catch".N)
    final val DEFkw       = kw("def".N)
    final val DOkw        = kw("do".N)
    final val ELSEkw      = kw("else".N)
    final val EXTENDSkw   = kw("extends".N)
    final val FALSEkw     = kw("false".N)
    final val FINALkw     = kw("final".N)
    final val FINALLYkw   = kw("finally".N)
    final val FORkw       = kw("for".N)
    final val FORSOMEkw   = kw("forSome".N)
    final val IFkw        = kw("if".N)
    final val IMPLICITkw  = kw("implicit".N)
    final val IMPORTkw    = kw("import".N)
    final val LAZYkw      = kw("lazy".N)
    final val MACROkw     = kw("macro".N)
    final val MATCHkw     = kw("match".N)
    final val NEWkw       = kw("new".N)
    final val NULLkw      = kw("null".N)
    final val OBJECTkw    = kw("object".N)
    final val OVERRIDEkw  = kw("override".N)
    final val PACKAGEkw   = kw("package".N)
    final val PRIVATEkw   = kw("private".N)
    final val PROTECTEDkw = kw("protected".N)
    final val RETURNkw    = kw("return".N)
    final val SEALEDkw    = kw("sealed".N)
    final val SUPERkw     = kw("super".N)
    final val THENkw      = kw("then".N)
    final val THISkw      = kw("this".N)
    final val THROWkw     = kw("throw".N)
    final val TRAITkw     = kw("trait".N)
    final val TRUEkw      = kw("true".N)
    final val TRYkw       = kw("try".N)
    final val TYPEkw      = kw("type".N)
    final val VALkw       = kw("val".N)
    final val VARkw       = kw("var".N)
    final val WITHkw      = kw("with".N)
    final val WHILEkw     = kw("while".N)
    final val YIELDkw     = kw("yield".N)
    final val DOTkw       = kw(".".N)
    final val USCOREkw    = kw("_".N)
    final val COLONkw     = kw(":".N)
    final val EQUALSkw    = kw("=".N)
    final val ARROWkw     = kw("=>".N)
    final val LARROWkw    = kw("<-".N)
    final val SUBTYPEkw   = kw("<:".N)
    final val VIEWBOUNDkw = kw("<%".N)
    final val SUPERTYPEkw = kw(">:".N)
    final val HASHkw      = kw("#".N)
    final val ATkw        = kw("@".N)

    val ANON_CLASS                 = str.ANON_CLASS.N
    val ANON_FUN                   = str.ANON_FUN.N
    val BITMAP_PREFIX              = "bitmap$".N           // @darkdimius: $bitmap? Also, the next 4 names are unused.
    val BITMAP_NORMAL              = BITMAP_PREFIX         // initialization bitmap for public/protected lazy vals
    val BITMAP_TRANSIENT           = s"${BITMAP_PREFIX}trans$$".N    // initialization bitmap for transient lazy vals
    val BITMAP_CHECKINIT           = s"${BITMAP_PREFIX}init$$".N      // initialization bitmap for checkinit values
    val BITMAP_CHECKINIT_TRANSIENT = s"${BITMAP_PREFIX}inittrans$$".N // initialization bitmap for transient checkinit values
    val DEFAULT_GETTER             = str.DEFAULT_GETTER.N
    val DEFAULT_GETTER_INIT        = "$lessinit$greater".N
    val DO_WHILE_PREFIX            = "doWhile$".N
    val DOLLAR_VALUES              = "$values".N
    val DOLLAR_NEW                 = "$new".N
    val EMPTY                      = "".N
    val EMPTY_PACKAGE              = "<empty>".N
    val EXCEPTION_RESULT_PREFIX    = "exceptionResult".N
    val EXPAND_SEPARATOR           = str.EXPAND_SEPARATOR.N
    val IMPORT                     = "<import>".N
    val MODULE_SUFFIX              = str.MODULE_SUFFIX.N
    val OPS_PACKAGE                = "<special-ops>".N
    val OVERLOADED                 = "<overloaded>".N
    val PACKAGE                    = "package".N
    val PACKAGE_INFO               = "package-info".N
    val ROOT                       = "<root>".N
    val SPEC                       = "$spec".N
    val SPECIALIZED_SUFFIX         = "$sp".N
    val SUPER_PREFIX               = "super$".N
    val WHILE_PREFIX               = "while$".N
    val DEFAULT_EXCEPTION_NAME     = "ex$".N
    val INITIALIZER_PREFIX         = "initial$".N
    val BOUNDTYPE_ANNOT            = "$boundType$".N
    val QUOTE                      = "'".N
    val TYPE_QUOTE                 = "type_'".N
    val TRAIT_SETTER_SEPARATOR     = str.TRAIT_SETTER_SEPARATOR.N
    val AMBIGUOUS                  = "/* ambiguous */".N
    val MISSING                    = "/* missing */".N

    // value types (and AnyRef) are all used as terms as well
    // as (at least) arguments to the @specialize annotation.
    final val Boolean = "Boolean".N
    final val Byte    = "Byte".N
    final val Char    = "Char".N
    final val Double  = "Double".N
    final val Float   = "Float".N
    final val Int     = "Int".N
    final val Long    = "Long".N
    final val Short   = "Short".N
    final val Unit    = "Unit".N

    final val ScalaValueNames: _root_.scala.List[N] =
      _root_.scala.List(Byte, Char, Short, Int, Long, Float, Double, Boolean, Unit)

    // some types whose companions we utilize
    final val AnyRef     = "AnyRef".N
    final val Array      = "Array".N
    final val List       = "List".N
    final val Seq        = "Seq".N
    final val Symbol     = "Symbol".N
    final val ClassTag   = "ClassTag".N
    final val classTag   = "classTag".N
    final val WeakTypeTag = "WeakTypeTag".N
    final val TypeTag    = "TypeTag".N
    final val typeTag    = "typeTag".N
    final val Expr       = "Expr".N
    final val String     = "String".N
    final val Option     = "Option".N
    final val Annotation = "Annotation".N

    // fictions we use as both types and terms
    final val ERROR    = "<error>".N
    final val NO_NAME  = "<none>".N  // formerly NOSYMBOL
    final val WILDCARD = "_".N

// ----- Type names -----------------------------------------

    final val BYNAME_PARAM_CLASS             = "<byname>".N
    final val EQUALS_PATTERN                 = "<equals>".N
    final val LOCAL_CHILD                    = "<local child>".N
    final val REPEATED_PARAM_CLASS           = "<repeated>".N
    final val WILDCARD_STAR                  = "_*".N
    final val REIFY_TREECREATOR_PREFIX       = "$treecreator".N
    final val REIFY_TYPECREATOR_PREFIX       = "$typecreator".N

    final val Any                 = "Any".N
    final val AnyKind             = "AnyKind".N
    final val AnyVal              = "AnyVal".N
    final val ExprApi             = "ExprApi".N
    final val Mirror              = "Mirror".N
    final val Nothing             = "Nothing".N
    final val NotNull             = "NotNull".N
    final val Null                = "Null".N
    final val Object              = "Object".N
    final val FlexibleType        = "<FlexibleType>".N
    final val FromJavaObject      = "<FromJavaObject>".N
    final val Record              = "Record".N
    final val Product             = "Product".N
    final val PartialFunction     = "PartialFunction".N
    final val PrefixType          = "PrefixType".N
    final val Serializable        = "Serializable".N
    final val Singleton           = "Singleton".N
    final val Throwable           = "Throwable".N
    final val IOOBException       = "IndexOutOfBoundsException".N
    final val FunctionXXL         = "FunctionXXL".N

    final val Abs                  = "Abs".N
    final val And                  = "&&".N
    final val BitwiseAnd           = "BitwiseAnd".N
    final val BitwiseOr            = "BitwiseOr".N
    final val Div                  = "/".N
    final val Equals               = "==".N
    final val Ge                   = ">=".N
    final val Gt                   = ">".N
    final val IsConst              = "IsConst".N
    final val Le                   = "<=".N
    final val Length               = "Length".N
    final val Lt                   = "<".N
    final val Matches              = "Matches".N
    final val Max                  = "Max".N
    final val Min                  = "Min".N
    final val Minus                = "-".N
    final val Mod                  = "%".N
    final val Negate               = "Negate".N
    final val Not                  = "!".N
    final val NotEquals            = "!=".N
    final val NumberOfLeadingZeros = "NumberOfLeadingZeros".N
    final val Or                   = "||".N
    final val Plus                 = "+".N
    final val S                    = "S".N
    final val Substring            = "Substring".N
    final val CharAt               = "CharAt".N
    final val Times                = "*".N
    final val ToInt                = "ToInt".N
    final val ToLong               = "ToLong".N
    final val ToFloat              = "ToFloat".N
    final val ToDouble             = "ToDouble".N
    final val ToString             = "ToString".N
    final val Xor                  = "^".N

    final val ClassManifest       = "ClassManifest".N
    final val Enum                = "Enum".N
    final val Group               = "Group".N
    final val Tree                = "Tree".N
    final val Type                = "Type".N
    final val TypeTree            = "TypeTree".N
    final val Underlying          = "Underlying".N

    // Annotation simple names, used in Namer
    final val BeanPropertyAnnot = "BeanProperty".N
    final val BooleanBeanPropertyAnnot = "BooleanBeanProperty".N
    final val bridgeAnnot = "bridge".N

    // Classfile Attributes
    final val AnnotationDefaultATTR            = "AnnotationDefault".N
    final val BridgeATTR                       = "Bridge".N
    final val CodeATTR                         = "Code".N
    final val ConstantValueATTR                = "ConstantValue".N
    final val DeprecatedATTR                   = "Deprecated".N
    final val ExceptionsATTR                   = "Exceptions".N
    final val InnerClassesATTR                 = "InnerClasses".N
    final val MethodParametersATTR             = "MethodParameters".N
    final val LineNumberTableATTR              = "LineNumberTable".N
    final val LocalVariableTableATTR           = "LocalVariableTable".N
    final val RecordATTR                       = "Record".N
    final val RuntimeVisibleAnnotationATTR     = "RuntimeVisibleAnnotations".N   // RetentionPolicy.RUNTIME.N
    final val RuntimeInvisibleAnnotationATTR   = "RuntimeInvisibleAnnotations".N // RetentionPolicy.CLASS.N
    final val RuntimeParamAnnotationATTR       = "RuntimeVisibleParameterAnnotations".N // RetentionPolicy.RUNTIME (annotations on parameters).N
    final val RuntimeVisibleTypeAnnotationATTR   = "RuntimeVisibleTypeAnnotations".N   // RetentionPolicy.RUNTIME (annotations on types).N
    final val RuntimeInvisibleTypeAnnotationATTR = "RuntimeInvisibleTypeAnnotations".N // RetentionPolicy.CLASS (annotations on types).N
    final val ScalaATTR                        = "Scala".N
    final val ScalaSignatureATTR               = "ScalaSig".N
    final val TASTYATTR                        = "TASTY".N
    final val SignatureATTR                    = "Signature".N
    final val SourceFileATTR                   = "SourceFile".N
    final val SyntheticATTR                    = "Synthetic".N
    final val PermittedSubclassesATTR          = "PermittedSubclasses".N

// ----- Term names -----------------------------------------

    // Compiler-internal
    val CBCompanion              = "<context-bound-companion>".N
    val CONSTRUCTOR              = "<init>".N
    val STATIC_CONSTRUCTOR       = "<clinit>".N
    val EVT2U                    = "evt2u$".N
    val EQEQ_LOCAL_VAR           = "eqEqTemp$".N
    val LAZY_FIELD_OFFSET        = "OFFSET$".N
    val OOS_EXISTENTIAL          = "<out-of-scope-existential>".N
    val OUTER                    = "$outer".N
    val REFINE_CLASS             = "<refinement>".N
    val ROOTPKG                  = "_root_".N
    val SELF                     = "$this".N
    val SKOLEM                   = "<skolem>".N
    val TRAIT_CONSTRUCTOR        = "$init$".N
    val TRY_BLOCK                = "<try block>".N
    val THROWS                   = "$throws".N
    val U2EVT                    = "u2evt$".N
    val ALLARGS                  = "$allArgs".N
    val UPARROW                  = "^".N

    final val Nil                = "Nil".N
    final val Predef             = "Predef".N
    final val BoxedUnit          = "BoxedUnit".N

    val x_0   = "x$0".N
    val x_1   = "x$1".N
    val x_2   = "x$2".N
    val x_3   = "x$3".N
    val x_4   = "x$4".N
    val x_5   = "x$5".N
    val x_6   = "x$6".N
    val x_7   = "x$7".N
    val x_8   = "x$8".N
    val x_9   = "x$9".N
    val _1   = "_1".N
    val _2   = "_2".N
    val _3   = "_3".N
    val _4   = "_4".N
    val _5   = "_5".N
    val _6   = "_6".N
    val _7   = "_7".N
    val _8   = "_8".N
    val _9   = "_9".N
    val _10  = "_10".N
    val _11  = "_11".N
    val _12  = "_12".N
    val _13  = "_13".N
    val _14  = "_14".N
    val _15  = "_15".N
    val _16  = "_16".N
    val _17  = "_17".N
    val _18  = "_18".N
    val _19  = "_19".N
    val _20  = "_20".N
    val _21  = "_21".N
    val _22  = "_22".N

    val *    = "*".N
    val ?    = "?".N
    val ???  = "???".N

    val genericWrapArray     = "genericWrapArray".N
    def wrapRefArray         = "wrapRefArray".N
    def wrapXArray(clsName: Name) = ("wrap" + clsName + "Array").N

    // Compiler utilized names

    val AnnotatedType        = "AnnotatedType".N
    val AppliedTypeTree      = "AppliedTypeTree".N
    val ArrayAnnotArg        = "ArrayAnnotArg".N
    val CAP                  = "CAP".N
    val CapSet               = "CapSet".N
    val Constant             = "Constant".N
    val ConstantType         = "ConstantType".N
    val Eql                  = "Eql".N
    val EnumValue            = "EnumValue".N
    val ExistentialTypeTree  = "ExistentialTypeTree".N
    val Flag                 = "Flag".N
    val Fields               = "Fields".N
    val From                 = "From".N
    val Ident                = "Ident".N
    val Import               = "Import".N
    val Literal              = "Literal".N
    val LiteralAnnotArg      = "LiteralAnnotArg".N
    val Matchable            = "Matchable".N
    val MatchCase            = "MatchCase".N
    val MirroredElemTypes    = "MirroredElemTypes".N
    val MirroredElemLabels   = "MirroredElemLabels".N
    val MirroredLabel        = "MirroredLabel".N
    val MirroredMonoType     = "MirroredMonoType".N
    val MirroredType         = "MirroredType".N
    val Modifiers            = "Modifiers".N
    val NamedTuple           = "NamedTuple".N
    val NestedAnnotArg       = "NestedAnnotArg".N
    val NoFlags              = "NoFlags".N
    val NoPrefix             = "NoPrefix".N
    val NoSymbol             = "NoSymbol".N
    val NoType               = "NoType".N
    val Pair                 = "Pair".N
    val Ref                  = "Ref".N
    val RootPackage          = "RootPackage".N
    val RootClass            = "RootClass".N
    val Select               = "Select".N
    val Self                 = "Self".N
    val Snippet              = "Snippet".N
    val StringContext        = "StringContext".N
    val This                 = "This".N
    val ThisType             = "ThisType".N
    val Tuple2               = "Tuple2".N
    val Tuple                = "Tuple".N
    val TYPE_                = "TYPE".N
    val TypeApply            = "TypeApply".N
    val TypeRef              = "TypeRef".N
    val UNIT                 = "UNIT".N
    val WitnessNames         = "WitnessNames".N
    val acc                  = "acc".N
    val adhocExtensions      = "adhocExtensions".N
    val andThen              = "andThen".N
    val annotation           = "annotation".N
    val any                  = "any".N
    val any2stringadd        = "any2stringadd".N
    val anyClass             = "anyClass".N
    val anyHash              = "anyHash".N
    val anyValClass          = "anyValClass".N
    val append               = "append".N
    val apply                = "apply".N
    val applyDynamic         = "applyDynamic".N
    val applyDynamicNamed    = "applyDynamicNamed".N
    val applyOrElse          = "applyOrElse".N
    val args                 = "args".N
    val argv                 = "argv".N
    val argGetter            = "argGetter".N
    val arrayClass           = "arrayClass".N
    val arrayElementClass    = "arrayElementClass".N
    val arrayType            = "arrayType".N
    val arrayValue           = "arrayValue".N
    val array_apply          = "array_apply".N
    val array_clone          = "array_clone".N
    val array_length         = "array_length".N
    val array_update         = "array_update".N
    val arraycopy            = "arraycopy".N
    val arity                = "arity".N
    val as                   = "as".N
    val asTerm               = "asTerm".N
    val asModule             = "asModule".N
    val asMethod             = "asMethod".N
    val asType               = "asType".N
    val asClass              = "asClass".N
    val asInstanceOf_        = "asInstanceOf".N
    val asInstanceOfPM       = "$asInstanceOf$".N
    val assert_              = "assert".N
    val assume_              = "assume".N
    val box                  = "box".N
    val break                = "break".N
    val build                = "build".N
    val bundle               = "bundle".N
    val bytes                = "bytes".N
    val canEqual_            = "canEqual".N
    val canEqualAny          = "canEqualAny".N
    val caps                 = "caps".N
    val captureChecking      = "captureChecking".N
    val checkInitialized     = "checkInitialized".N
    val classOf              = "classOf".N
    val classType            = "classType".N
    val clone_               = "clone".N
    val cmd                  = "cmd".N
    val command              = "command".N
    val common               = "common".N
    val compiletime          = "compiletime".N
    val compose              = "compose".N
    val conforms_            = "$conforms".N
    val consume              = "consume".N
    val contents             = "contents".N
    val copy                 = "copy".N
    val create               = "create".N
    val currentMirror        = "currentMirror".N
    val curried              = "curried".N
    val deferred             = "deferred".N
    val definitions          = "definitions".N
    val delayedInit          = "delayedInit".N
    val delayedInitArg       = "delayedInit$body".N
    val deprecated           = "deprecated".N
    val derived              = "derived".N
    val derives              = "derives".N
    val doubleHash           = "doubleHash".N
    val dotty                = "dotty".N
    val drop                 = "drop".N
    val dropRight            = "dropRight".N
    val dynamics             = "dynamics".N
    val elem                 = "elem".N
    val elems                = "elems".N
    val emptyValDef          = "emptyValDef".N
    val end                  = "end".N
    val ensureAccessible     = "ensureAccessible".N
    val eq                   = "eq".N
    val eqInstance           = "eqInstance".N
    val equalsNumChar        = "equalsNumChar".N
    val equalsNumNum         = "equalsNumNum".N
    val equalsNumObject      = "equalsNumObject".N
    val equals_              = "equals".N
    val erased               = "erased".N
    val error                = "error".N
    val eval                 = "eval".N
    val eqlAny               = "eqlAny".N
    val ex                   = "ex".N
    val except               = "except".N
    val exceptCapability     = "exceptCapability".N
    val extension            = "extension".N
    val experimental         = "experimental".N
    val f                    = "f".N
    val false_               = "false".N
    val filter               = "filter".N
    val finalize_            = "finalize".N
    val find_                = "find".N
    val flagsFromBits        = "flagsFromBits".N
    val flatMap              = "flatMap".N
    val floatHash            = "floatHash".N
    val foreach              = "foreach".N
    val format               = "format".N
    val fresh                = "fresh".N
    val fromDigits           = "fromDigits".N
    val fromProduct          = "fromProduct".N
    val genericArrayOps      = "genericArrayOps".N
    val genericClass         = "genericClass".N
    val get                  = "get".N
    val getClass_            = "getClass".N
    val getOrElse            = "getOrElse".N
    val hasNext              = "hasNext".N
    val hashCode_            = "hashCode".N
    val _hashCode_           = "_hashCode".N
    val hash_                = "hash".N
    val head                 = "head".N
    val help                 = "help".N
    val higherKinds          = "higherKinds".N
    val idx                  = "idx".N
    val identity             = "identity".N
    val implicitConversions  = "implicitConversions".N
    val implicitly           = "implicitly".N
    val in                   = "in".N
    val initially            = "initially".N
    val inline               = "inline".N
    val infix                = "infix".N
    val info                 = "info".N
    val inlinedEquals        = "inlinedEquals".N
    val internal             = "internal".N
    val into                 = "into".N
    val isArray              = "isArray".N
    val isDefinedAt          = "isDefinedAt".N
    val isDefinedAtImpl      = "$isDefinedAt".N
    val isDefined            = "isDefined".N
    val isEmpty              = "isEmpty".N
    val isInstanceOf_        = "isInstanceOf".N
    val isInstanceOfPM       = "$isInstanceOf$".N
    val isSameLabelAs        = "isSameLabelAs".N
    val java                 = "java".N
    val key                  = "key".N
    val label                = "label".N
    val lang                 = "lang".N
    val language             = "language".N
    val length               = "length".N
    val lengthCompare        = "lengthCompare".N
    val local                = "local".N
    val longHash             = "longHash".N
    val macroThis            = "_this".N
    val macroContext         = "c".N
    val main                 = "main".N
    val manifest             = "manifest".N
    val ManifestFactory      = "ManifestFactory".N
    val manifestToTypeTag    = "manifestToTypeTag".N
    val map                  = "map".N
    val materializeClassTag  = "materializeClassTag".N
    val materializeWeakTypeTag = "materializeWeakTypeTag".N
    val materializeTypeTag   = "materializeTypeTag".N
    val maybeCapability      = "maybeCapability".N
    val mirror               = "mirror".N
    val moduleClass          = "moduleClass".N
    val name                 = "name".N
    val nameDollar           = "$name".N
    val ne                   = "ne".N
    val newFreeTerm          = "newFreeTerm".N
    val newFreeType          = "newFreeType".N
    val newScopeWith         = "newScopeWith".N
    val next                 = "next".N
    val nmeNewTermName       = "newTermName".N
    val nmeNewTypeName       = "newTypeName".N
    val nn                   = "nn".N
    val noAutoTupling        = "noAutoTupling".N
    val normalize            = "normalize".N
    val notifyAll_           = "notifyAll".N
    val notify_              = "notify".N
    val null_                = "null".N
    val ofDim                = "ofDim".N
    val on                   = "on".N
    val only                 = "only".N
    val onlyCapability       = "onlyCapability".N
    val opaque               = "opaque".N
    val open                 = "open".N
    val ordinal              = "ordinal".N
    val ordinalDollar        = "$ordinal".N
    val ordinalDollar_       = "_$ordinal".N
    val origin               = "origin".N
    val parameters           = "parameters".N
    val parts                = "parts".N
    val postfixOps           = "postfixOps".N
    val prefix               = "prefix".N
    val processEscapes       = "processEscapes".N
    val productArity         = "productArity".N
    val productElement       = "productElement".N
    val productElementName   = "productElementName".N
    val productIterator      = "productIterator".N
    val productPrefix        = "productPrefix".N
    val qualified            = "qualified".N
    val qualifiedTypes       = "qualifiedTypes".N
    val quotes               = "quotes".N
    val raw_                 = "raw".N
    val readOnlyCapability   = "readOnlyCapability".N
    val rd                   = "rd".N
    val refl                 = "refl".N
    val reflect              = "reflect".N
    val reflectiveSelectable = "reflectiveSelectable".N
    val reify                = "reify".N
    val releaseFence         = "releaseFence".N
    val retains              = "retains".N
    val retainsByName        = "retainsByName".N
    val retainsCap           = "retainsCap".N
    val rootMirror           = "rootMirror".N
    val run                  = "run".N
    val runOrElse            = "runOrElse".N
    val runtime              = "runtime".N
    val runtimeChecked       = "runtimeChecked".N
    val runtimeClass         = "runtimeClass".N
    val runtimeMirror        = "runtimeMirror".N
    val s                    = "s".N
    val sameElements         = "sameElements".N
    val scala                = "scala".N
    val selectDynamic        = "selectDynamic".N
    val selectOverloadedMethod = "selectOverloadedMethod".N
    val selectTerm           = "selectTerm".N
    val selectType           = "selectType".N
    val self                 = "self".N
    val seqToArray           = "seqToArray".N
    val setAccessible        = "setAccessible".N
    val setAnnotations       = "setAnnotations".N
    val setSymbol            = "setSymbol".N
    val setType              = "setType".N
    val setTypeSignature     = "setTypeSignature".N
    val spread               = "spread".N
    val standardInterpolator = "standardInterpolator".N
    val staticClass          = "staticClass".N
    val staticModule         = "staticModule".N
    val staticPackage        = "staticPackage".N
    val strictEquality       = "strictEquality".N
    val synchronized_        = "synchronized".N
    val tag                  = "tag".N
    val tail                 = "tail".N
    val `then`               = "then".N
    val this_                = "this".N
    val thisPrefix           = "thisPrefix".N
    val throw_               = "throw".N
    val throws               = "throws".N
    val toArray              = "toArray".N
    val toList               = "toList".N
    val toTuple              = "toTuple".N
    val toObjectArray        = "toObjectArray".N
    val toSeq                = "toSeq".N
    val toString_            = "toString".N
    val toTypeConstructor    = "toTypeConstructor".N
    val tpe                  = "tpe".N
    val tracked              = "tracked".N
    val transparent          = "transparent".N
    val tree                 = "tree".N
    val true_                = "true".N
    val tupled               = "tupled".N
    val typedProductIterator = "typedProductIterator".N
    val typeTagToManifest    = "typeTagToManifest".N
    val unapply              = "unapply".N
    val unapplySeq           = "unapplySeq".N
    val unbox                = "unbox".N
    val universe             = "universe".N
    val unsafeNulls          = "unsafeNulls".N
    val update               = "update".N
    val updateDynamic        = "updateDynamic".N
    val uses                 = "uses".N
    val using                = "using".N
    val value                = "value".N
    val valueOf              = "valueOf".N
    val fromOrdinal          = "fromOrdinal".N
    val values               = "values".N
    val view_                = "view".N
    val varargGetter         = "varargGetter".N
    val wait_                = "wait".N
    val wildcardType         = "wildcardType".N
    val withFilter           = "withFilter".N
    val withFilterIfRefutable = "withFilterIfRefutable$".N
    val withNames            = "withNames".N
    val WorksheetWrapper     = "WorksheetWrapper".N
    val wrap                 = "wrap".N
    val writeReplace         = "writeReplace".N
    val readResolve          = "readResolve".N
    val zero                 = "zero".N
    val zip                  = "zip".N
    val `++`                 = "++".N
    val nothingRuntimeClass  = "scala.runtime.Nothing$".N
    val nullRuntimeClass     = "scala.runtime.Null$".N

    val synthSwitch          = "$synthSwitch".N
    val _scope               = "$scope".N

    val nothingClass         = "Nothing$".N
    val nullClass            = "Null$".N

    val falseModuleClassNames: Set[N] = Set(nothingClass, nullClass, nothingRuntimeClass, nullRuntimeClass)

    // unencoded operators
    object raw {
      final val AMP    = "&".N
      final val BANG   = "!".N
      final val BAR    = "|".N
      final val DOLLAR = "$".N
      final val GE     = ">=".N
      final val LAMBDA = "λ".N
      final val LE     = "<=".N
      final val MINUS  = "-".N
      final val NE     = "!=".N
      final val PLUS   = "+".N
      final val SLASH  = "/".N
      final val STAR   = "*".N
      final val TILDE  = "~".N

      // kind-projector compat symbols
      final val MINUS_STAR   = "-*".N
      final val PLUS_STAR    = "+*".N
      final val MINUS_USCORE = "-_".N
      final val PLUS_USCORE  = "+_".N

      final val isUnary: Set[Name | Null] = Set(MINUS, PLUS, TILDE, BANG)
    }

    object specializedTypeNames {
      final val Boolean = "Z".N
      final val Byte    = "B".N
      final val Char    = "C".N
      final val Short   = "S".N
      final val Int     = "I".N
      final val Long    = "J".N
      final val Float   = "F".N
      final val Double  = "D".N
      final val Void    = "V".N
      final val Object  = "L".N

      final val prefix = "$m".N
      final val separator = "c".N
      final val suffix = "$sp".N
    }

    // value-conversion methods
    val toByte   = "toByte".N
    val toShort  = "toShort".N
    val toChar   = "toChar".N
    val toInt    = "toInt".N
    val toLong   = "toLong".N
    val toFloat  = "toFloat".N
    val toDouble = "toDouble".N

    // primitive operation methods for structural types mostly
    // overlap with the above, but not for these two.
    val toCharacter = "toCharacter".N
    val toInteger   = "toInteger".N

    // ASCII names for operators
    val ADD       = "+".N
    val AND       = "&".N
    val ASR       = ">>".N
    val DIV       = "/".N
    val EQ        = "==".N
    val EQL       = "=".N
    val GE        = ">=".N
    val GT        = ">".N
    val HASHHASH  = "##".N
    val LE        = "<=".N
    val LSL       = "<<".N
    val LSR       = ">>>".N
    val LT        = "<".N
    val MINUS     = "-".N
    val MOD       = "%".N
    val MUL       = "*".N
    val NE        = "!=".N
    val OR        = "|".N
    val PLUS      = ADD    // technically redundant, but ADD looks funny with MINUS
    val SUB       = MINUS  // ... as does SUB with PLUS
    val XOR       = "^".N
    val ZAND      = "&&".N
    val ZOR       = "||".N
    val PUREARROW = "->".N
    val PURECTXARROW = "?->".N

    // unary operators
    val UNARY_PREFIX = "unary_".N
    val UNARY_~  = "unary_~".N
    val UNARY_+  = "unary_+".N
    val UNARY_-  = "unary_-".N
    val UNARY_!  = "unary_!".N

    // Grouped here so Cleanup knows what tests to perform.
    val CommonOpNames: Set[Name]   = Set(OR, XOR, AND, EQ, NE)
    val ConversionNames: Set[Name] = Set(toByte, toChar, toDouble, toFloat, toInt, toLong, toShort)
    val BooleanOpNames: Set[Name]  = Set(ZOR, ZAND, UNARY_!) ++ CommonOpNames
    val NumberOpNames: Set[Name]   = (
         Set(ADD, SUB, MUL, DIV, MOD, LSL, LSR, ASR, LT, LE, GE, GT)
      ++ Set(UNARY_+, UNARY_-, UNARY_!)
      ++ ConversionNames
      ++ CommonOpNames
    )

    val add                    = "add".N
    val complement             = "complement".N
    val divide                 = "divide".N
    val multiply               = "multiply".N
    val negate                 = "negate".N
    val positive               = "positive".N
    val shiftLogicalRight      = "shiftLogicalRight".N
    val shiftSignedLeft        = "shiftSignedLeft".N
    val shiftSignedRight       = "shiftSignedRight".N
    val subtract               = "subtract".N
    val takeAnd                = "takeAnd".N
    val takeConditionalAnd     = "takeConditionalAnd".N
    val takeConditionalOr      = "takeConditionalOr".N
    val takeModulo             = "takeModulo".N
    val takeNot                = "takeNot".N
    val takeOr                 = "takeOr".N
    val takeRight              = "takeRight".N
    val takeXor                = "takeXor".N
    val testEqual              = "testEqual".N
    val testGreaterOrEqualThan = "testGreaterOrEqualThan".N
    val testGreaterThan        = "testGreaterThan".N
    val testLessOrEqualThan    = "testLessOrEqualThan".N
    val testLessThan           = "testLessThan".N
    val testNotEqual           = "testNotEqual".N

    val isBoxedNumberOrBoolean = "isBoxedNumberOrBoolean".N
    val isBoxedNumber = "isBoxedNumber".N
  }

  class ScalaTermNames extends ScalaNames[TermName] {
    extension (s: String) def N: TermName = termName(s)

    def syntheticParamName(i: Int): TermName = (i: @switch) match {
      case 0  => x_0
      case 1  => x_1
      case 2  => x_2
      case 3  => x_3
      case 4  => x_4
      case 5  => x_5
      case 6  => x_6
      case 7  => x_7
      case 8  => x_8
      case 9  => x_9
      case _  => termName("x$" + i)
    }

    def productAccessorName(j: Int): TermName = (j: @switch) match {
      case 1  => nme._1
      case 2  => nme._2
      case 3  => nme._3
      case 4  => nme._4
      case 5  => nme._5
      case 6  => nme._6
      case 7  => nme._7
      case 8  => nme._8
      case 9  => nme._9
      case 10 => nme._10
      case 11 => nme._11
      case 12 => nme._12
      case 13 => nme._13
      case 14 => nme._14
      case 15 => nme._15
      case 16 => nme._16
      case 17 => nme._17
      case 18 => nme._18
      case 19 => nme._19
      case 20 => nme._20
      case 21 => nme._21
      case 22 => nme._22
      case _  => termName("_" + j)
    }

    def localDummyName(clazz: Symbol)(using Context): TermName =
      termName(str.LOCALDUMMY_PREFIX + clazz.name + ">")

    def newBitmapName(bitmapPrefix: TermName, n: Int): TermName = bitmapPrefix ++ n.toString

    def selectorName(n: Int): TermName = productAccessorName(n + 1)

    object primitive {
      val arrayApply: TermName  = "[]apply".N
      val arrayUpdate: TermName = "[]update".N
      val arrayLength: TermName = "[]length".N
      val names: Set[Name] = Set(arrayApply, arrayUpdate, arrayLength)
    }

    def isPrimitiveName(name: Name): Boolean = primitive.names.contains(name)
  }

  class ScalaTypeNames extends ScalaNames[TypeName] {
    extension (s: String) def N: TypeName = typeName(s)

    def syntheticTypeParamName(i: Int): TypeName = ("X" + i).N

    final val Conforms: TypeName = encode("<:<")

    final val Uninstantiated: TypeName = "?$".N

    val JFunctionPrefix: Seq[TypeName] = (0 to 2).map(i => s"scala.runtime.java8.JFunction${i}".N)
    val JProcedure: Seq[TypeName] = (0 to 22).map(i => s"scala.runtime.function.JProcedure${i}".N)
  }

  abstract class JavaNames[N <: Name] extends DefinedNames[N] {
    final val ABSTRACTkw     = kw("abstract".N)
    final val ASSERTkw       = kw("assert".N)
    final val BOOLEANkw      = kw("boolean".N)
    final val BREAKkw        = kw("break".N)
    final val BYTEkw         = kw("byte".N)
    final val CASEkw         = kw("case".N)
    final val CATCHkw        = kw("catch".N)
    final val CHARkw         = kw("char".N)
    final val CLASSkw        = kw("class".N)
    final val CONSTkw        = kw("const".N)
    final val CONTINUEkw     = kw("continue".N)
    final val DEFAULTkw      = kw("default".N)
    final val DOkw           = kw("do".N)
    final val DOUBLEkw       = kw("double".N)
    final val ELSEkw         = kw("else".N)
    final val ENUMkw         = kw("enum".N)
    final val EXTENDSkw      = kw("extends".N)
    final val FALSEkw        = kw("false".N)
    final val FINALkw        = kw("final".N)
    final val FINALLYkw      = kw("finally".N)
    final val FLOATkw        = kw("float".N)
    final val FORkw          = kw("for".N)
    final val IFkw           = kw("if".N)
    final val GOTOkw         = kw("goto".N)
    final val IMPLEMENTSkw   = kw("implements".N)
    final val IMPORTkw       = kw("import".N)
    final val INSTANCEOFkw   = kw("instanceof".N)
    final val INTkw          = kw("int".N)
    final val INTERFACEkw    = kw("interface".N)
    final val LONGkw         = kw("long".N)
    final val NATIVEkw       = kw("native".N)
    final val NEWkw          = kw("new".N)
    final val PACKAGEkw      = kw("package".N)
    final val PRIVATEkw      = kw("private".N)
    final val PROTECTEDkw    = kw("protected".N)
    final val PUBLICkw       = kw("public".N)
    final val RETURNkw       = kw("return".N)
    final val SHORTkw        = kw("short".N)
    final val STATICkw       = kw("static".N)
    final val STRICTFPkw     = kw("strictfp".N)
    final val SUPERkw        = kw("super".N)
    final val SWITCHkw       = kw("switch".N)
    final val SYNCHRONIZEDkw = kw("synchronized".N)
    final val THISkw         = kw("this".N)
    final val THROWkw        = kw("throw".N)
    final val THROWSkw       = kw("throws".N)
    final val TRANSIENTkw    = kw("transient".N)
    final val TRUEkw         = kw("true".N)
    final val TRYkw          = kw("try".N)
    final val VOIDkw         = kw("void".N)
    final val VOLATILEkw     = kw("volatile".N)
    final val WHILEkw        = kw("while".N)

    final val MODULEid         = "module".N
    final val RECORDid         = "record".N
    final val VARid            = "var".N
    final val YIELDid          = "yield".N

    final val BoxedBoolean       = "java.lang.Boolean".N
    final val BoxedByte          = "java.lang.Byte".N
    final val BoxedCharacter     = "java.lang.Character".N
    final val BoxedDouble        = "java.lang.Double".N
    final val BoxedFloat         = "java.lang.Float".N
    final val BoxedInteger       = "java.lang.Integer".N
    final val BoxedLong          = "java.lang.Long".N
    final val BoxedNumber        = "java.lang.Number".N
    final val BoxedShort         = "java.lang.Short".N
    final val Class              = "java.lang.Class".N
    final val IOOBException      = "java.lang.IndexOutOfBoundsException".N
    final val InvTargetException = "java.lang.reflect.InvocationTargetException".N
    final val MethodAsObject     = "java.lang.reflect.Method".N
    final val NPException        = "java.lang.NullPointerException".N
    final val Object             = "java.lang.Object".N
    final val String             = "java.lang.String".N
    final val Throwable          = "java.lang.Throwable".N

    final val ForName          = "forName".N
    final val GetCause         = "getCause".N
    final val GetClass         = "getClass".N
    final val GetClassLoader   = "getClassLoader".N
    final val GetComponentType = "getComponentType".N
    final val GetMethod        = "getMethod".N
    final val Invoke           = "invoke".N
    final val JavaLang         = "java.lang".N

    final val BeanProperty        = "scala.beans.BeanProperty".N
    final val BooleanBeanProperty = "scala.beans.BooleanBeanProperty".N
    final val JavaSerializable    = "java.io.Serializable".N
  }



  class JavaTermNames extends JavaNames[TermName] {
    extension (s: String) def N: TermName = termName(s)
  }
  class JavaTypeNames extends JavaNames[TypeName] {
    extension (s: String) def N: TypeName = typeName(s)
  }

  val nme:    ScalaTermNames = new ScalaTermNames
  val tpnme:  ScalaTypeNames = new ScalaTypeNames
  val jnme:   JavaTermNames  = new JavaTermNames
  val jtpnme: JavaTypeNames  = new JavaTypeNames
}
