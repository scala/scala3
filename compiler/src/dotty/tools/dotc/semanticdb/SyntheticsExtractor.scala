package dotty.tools.dotc
package semanticdb

import dotty.tools.dotc.ast.desugar
import dotty.tools.dotc.ast.tpd.*
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.Flags.*
import dotty.tools.dotc.core.Names.Name
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.core.NameKinds
import dotty.tools.dotc.util.Spans.Span
import dotty.tools.dotc.{semanticdb => s}

import scala.annotation.tailrec


private[semanticdb] class SyntheticsExtractor:
  import Scala3.{_, given}

  val visited = collection.mutable.Set.empty[Tree]

  def tryFindSynthetic(tree: Tree)(using Context, SemanticSymbolBuilder, TypeOps): Option[s.Synthetic] =
    extension (synth: s.Synthetic)
      def toOpt: Some[s.Synthetic] = Some(synth)

    tree match
      case tree if visited.contains(tree) => None // already processed

      case tree: TypeApply
        if tree.span.isSynthetic &&
          !tree.span.isZeroExtent &&
          !tree.args.exists(_.symbol.isDefinedInSource) &&
          (tree.fun match {
            // for `Bar[Int]` of `class Foo extends Bar[Int]`
            // we'll have `TypeTree(Select(New(AppliedTypeTree(...))), List(Int))`
            // in this case, don't register `*[Int]` to synthetics as we already have `[Int]` in source.
            case Select(New(AppliedTypeTree(_, _)), _) => false

            // for `new SomeJavaClass[Int]()`
            // there will be a synthesized default getter
            // in addition to the source derived one.
            case Select(_, name) if name.is(NameKinds.DefaultGetterName) => false
            case Select(fun, _) if typer.Dynamic.isDynamicMethod(fun.symbol.name) => false
            case fun => !isForSynthetic(fun)
          }) =>
        visited.add(tree)
        val fnTree = tree.fun match
          // Something like `List.apply[Int](1,2,3)`
          case select @ Select(qual, _) if isSyntheticName(select) =>
            s.SelectTree(
              s.OriginalTree(range(qual.span, tree.source)),
              Some(select.toSemanticId)
            )
          case _ =>
            s.OriginalTree(
              range(tree.fun.span, tree.source)
            )
        val targs = tree.toSemanticTypeArgs
        s.Synthetic(
          range(tree.span, tree.source),
          s.TypeApplyTree(
            fnTree, targs
          )
        ).toOpt

      case tree: Apply
        if tree.args.nonEmpty &&
          !isForSynthetic(tree.fun) &&
          tree.args.forall(arg =>
            arg.symbol.isOneOf(GivenOrImplicit) &&
            arg.span.isSynthetic
          ) =>
        s.Synthetic(
          range(tree.span, tree.source),
          s.ApplyTree(
            tree.fun.toSemanticOriginal,
            tree.args.map(_.toSemanticTree),
            SymbolInformation.Property.GIVEN.value
          )
        ).toOpt

      case tree: Apply
          if tree.fun.symbol.is(Implicit) ||
            (tree.fun.symbol.name == nme.apply && tree.fun.span.isSynthetic) =>
        val pos = range(tree.span, tree.source)
        s.Synthetic(
          pos,
          s.ApplyTree(
            tree.fun.toSemanticTree,
            arguments = List(
              s.OriginalTree(pos)
            )
          )
        ).toOpt

      case _ => None

  private type ForClaims = collection.mutable.ListBuffer[Tree]

  /** The synthetic of the `for` clause if it's represented by `tree` and accepted by `forChainTree`.
   *  Also claim every enumerator invocation and tuple of the desugaring, so no extra synthetics for them.
   */
  def claimFor(tree: Tree)(using Context, SemanticSymbolBuilder, TypeOps): Option[s.Synthetic] =
    val chain = tree match
      case _ if visited.contains(tree) => Nil
      case tree: Apply => forRootChain(tree)
      // a `for` clause that starts with value definitions
      case tree: Block if tree.span.isSourceDerived => forChain(tree.expr)
      // the block of the definitions into which the compiler lifted the enumerated value
      case tree: Block =>
        val rest = forRootChain(tree.expr)
        if rest.isEmpty then Nil else tree :: rest
      case _ => Nil
    if chain.isEmpty then None
    else
      given claimed: ForClaims = collection.mutable.ListBuffer.empty
      forChainTree(chain).map { forTree =>
        visited ++= claimed
        s.Synthetic(range(tree.span, tree.source), forTree)
      }

  /** `c` and its `forApp`, if `c` is the outermost enumerator invocation of a `for` clause; otherwise `Nil` */
  private def forRootChain(c: Tree)(using Context): List[Tree] =
    val app = forApp(c)
    if !app.isEmpty && isWritten(c) then c :: app :: Nil else Nil

  @tailrec private def claimForCall(t: Tree)(using claimed: ForClaims): Unit = t match
    case t: GenericApply =>
      claimed += t
      claimForCall(t.fun)
    case _ =>

  /** If given tree is an enumerator invocation of a `for` clause, return it without its arguments but with the
   *  enumerated value only, e.g. `xs.map` in `xs.map[B](f)`. Otherwise, `EmptyTree`. */
  private def forApp(c: Tree)(using Context): Tree = c match
    case c: GenericApply =>
      funPart(c) match
        case ref: RefTree if ref.span.exists && isForName(ref.name) =>
          // check for enumerator: no position, and its method doesn't start after the enumerated value
          def enumeratorApp(app: Tree, qual: Tree): Tree =
            val ok = app.span.isSynthetic && qual.span.exists && ref.span.start <= qual.span.start
              && (!qual.span.isZeroExtent || qual.symbol.is(Synthetic))
            if ok then app else EmptyTree
          if ref.symbol.is(ExtensionMethod) then
            val app = innermostApply(c, EmptyTree)
            enumeratorApp(app, qualifierOf(app))
          else ref match
            case ref: Select => enumeratorApp(ref, ref.qualifier)
            case _ => EmptyTree
        case _ => EmptyTree
    case _ => EmptyTree

  private def isForName(name: Name): Boolean =
    name == nme.map || name == nme.flatMap || name == nme.withFilter || name == nme.foreach

  /** The qualifier of `app`, or the argument of a one-argument application, such as an extension method's */
  @tailrec final def qualifierOf(app: Tree): Tree = app match
    case app: Select => app.qualifier
    case app: TypeApply => qualifierOf(app.fun)
    case Apply(_, qual :: Nil) => qual
    case _ => EmptyTree

  /** The innermost `Apply` among `t` and the nodes below it through `fun`, above the node `stop`; or `EmptyTree` */
  @tailrec private def innermostApply(t: Tree, stop: Tree, found: Tree = EmptyTree): Tree =
    if t eq stop then found
    else t match
      case t: Apply => innermostApply(t.fun, stop, t)
      case t: TypeApply => innermostApply(t.fun, stop, found)
      case _ => found

  // of the enumerator invocations of a `for` clause, only the outermost one has a position from the source
  private def isWritten(c: Tree): Boolean = c match
    case c: GenericApply => c.span.isSourceDerived || isWritten(c.fun)
    case _ => false

  /** The nested chain of trees from the arg tree down to the enumerator invocation that it stands for, possibly
   *  through trees that the compiler added, then that invocation's `forApp`; `Nil` if the arg tree does not stand for
   *  an enumerator invocation of the same `for` clause.
   */
  private def forChain(t: Tree)(using Context): List[Tree] =
    val app = forApp(t)
    if !app.isEmpty then
      if isWritten(t) then Nil else t :: app :: Nil
    else if t.isInstanceOf[ValOrDefDef] || t.span.isSourceDerived then Nil
    else
      val rest = forChainSearch.foldOver(Nil, t)
      if rest.isEmpty then Nil else t :: rest

  private object forChainSearch extends TreeAccumulator[List[Tree]]:
    def apply(found: List[Tree], t: Tree)(using Context): List[Tree] =
      if found.isEmpty then forChain(t) else found

  /** The written body of a closure of the desugaring; for the compiler's pattern check, which has none, the pattern
   *  that it tests
   */
  private def forBody(meth: DefDef)(using Context): Tree = meth.rhs match
    case rhs @ Match(_, (cd: CaseDef) :: rest) if rhs.span.isSynthetic =>
      // two cases: the compiler's pattern check; one: a generator with a pattern
      if rest.isEmpty then cd.body else cd.pat
    case rhs => rhs

  /** The tree of the enumerator invocation `c`, whose `forApp` is `app`; `lifted`: the statements around `c` */
  private def forInvocationTree(c: Tree, app: Tree, lifted: List[Tree])
      (using Context, ForClaims, SemanticSymbolBuilder, TypeOps): Option[s.Tree] =
    innermostApply(c, app) match
      case closureApp @ Apply(_, closureDef(meth) :: rest)
          if funPart(c).symbol.exists && rest.forall {
            case Typed(SeqLiteral(Nil, _), _) => true // empty repeated arg
            case arg => arg.symbol.name.is(NameKinds.DefaultGetterName)
          } =>
        claimForCall(c)
        rest.foreach(claimForCall)
        forPartTree(forUnlifted(qualifierOf(app), lifted)).flatMap { qual =>
          def loop(t: Tree): Option[s.Tree] = t match
            case t: Select if t eq app => Some(s.SelectTree(qual, Some(t.toSemanticId)))
            case t: Apply if t eq app => loop(t.fun).map(fun => s.ApplyTree(fun, List(qual)))
            case t: TypeApply => loop(t.fun).map(fun => s.TypeApplyTree(fun, t.toSemanticTypeArgs))
            case t: Apply if t eq closureApp =>
              for fun <- loop(t.fun); body <- forPartTree(forBody(meth))
              yield s.ApplyTree(fun, List(s.FunctionTree(meth.paramss.flatten.map(_.toSemanticId), body)))
            case t: Apply if t.fun.tpe.widen.isImplicitMethod => loop(t.fun).map { fun =>
              s.ApplyTree(fun, t.args.map(_.toSemanticTree), SymbolInformation.Property.GIVEN.value)
            }
            case _: Apply => None
            case t => Some(t.toSemanticQualifierTree)
          loop(c)
        }
      case _ => None

  /** The enumerated value `qual`; if the compiler lifted it into a local, the right-hand side of the local's
   *  definition among `lifted`, or `EmptyTree` if there is none
   */
  private def forUnlifted(qual: Tree, lifted: List[Tree])(using Context): Tree =
    if !qual.span.isZeroExtent then qual
    else lifted.collectFirst { case vdef: ValDef if vdef.symbol eq qual.symbol => vdef.rhs }.getOrElse(EmptyTree)

  /** What the synthetic of a `for` clause shows for the arg tree, the enumerated value or the closure body of one of
   *  its enumerator invocations; `None` if it cannot
   */
  private def forPartTree(t: Tree)(using Context, ForClaims, SemanticSymbolBuilder, TypeOps): Option[s.Tree] = t match
    // the tuple of the value definitions before a guard; quote the definitions
    case Block(stat :: _, expr) if expr.hasAttachment(desugar.ForArtifact) =>
      claimForCall(expr)
      Option.when(stat.span.exists && t.span.exists)(
        s.OriginalTree(range(Span(stat.span.start, t.span.end), t.source))
      )
    case _ =>
      val chain = forChain(t)
      if chain.nonEmpty then forChainTree(chain)
      else Option.when(t.span.exists)(t.toSemanticOriginal)

  /** Assemble the synthetic tree of an enumerator invocation from the nested chain of trees into which
   *  `forChain` split it; `None` if it cannot.
   */
  private def forChainTree(chain: List[Tree])
      (using Context, ForClaims, SemanticSymbolBuilder, TypeOps): Option[s.Tree] = chain match
    case c :: app :: Nil => forInvocationTree(c, app, Nil)
    case (b: Block) :: c :: app :: Nil => forInvocationTree(c, app, b.stats)
    case (t: Apply) :: (rest @ next :: _) =>
      claimForCall(t)
      forChainTree(rest).map { inner =>
        if next ne t.fun then s.ApplyTree(t.fun.toSemanticTree, List(inner))
        else s.ApplyTree(inner, t.args.map(_.toSemanticTree), SymbolInformation.Property.GIVEN.value)
      }
    case _ :: rest => forChainTree(rest)
    case Nil => None

  private given TreeOps: AnyRef with
    extension (tree: Tree)
      def toSemanticTree(using Context, SemanticSymbolBuilder, TypeOps): s.Tree =
        tree match
          case tree: Apply =>
            s.ApplyTree(
              tree.fun.toSemanticQualifierTree,
              tree.args.map(_.toSemanticTree)
            )
          case tree: TypeApply =>
            s.TypeApplyTree(
              tree.fun.toSemanticQualifierTree,
              tree.toSemanticTypeArgs
            )
          case tree: Ident => tree.toSemanticId
          case tree: Select => tree.toSemanticId
          case _ => s.Tree.defaultInstance

      def toSemanticQualifierTree(using Context, SemanticSymbolBuilder): s.Tree = tree match
        case sel @ Select(qual, _) if sel.symbol.owner != qual.symbol =>
          s.SelectTree(qual.toSemanticId, Some(sel.toSemanticId))
        case fun => fun.toSemanticId

      def toSemanticId(using Context, SemanticSymbolBuilder) =
        s.IdTree(tree.symbol.symbolName)

      def toSemanticOriginal(using Context) =
        s.OriginalTree(range(tree.span, tree.source))

    extension (tree: TypeApply)
      def toSemanticTypeArgs(using Context, SemanticSymbolBuilder, TypeOps): List[s.Type] =
        tree.args.map(targ => targ.tpe.toSemanticType(targ.symbol)(using LinkMode.SymlinkChildren))
  end TreeOps


  private def isForSynthetic(tree: Tree): Boolean =
    funPart(tree) match
      case select: Select => spansOnlyQualifier(select) && isForName(select.name)
      case _ => false

  private def spansOnlyQualifier(select: Select): Boolean =
    select.span.toSynthetic == select.qualifier.span.toSynthetic

  private def isSyntheticName(select: Select): Boolean =
    spansOnlyQualifier(select) && (
      isForName(select.name) ||
      select.name == nme.apply ||
      select.name == nme.update ||
      select.name == nme.unapplySeq ||
      select.name == nme.unapply)

end SyntheticsExtractor
