package dotty.tools.dotc.semanticdb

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

    val forSynthetic = tree match // hide the member calls of a `for` that `claimFor` rejected
      case tree: Apply if isForSynthetic(tree) => true
      case tree: TypeApply if isForSynthetic(tree) => true
      case _ => false

    if visited.contains(tree) || forSynthetic then None
    else
      tree match
        case tree: TypeApply
          if tree.span.isSynthetic &&
            tree.args.forall(arg => !arg.symbol.isDefinedInSource) &&
            !tree.span.isZeroExtent &&
            (tree.fun match {
              // for `Bar[Int]` of `class Foo extends Bar[Int]`
              // we'll have `TypeTree(Select(New(AppliedTypeTree(...))), List(Int))`
              // in this case, don't register `*[Int]` to synthetics as we already have `[Int]` in source.
              case Select(New(AppliedTypeTree(_, _)), _) => false

              // for `new SomeJavaClass[Int]()`
              // there will be a synthesized default getter
              // in addition to the source derived one.
              case Select(_, name) if name.is(NameKinds.DefaultGetterName) => false
              case Select(fun, _) if fun.symbol.name.isDynamic => false
              case _ => true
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

  /** The tree of a `for`'s synthetic, rendered at the end of the file; it converts types and claims no tree */
  private class Deferred(val tree: (Context, SemanticSymbolBuilder, TypeOps) ?=> s.Tree)

  private val forRoots = collection.mutable.ListBuffer.empty[(Tree, Deferred)]

  private type Claimed = collection.mutable.ListBuffer[Tree]

  /** If `tree` is the outermost tree of a `for` whose shape `forSynthetics` knows, claim every call and tuple of its
   *  desugaring, so that none of them gets a synthetic of its own.
   */
  def claimFor(tree: Tree)(using Context): Unit =
    val path = tree match
      case tree: Apply =>
        val app = forApp(tree)
        if !app.isEmpty && isWritten(tree) then tree :: app :: Nil else Nil
      // a `for` that starts with value definitions
      case tree: Block if tree.span.isSourceDerived => desugaredPath(tree.expr)
      case _ => Nil
    if path.nonEmpty && !visited.contains(tree) then
      given claimed: Claimed = collection.mutable.ListBuffer.empty
      pathTree(path).foreach { deferred =>
        visited ++= claimed
        forRoots += tree -> deferred
      }

  /** One synthetic per `for` that `claimFor` took: its desugaring, with each written expression as an original */
  def forSynthetics(using Context, SemanticSymbolBuilder, TypeOps): Iterator[s.Synthetic] =
    forRoots.iterator.map((root, deferred) => s.Synthetic(range(root.span, root.source), deferred.tree))

  @tailrec private def claimChain(t: Tree)(using claimed: Claimed): Unit = t match
    case t: GenericApply =>
      claimed += t
      claimChain(t.fun)
    case _ =>

  /** If `c` is a call that a `for` desugars into, the node of its chain that applies the method to its qualifier:
   *  the method's `Select`, or the `Apply` that passes the qualifier of an extension method. Otherwise `EmptyTree`.
   */
  private def forApp(c: Tree)(using Context): Tree = c match
    case c: GenericApply =>
      funPart(c) match
        case ref: RefTree if isForName(ref.name) =>
          val app =
            if ref.symbol.is(ExtensionMethod) then innermostApply(c, EmptyTree)
            else ref match
              case ref: Select => ref
              case _ => EmptyTree
          val qual = qualifierOf(app)
          // a `for` builds `app` without a span: the desugaring builds a `Select`, the typer an extension's `Apply`
          if app.span.isSynthetic && qual.span.exists && !qual.span.isZeroExtent
            && ref.span.exists && ref.span.start <= qual.span.start
          then app
          else EmptyTree
        case _ => EmptyTree
    case _ => EmptyTree

  private def isForName(name: Name): Boolean =
    name == nme.map || name == nme.flatMap || name == nme.withFilter || name == nme.foreach

  private def qualifierOf(app: Tree): Tree = app match
    case app: Select => app.qualifier
    case Apply(_, qual :: Nil) => qual
    case _ => EmptyTree

  /** The innermost `Apply` of the chain of `t` above the node `stop`, or `EmptyTree` */
  @tailrec private def innermostApply(t: Tree, stop: Tree, found: Tree = EmptyTree): Tree =
    if t eq stop then found
    else t match
      case t: Apply => innermostApply(t.fun, stop, t)
      case t: TypeApply => innermostApply(t.fun, stop, found)
      case _ => found

  // only the outermost tree of a `for` has a source-derived span; the desugaring and the typer build the rest
  private def isWritten(c: Tree): Boolean = c match
    case c: GenericApply => c.span.isSourceDerived || isWritten(c.fun)
    case _ => false

  /** The trees from `t` to the next call of the desugaring around `t`, outermost first, then the `forApp` of that
   *  call; `Nil` if `t` contains no such call.
   */
  private def desugaredPath(t: Tree)(using Context): List[Tree] =
    val app = forApp(t)
    if !app.isEmpty then
      if isWritten(t) then Nil else t :: app :: Nil
    else t match
      case _: ValOrDefDef => Nil
      case _ if t.span.isSourceDerived => Nil
      case _ =>
        val rest = pathSearch.foldOver(Nil, t)
        if rest.isEmpty then Nil else t :: rest

  private object pathSearch extends TreeAccumulator[List[Tree]]:
    def apply(found: List[Tree], t: Tree)(using Context): List[Tree] =
      if found.isEmpty then desugaredPath(t) else found

  /** The body of a closure of the desugaring; for a generator with a pattern, the body of its only case */
  private def forBody(meth: DefDef)(using Context): Tree = meth.rhs match
    case rhs @ Match(_, CaseDef(_, _, body) :: _) if rhs.span.isSynthetic => body
    case rhs => rhs

  // `makePatFilter` builds a match of two cases; the match of a generator has one
  private def isPatternCheck(meth: DefDef)(using Context): Boolean = meth.rhs match
    case rhs @ Match(_, _ :: _ :: Nil) => rhs.span.isSynthetic
    case _ => false

  /** The tree of the call `c` of the desugaring, whose `forApp` is `app` */
  private def callTree(c: Tree, app: Tree)(using Context, Claimed): Option[Deferred] =
    val closureApp = innermostApply(c, app)
    closureApp match
      case Apply(_, closureDef(meth) :: Nil) if funPart(c).symbol.exists =>
        claimChain(c)
        exprTree(qualifierOf(app)).flatMap { qual =>
          // the compiler's check of a generator's pattern does not appear
          val isCheck = isPatternCheck(meth)
          def loop(t: Tree): Option[Deferred] = t match
            case t: Select if t eq app => Some(Deferred(s.SelectTree(qual.tree, Some(t.toSemanticId))))
            case t: Apply if t eq app => loop(t.fun).map(fun => Deferred(s.ApplyTree(fun.tree, List(qual.tree))))
            case t: TypeApply => loop(t.fun).map(fun => Deferred(s.TypeApplyTree(fun.tree, t.toSemanticTypeArgs)))
            case t: Apply if t eq closureApp =>
              if isCheck then loop(t.fun)
              else
                for fun <- loop(t.fun); body <- exprTree(forBody(meth))
                yield Deferred(
                  s.ApplyTree(fun.tree, List(s.FunctionTree(meth.paramss.flatten.map(_.toSemanticId), body.tree)))
                )
            case t: Apply if t.fun.tpe.widen.isImplicitMethod => loop(t.fun).map { fun =>
              Deferred(s.ApplyTree(fun.tree, t.args.map(_.toSemanticTree), SymbolInformation.Property.GIVEN.value))
            }
            case _: Apply => None
            case t => Some(Deferred(t.toSemanticQualifierTree))
          val call = loop(c)
          if call.isEmpty then None else if isCheck then Some(qual) else call
        }
      case _ => None

  /** The tree of a qualifier or a closure body of the desugaring */
  private def exprTree(t: Tree)(using Context, Claimed): Option[Deferred] = t match
    // the tuple of the value definitions before a guard; quote the definitions
    case Block(stat :: _, expr) if expr.hasAttachment(desugar.ForArtifact) =>
      claimChain(expr)
      Option.when(stat.span.exists && t.span.exists)(
        Deferred(s.OriginalTree(range(Span(stat.span.start, t.span.end), t.source)))
      )
    case _ =>
      val path = desugaredPath(t)
      if path.nonEmpty then pathTree(path)
      else Option.when(t.span.exists)(Deferred(t.toSemanticOriginal))

  /** The call at the end of `path`, inside each view of `path` */
  private def pathTree(path: List[Tree])(using Context, Claimed): Option[Deferred] = path match
    case c :: app :: Nil => callTree(c, app)
    case (t: Apply) :: (rest @ next :: _) =>
      claimChain(t)
      pathTree(rest).map { inner =>
        if next eq t.fun then
          Deferred(s.ApplyTree(inner.tree, t.args.map(_.toSemanticTree), SymbolInformation.Property.GIVEN.value))
        else Deferred(s.ApplyTree(t.fun.toSemanticTree, List(inner.tree)))
      }
    case _ :: rest => pathTree(rest)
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
    def isForComprehensionSyntheticName(select: Select): Boolean =
      select.span.toSynthetic == select.qualifier.span.toSynthetic && isForName(select.name)
    tree match
      case Apply(fun, _) => isForSynthetic(fun)
      case TypeApply(fun, _) => isForSynthetic(fun)
      case select: Select => isForComprehensionSyntheticName(select)
      case _ => false

  private def isSyntheticName(select: Select): Boolean =
    select.span.toSynthetic == select.qualifier.span.toSynthetic && (
      select.name == nme.apply ||
      select.name == nme.update ||
      select.name == nme.foreach ||
      select.name == nme.withFilter ||
      select.name == nme.flatMap ||
      select.name == nme.map ||
      select.name == nme.unapplySeq ||
      select.name == nme.unapply)

end SyntheticsExtractor
