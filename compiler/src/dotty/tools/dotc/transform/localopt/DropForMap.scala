package dotty.tools.dotc
package transform.localopt

import dotty.tools.dotc.ast.desugar.{TrailingForMap, TuplingMigrationForMap}
import dotty.tools.dotc.ast.tpd.*
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.Decorators.*
import dotty.tools.dotc.core.Flags.*
import dotty.tools.dotc.core.StdNames.*
import dotty.tools.dotc.core.Symbols.*
import dotty.tools.dotc.core.Types.*
import dotty.tools.dotc.transform.MegaPhase.MiniPhase

/** Drop unused trailing map calls in for comprehensions.
 *
 *  We can drop the map call if:
 *  - it won't change the type of the expression, and
 *  - the function is an identity function or a const function to unit.
 *
 *  The latter condition is checked in `Desugar.scala#makeFor`
 */
class DropForMap extends MiniPhase:

  override def phaseName: String = DropForMap.name

  override def description: String = DropForMap.description

  import DropForMap.{Unmapped, withoutMap}

  /** r.map(x => x)(using y) --> r
   *       ^ TrailingForMap
   */
  override def transformApply(tree: Apply)(using Context): Tree =
    tree.removeAttachment(TuplingMigrationForMap).foreach: _ =>
      def stripApplies(tree: Tree): Tree = tree match
        case Apply(fun, _)     => stripApplies(fun)
        case TypeApply(fun, _) => stripApplies(fun)
        case tree => tree
      stripApplies(tree) match
      case Select(coll, _) =>
        val m = coll.tpe.nonPrivateMember(nme.map)
        if m.isOverloaded then
          val alts = m.alternatives
          val head = alts.head.info.finalResultType
          if !alts.tail.forall(_.info.finalResultType =:= head) then
            val msg = em"For comprehension with multiple val assignments may change result type in 3.8"
            report.warning(msg, tree.srcPos)
      case _ =>
    tree match
    case Unmapped(f) => withoutMap(f, tree).orElse(f) // drop the map call
    case tree => tree

  /** If the map was inlined, fetch the binding for the receiver,
   *  then find the tree in the expansion that refers to the binding.
   *  That is the expansion of the result Inlined node.
   */
  override def transformInlined(tree: Inlined)(using Context): Tree = tree match
    case Inlined(call, bindings, expansion) if call.hasAttachment(TrailingForMap) =>
      val expansion1 =
        call match
        case Unmapped(f) =>
          withoutMap(f, expansion).orElse:
            bindings.collectFirst:
              case vd: ValDef if f.sameTree(vd.rhs) =>
                expansion.find:
                  case Inlined(Thicket(Nil), Nil, id @ Ident(vd.name)) => id.symbol eq vd.symbol
                  case _ => false
                .getOrElse(expansion)
            .getOrElse(expansion)
        case _ => expansion
      if expansion1 ne expansion then
        cpy.Inlined(tree)(call, bindings, expansion1)
      else tree
    case tree => tree

object DropForMap:
  val name: String = "dropForMap"
  val description: String = "drop unused trailing map calls in for comprehensions"

  /** If the tree represents the trailing or terminal `map` of a for comprehension,
   *  extracts a fun from a possibly nested Apply with lambda and arbitrary implicit args.
   *  Specifically, an application `r.map(x => x)` yields r.
   *  If the receiver r was adapted, it is unwrapped.
   *  If `map` is an extension method, the nominal receiver is `args.head`.
   */
  private object Unmapped:
    private def loop(tree: Tree)(using Context): Option[Tree] = tree match
      case Apply(fun, args @ Lambda(_ :: Nil, _) :: Nil) =>
        tree.removeAttachment(TrailingForMap) match
        case Some(_) =>
          fun match
          case MapCall(f, sym, args) => Some(if sym.is(Extension) then args.head else f)
          case _ => None
        case _ => None
      case Apply(fun, _) =>
        fun.tpe match
        case mt: MethodType if mt.isImplicitMethod => loop(fun)
        case _ => None
      case TypeApply(fun, _) => loop(fun)
      case _ => None
    end loop
    def unapply(tree: Apply)(using Context): Option[Tree] =
      tree.tpe match
      case _: MethodOrPoly => None
      case _ => loop(tree)

  /** The tree that replaces a `map` call whose qualifier is `f` and whose result is `default`:
   *  `EmptyTree` if `f` has the type of `default`, so that the caller drops the call itself;
   *  else `f` without its implicit conversion if that has the type; else `default`
   */
  private def withoutMap(f: Tree, default: Tree)(using Context): Tree =
    val tpe = default.tpe
    if f.tpe.widen =:= tpe then EmptyTree
    else
      val r = getImplicitConverted(f)
      if r.tpe =:= tpe then r else default

  private object Lambda:
    def unapply(tree: Tree)(using Context): Option[(List[ValDef], Tree)] = tree match
      case Block(List(defdef: DefDef), Closure(Nil, ref, _))
      if ref.symbol == defdef.symbol && !defdef.paramss.exists(_.forall(_.isType)) =>
        Some((defdef.termParamss.flatten, defdef.rhs))
      case _ => None

  private object MapCall:
    def unapply(tree: Tree)(using Context): Option[(Tree, Symbol, List[Tree])] =
      def loop(tree: Tree, args: List[Tree]): Option[(Tree, Symbol, List[Tree])] =
        tree match
        case Ident(nme.map) if tree.symbol.is(Extension) => Some((EmptyTree, tree.symbol, args))
        case Select(f, nme.map) => Some((f, tree.symbol, args))
        case Apply(fn, args) => loop(fn, args)
        case TypeApply(fn, _) => loop(fn, args)
        case _ => None
      loop(tree, Nil)
