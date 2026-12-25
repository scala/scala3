package dotty.tools
package dotc
package transform

import ast.Trees.*, ast.tpd, core.*
import Contexts.*, Types.*, Decorators.*, Symbols.*, DenotTransformers.*
import SymDenotations.*, Scopes.*, StdNames.*, NameOps.*, Names.*
import MegaPhase.MiniPhase
import inlines.Inliner.isElideableExpr

/** Specializes Tuples by replacing tuple construction and selection trees.
 *
 * Specifically:
 * 1. Replaces `(1, 1)` (which is `Tuple2.apply[Int, Int](1, 1)`) and
 *    `new Tuple2[Int, Int](1, 1)` with `new Tuple2$mcII$sp(1, 1)`.
 * 2. Replaces `(_: Tuple2[Int, Int])._1` with `(_: Tuple2[Int, Int])._1$mcI$sp`
 */
class SpecializeTuples extends MiniPhase:
  import tpd.*

  override def phaseName: String                 = SpecializeTuples.name
  override def description: String               = SpecializeTuples.description

  override def transformApply(tree: Apply)(using Context): Tree = tree match
    case Apply(TypeApply(fun: NameTree, targs), args) if fun.symbol.exists =>
      def transform(target: Symbol): Tree =
        val targs1 = targs.map(_.tpe)
        if defn.isSpecializableTuple(target, targs1) then
          fun match
            case Select(qual, _) if !isElideableExpr(qual) => tree
            case _ =>
              cpy.Apply(tree)(Select(New(defn.SpecializedTuple(target, targs1).typeRef), nme.CONSTRUCTOR), args)
                .withType(tree.tpe)
        else tree
      val sym = fun.symbol
      sym.name match
        case nme.apply => transform(sym.owner.companionClass)
        case nme.CONSTRUCTOR => transform(sym.owner)
        case _ => tree
    case _ => tree
  end transformApply

  override def transformSelect(tree: Select)(using Context): Tree = tree match
    case Select(qual, name @ (nme._1 | nme._2)) =>
      qual.tpe.widenDealias match
        case AppliedType(tycon, args) if defn.isSpecializableTuple(tycon.classSymbol, args) =>
          val argIdx = if name == nme._1 then 0 else 1
          // Keep the specialized accessor for performance, then adapt back to the original expected type.
          Select(qual, name.specializedName(args(argIdx) :: Nil)).ensureConforms(tree.tpe)
        case _ =>
          tree
    case _ => tree
end SpecializeTuples

object SpecializeTuples:
  val name: String = "specializeTuples"
  val description: String = "replaces tuple construction and selection trees"
