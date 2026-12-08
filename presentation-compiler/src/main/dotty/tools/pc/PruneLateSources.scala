package dotty.tools.pc

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.untpd.*
import dotty.tools.dotc.core.Contexts.Context
import dotty.tools.dotc.core.Flags.{Inline, Macro}
import dotty.tools.dotc.core.NameOps.*
import dotty.tools.dotc.core.Symbols.defn

/** Removes method and field bodies from files loaded from the source path, before their symbols are entered.
 *
 *  A right-hand side is replaced by `???` if it cannot affect the signature: the definition has an
 *  explicit type, and is not abstract, inline, a macro or a constructor.
 */
object PruneLateSources:

  def apply(tree: Tree)(using Context): Tree = prune(tree)

  private def prune(tree: Tree)(using Context): Tree = tree match
    case pkg: PackageDef => cpy.PackageDef(pkg)(pkg.pid, pkg.stats.mapConserve(prune))
    case tdef @ TypeDef(_, impl: Template) => cpy.TypeDef(tdef)(rhs = pruneTemplate(impl))
    case mdef: ModuleDef => cpy.ModuleDef(mdef)(mdef.name, pruneTemplate(mdef.impl))
    case ext: ExtMethods => cpy.ExtMethods(ext)(ext.paramss, ext.methods.mapConserve(prune))
    case vdef: ValDef if prunable(vdef) => cpy.ValDef(vdef)(rhs = undefined(vdef.rhs))
    case ddef: DefDef if prunable(ddef) && !ddef.name.isConstructorName =>
      cpy.DefDef(ddef)(rhs = undefined(ddef.rhs))
    case _ => tree

  private def pruneTemplate(impl: Template)(using Context): Template =
    cpy.Template(impl)(body = impl.body.mapConserve(prune))

  private def undefined(rhs: Tree)(using Context): Tree =
    TypedSplice(tpd.ref(defn.Predef_undefined).withSpan(rhs.span)).withSpan(rhs.span)

  private def prunable(mdef: ValOrDefDef)(using Context): Boolean =
    !mdef.tpt.isEmpty && !mdef.rhs.isEmpty && !mdef.rhs.isInstanceOf[MacroTree]
      && !mdef.mods.isOneOf(Inline | Macro)
