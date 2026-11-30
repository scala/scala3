package dotty.tools.dotc
package classpath

import java.lang.module.{ModuleDescriptor, ModuleFinder}
import java.lang.module.ModuleDescriptor.Requires.Modifier.TRANSITIVE

import scala.collection.mutable
import scala.jdk.CollectionConverters.*

import core.Contexts.*

object JavaModules:
  enum Lookup:
    case NotFound
    case NotReadable
    case Packages(pkgs: List[String])

  def exportedPackages(name: String)(using Context): Lookup =
    val finder = ModuleFinder.ofSystem.nn
    val root = finder.find(name).nn
    if !root.isPresent then Lookup.NotFound
    else if root.get.nn.descriptor.nn.exports.nn.asScala.forall(_.isQualified) then Lookup.NotReadable
    else
      val pkgs = mutable.HashSet.empty[String]
      val seen = mutable.HashSet.empty[String]

      def visit(descr: ModuleDescriptor): Unit =
        if seen.add(descr.name.nn) then
          for exp <- descr.exports.nn.asScala do
            if !exp.isQualified then pkgs += exp.source.nn
          for req <- descr.requires.nn.asScala do
            if req.modifiers.nn.contains(TRANSITIVE) then
              val dep = finder.find(req.name).nn
              if dep.isPresent then visit(dep.get.nn.descriptor.nn)

      visit(root.get.nn.descriptor.nn)
      // The running JDK may export packages that the `-release` target does not have
      val cp = ctx.platform.classPath
      Lookup.Packages(pkgs.toList.filter(cp.hasPackage).sorted)
end JavaModules
