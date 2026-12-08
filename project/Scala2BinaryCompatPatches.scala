package dotty.tools.sbtplugin

import org.objectweb.asm.*
import org.objectweb.asm.tree.*

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/** Bytecode patches applied to the compiled Scala 3 standard library, keeping members that Scala 2 code compiled
 *  with the inliner (`-opt-inline-from`) refers to, but that cannot be emitted from source with the Scala 2 shape.
 *
 *  Each patch checks the shape of the class it patches and fails the build if it does not match,
 *  so that a change in the library sources cannot silently drop the shim.
 *  Covered by the `sbt-test/scala2-compat/i24998` scripted test.
 */
object Scala2BinaryCompatPatches {

  /** Applies all patches to the classfiles in `classDir`, returning the files that were modified.
   *  Patching is idempotent. Directories without the patched classfiles (Scala.js) are skipped.
   */
  def apply(classDir: Path): Seq[Path] =
    Seq(
      patch(classDir, "scala/collection/Iterator$.class")(publicIteratorEmpty),
      patch(classDir, "scala/math/Ordering$$anon$1.class")(orderingOnConstructor),
    ).flatten

  private def patch(classDir: Path, relPath: String)(transform: (String, ClassNode) => Boolean): Option[Path] = {
    val file = classDir.resolve(relPath)
    if (!Files.exists(file)) None
    else {
      val reader = new ClassReader(Files.readAllBytes(file))
      val node = new ClassNode()
      reader.accept(node, 0)
      if (!transform(relPath, node)) None
      else {
        val writer = new ClassWriter(0)
        node.accept(writer)
        Files.write(file, writer.toByteArray)
        Some(file)
      }
    }
  }

  private def fail(relPath: String, msg: String): Nothing =
    sys.error(s"Cannot apply the Scala 2 binary compatibility patch to $relPath: $msg")

  /** Scala 2 code that inlined `Iterator.empty` reads the static field `scala$collection$Iterator$$_empty` of
   *  `Iterator$` directly. Scala 3 emits the field declared with that name in `object Iterator` as private
   *  (with a public accessor), so make it public.
   */
  private def publicIteratorEmpty(relPath: String, node: ClassNode): Boolean = {
    val name = "scala$collection$Iterator$$_empty"
    val field = node.fields.asScala.find(_.name == name).getOrElse(fail(relPath, s"field $name not found"))
    if (field.desc != "Lscala/collection/Iterator;" || (field.access & Opcodes.ACC_STATIC) == 0)
      fail(relPath, s"unexpected shape of field $name: ${field.desc}, access ${field.access}")
    if ((field.access & Opcodes.ACC_PUBLIC) != 0) false
    else {
      field.access = (field.access & ~(Opcodes.ACC_PRIVATE | Opcodes.ACC_PROTECTED)) | Opcodes.ACC_PUBLIC
      true
    }
  }

  /** `Ordering$$anon$1` is the anonymous class of `Ordering.on`. Scala 2 code that inlined `on` calls its
   *  constructor `(Ordering $outer, Function1 f)`, while Scala 3 emits `(Function1 f, Ordering $outer)`.
   *  Add a constructor with the Scala 2 signature, delegating to the Scala 3 one.
   */
  private def orderingOnConstructor(relPath: String, node: ClassNode): Boolean = {
    val scala3Desc = "(Lscala/Function1;Lscala/math/Ordering;)V"
    val scala2Desc = "(Lscala/math/Ordering;Lscala/Function1;)V"
    def hasField(name: String, desc: String) = node.fields.asScala.exists(f => f.name == name && f.desc == desc)
    val ctors = node.methods.asScala.filter(_.name == "<init>").map(_.desc).toSet
    val expectedShape =
      node.interfaces.contains("scala/math/Ordering") &&
      hasField("f$1", "Lscala/Function1;") &&
      hasField("$outer", "Lscala/math/Ordering;") &&
      ctors.contains(scala3Desc) &&
      ctors.subsetOf(Set(scala3Desc, scala2Desc))
    if (!expectedShape)
      fail(relPath,
        s"it is no longer the anonymous class of `Ordering.on` with the expected shape " +
        s"(interfaces: ${node.interfaces.asScala.mkString(", ")}; constructors: ${ctors.mkString(", ")}; " +
        s"fields: ${node.fields.asScala.map(f => s"${f.name}: ${f.desc}").mkString(", ")}). " +
        "Update this patch to keep the Scala 2 constructor of the anonymous class of `Ordering.on`.")
    if (ctors.contains(scala2Desc)) false
    else {
      val ctor = new MethodNode(Opcodes.ACC_PUBLIC, "<init>", scala2Desc, null, null)
      ctor.visitCode()
      ctor.visitVarInsn(Opcodes.ALOAD, 0)
      ctor.visitVarInsn(Opcodes.ALOAD, 2)
      ctor.visitVarInsn(Opcodes.ALOAD, 1)
      ctor.visitMethodInsn(Opcodes.INVOKESPECIAL, node.name, "<init>", scala3Desc, false)
      ctor.visitInsn(Opcodes.RETURN)
      ctor.visitMaxs(3, 3)
      ctor.visitEnd()
      node.methods.add(ctor)
      true
    }
  }
}
