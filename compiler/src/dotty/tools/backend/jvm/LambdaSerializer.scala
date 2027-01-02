package dotty.tools.backend.jvm

import java.lang.invoke.LambdaMetafactory.FLAG_SERIALIZABLE
import org.objectweb.asm.{Handle, Opcodes}
import org.objectweb.asm.tree.{ClassNode, InvokeDynamicInsnNode}

import scala.collection.mutable
import scala.jdk.CollectionConverters.{IterableHasAsScala, ListHasAsScala}

/*
* Add:
*
* private static Object $deserializeLambda$(SerializedLambda l) {
*   try return indy[scala.runtime.LambdaDeserialize.bootstrap, targetMethodGroup$0](l)
*   catch {
*     case i: IllegalArgumentException =>
*       try return indy[scala.runtime.LambdaDeserialize.bootstrap, targetMethodGroup$1](l)
*       catch {
*         case i: IllegalArgumentException =>
*           ...
*             return indy[scala.runtime.LambdaDeserialize.bootstrap, targetMethodGroup${NUM_GROUPS-1}](l)
*       }
*   }
* }
*
* We use invokedynamic here to enable caching within the deserializer without needing to
* host a static field in the enclosing class. This allows us to add this method to interfaces
* that define lambdas in default methods.
*
* SI-10232 we can't pass arbitrary number of method handles to the final varargs parameter of the bootstrap
* method due to a limitation in the JVM. Instead, we emit a separate invokedynamic bytecode for each group of target
* methods.
*/
object LambdaSerializer:
  /** Use if you already have a list of serialized lambdas, for efficiency. */
  def addLambdaDeserialize(classNode: ClassNode, jliLambdaDeserializeBootstrapHandle: => Handle, serializableLambdas: Iterable[Handle]): Unit = {
    if serializableLambdas.isEmpty then
      return

    val cw = classNode
    // Make sure to reference the ClassBTypes of all types that are used in the code generated
    // here (e.g. java/util/Map) are initialized. Initializing a ClassBType adds it to
    // `classBTypeFromInternalNameMap`. When writing the classfile, the asm ClassWriter computes
    // stack map frames and invokes the `getCommonSuperClass` method. This method expects all
    // ClassBTypes mentioned in the source code to exist in the map.
    val serializedLambdaObjDesc = s"(Ljava/lang/invoke/SerializedLambda;)L${ClassBType.javaLangObjectInternalName};"
    val mv = cw.visitMethod(Opcodes.ACC_PRIVATE + Opcodes.ACC_STATIC + Opcodes.ACC_SYNTHETIC, "$deserializeLambda$", serializedLambdaObjDesc, null, null)

    def emitLambdaDeserializeIndy(targetMethods: Seq[Handle]): Unit = {
      mv.visitVarInsn(Opcodes.ALOAD, 0)
      mv.visitInvokeDynamicInsn("lambdaDeserialize", serializedLambdaObjDesc, jliLambdaDeserializeBootstrapHandle, targetMethods*)
    }

    val targetMethodGroupLimit = 255 - 1 - 3 // JVM limit. See MAX_MH_ARITY in CallSite.java
    val groups = serializableLambdas.grouped(targetMethodGroupLimit).toArray
    val numGroups = groups.length

    import org.objectweb.asm.Label
    val initialLabels = Array.fill(numGroups - 1)(new Label())
    val terminalLabel = new Label

    def nextLabel(i: Int) = if (i == numGroups - 2) terminalLabel else initialLabels(i + 1)

    for ((label, i) <- initialLabels.iterator.zipWithIndex) {
      mv.visitTryCatchBlock(label, nextLabel(i), nextLabel(i), "java/lang/IllegalArgumentException")
    }
    for ((label, i) <- initialLabels.iterator.zipWithIndex) {
      mv.visitLabel(label)
      emitLambdaDeserializeIndy(groups(i).toIndexedSeq)
      mv.visitInsn(Opcodes.ARETURN)
    }
    mv.visitLabel(terminalLabel)
    emitLambdaDeserializeIndy(groups(numGroups - 1).toIndexedSeq)
    mv.visitInsn(Opcodes.ARETURN)
  }

  /** Use if you do not yet have a list of serialized lambdas. This method walks the entire class to collect them. */
  def addLambdaDeserialize(classNode: ClassNode, jliLambdaDeserializeBootstrapHandle: => Handle): Unit =
    addLambdaDeserialize(classNode, jliLambdaDeserializeBootstrapHandle, collectSerializableLambdas(classNode))

  private def collectSerializableLambdas(classNode: ClassNode): Iterable[Handle] = {
    val indyLambdaBodyMethods = mutable.LinkedHashSet.empty[Handle]
    for
      m <- classNode.methods.asScala
      insn <- m.instructions.asScala
    do
      insn match
        case indy: InvokeDynamicInsnNode if indy.bsm.getOwner == "java/lang/invoke/LambdaMetafactory" && indy.bsm.getName == "altMetafactory" =>
          val metafactoryFlags = indy.bsmArgs(3).asInstanceOf[Integer].toInt
          val isSerializable = (metafactoryFlags & FLAG_SERIALIZABLE) != 0
          if isSerializable then
            val implMethod = indy.bsmArgs(1).asInstanceOf[Handle]
            indyLambdaBodyMethods.add(implMethod)
        case _ =>
          ()
    indyLambdaBodyMethods
  }