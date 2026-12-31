/*
 * Scala (https://www.scala-lang.org)
 *
 * Copyright EPFL and Lightbend, Inc.
 *
 * Licensed under Apache License 2.0
 * (http://www.apache.org/licenses/LICENSE-2.0).
 *
 * See the NOTICE file distributed with this work for
 * additional information regarding copyright ownership.
 */

package dotty.tools
package repl

import dotty.tools.dotc.config.ScalaSettings
import nio.*

import java.net.{URL, URLConnection, URLStreamHandler}
import java.util.Collections
import FileContainerClassLoader.InterruptInstrumentation
import dotty.tools.nio.FileContainerClassLoader


object FileContainerClassLoader:
  enum InterruptInstrumentation(val stringValue: String):
    case Disabled extends InterruptInstrumentation("false")
    case Enabled extends InterruptInstrumentation("true")
    case Local extends InterruptInstrumentation("local")

    def is(value: InterruptInstrumentation): Boolean = this == value
    def isOneOf(others: InterruptInstrumentation*): Boolean = others.contains(this)

  object InterruptInstrumentation:
    def fromString(string: String): InterruptInstrumentation = string match {
      case "false" => Disabled
      case "true" => Enabled
      case "local" => Local
      case _ => throw new IllegalArgumentException(s"Invalid interrupt instrumentation value: $string")
    }

class FileContainerClassLoader(root: FileContainer, jarVersion: String, parent: ClassLoader, interruptInstrumentation: InterruptInstrumentation)
  extends nio.FileContainerClassLoader(root, jarVersion, parent):
  private val stopReplName = classOf[StopRepl].getName

  override protected def defineClass(name: String, bytes: Array[Byte]): Class[?] =
    if interruptInstrumentation.isOneOf(InterruptInstrumentation.Enabled, InterruptInstrumentation.Local) then defineClassInstrumented(name, bytes)
    else super.defineClass(name, bytes)

  private def defineClassInstrumented(name: String, originalBytes: Array[Byte]) = {
    val instrumentedBytes = ReplBytecodeInstrumentation.instrument(originalBytes)
    defineClass(name, instrumentedBytes, 0, instrumentedBytes.length)
  }

  private def ownStopRepl(name: String): Class[?] = getClassLoadingLock(name).synchronized:
    // Re-check under the lock: `loadClass` checks without it, so concurrent loads would
    // otherwise all reach `defineClass` and every one but the first would fail.
    val loaded = findLoadedClass(name)
    if loaded != null then loaded
    else
      // Load StopRepl bytecode from parent but ensure each classloader gets its own copy
      val classFileName = name.replace('.', '/') + ".class"
      val is = Option(getParent.getResourceAsStream(classFileName))
        // Can't get as resource, use the classloader that loaded this FileContainerClassLoader
        // class itself, which must have access to StopRepl
        .getOrElse(classOf[FileContainerClassLoader].getClassLoader.getResourceAsStream(classFileName))
      try
        val bytes = is.readAllBytes()
        defineClass(name, bytes, 0, bytes.length)
      finally is.close()

  // Child classloaders (e.g. in `scala.quoted.staging`) delegate through this overload.
  // Overriding only `loadClass(name)` would let them mix original and instrumented classes.
  override protected def loadClass(name: String, resolve: Boolean): Class[?] = getClassLoadingLock(name).synchronized:
    val loaded = findLoadedClass(name)
    if loaded != null then loaded
    else if interruptInstrumentation.isOneOf(InterruptInstrumentation.Disabled, InterruptInstrumentation.Local) then
      // `local` delegates what it does not instrument, so the flag would come from the
      // parent and be shared: cancelling one session would end the others.
      if interruptInstrumentation == InterruptInstrumentation.Local && name == stopReplName then
        ownStopRepl(name)
      else
        try findClass(name)
        catch case _: ClassNotFoundException => super.loadClass(name, resolve)
    else
      name match
        // Don't instrument JDK classes. These are often restricted to load from a single classloader
        // due to the JDK module system, and so instrumenting them and loading the modified copy of the class
        // results in runtime exceptions
        case s"java.$_" => super.loadClass(name, resolve)
        case s"javax.$_" => super.loadClass(name, resolve)
        case s"sun.$_" => super.loadClass(name, resolve)
        case s"jdk.$_" => super.loadClass(name, resolve)
        case s"org.xml.sax.$_" => super.loadClass(name, resolve) // XML SAX API (part of java.xml module)
        case s"org.w3c.dom.$_" => super.loadClass(name, resolve) // W3C DOM API (part of java.xml module)
        case s"com.sun.org.apache.$_" => super.loadClass(name, resolve) // Internal Xerces implementation
        // Don't instrument StopRepl, which would otherwise cause infinite recursion
        case `stopReplName` => ownStopRepl(name)
        case _ =>
          // Not in REPL output, try to load from parent and instrument it
          val resourceName = name.replace('.', '/') + ".class"
          getParent.getResourceAsStream(resourceName) match {
            case null => super.loadClass(name, resolve)
            case is =>
              try defineClassInstrumented(name, is.readAllBytes())
              finally is.close()
          }

end FileContainerClassLoader
