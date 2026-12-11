package dotty.tools.pc.base

import java.net.URI

import scala.language.unsafeNulls
import scala.meta.internal.jdk.CollectionConverters.*
import scala.meta.internal.metals.{CompilerOffsetParams, EmptyCancelToken}

import dotty.tools.pc.utils.{RangeReplace, TextEdits}

class BasePcRenameSuite extends BasePCSuite with RangeReplace:

  def check(
      methodBody: String,
      newName: String = "newName",
      filename: String = "A.scala",
      wrap: Boolean = true
  ): Unit =
    val original = if wrap then wrapped(methodBody) else methodBody
    val edit = original.replaceAll("(<<|>>)", "")
    val expected =
      original.replaceAll("@@", "").replaceAll("\\<\\<\\S*\\>\\>", newName)
    assertNoDiff(expected, renamed(edit, newName, filename))

  /** Checks that a rename at `@@` in `methodBody` turns the source into `expected`. */
  def checkEdit(methodBody: String, expected: String, newName: String): Unit =
    assertNoDiff(wrapped(expected), renamed(wrapped(methodBody), newName))

  private def wrapped(methodBody: String): String =
    s"""|object Main {
        |def method() = {
        |$methodBody
        |}
        |}
        |""".stripMargin

  private def renamed(edit: String, newName: String, filename: String = "A.scala"): String =
    val (code, offset) = params(edit)
    val renames = presentationCompiler
      .rename(
        CompilerOffsetParams(
          URI.create(s"file:/$filename"),
          code,
          offset,
          EmptyCancelToken
        ),
        newName
      )
      .get()
      .asScala
      .toList
    TextEdits.applyEdits(code, renames)

  def prepare(
      input: String,
      filename: String = "A.scala"
  ): Unit =
    val edit = input.replaceAll("(<<|>>)", "")
    val expected =
      input.replaceAll("@@", "")
    val base = input.replaceAll("(<<|>>|@@)", "")
    val (code, offset) = params(edit)
    val range = presentationCompiler
      .prepareRename(
        CompilerOffsetParams(
          URI.create(s"file:/$filename"),
          code,
          offset,
          EmptyCancelToken
        )
      )
      .get()

    val obtained =
      if !range.isPresent() then base else replaceInRange(base, range.get())

    assertNoDiff(expected, obtained)
