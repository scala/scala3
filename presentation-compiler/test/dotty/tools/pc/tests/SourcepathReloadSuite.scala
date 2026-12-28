package dotty.tools.pc.tests

import java.io.File
import java.nio.file.Files
import java.nio.file.Path

import scala.language.unsafeNulls
import scala.meta.internal.jdk.CollectionConverters.*
import scala.meta.pc.SourcePathMode

import dotty.tools.pc.CachingDriver
import dotty.tools.pc.base.BasePCSuite
import dotty.tools.pc.base.TestResources

import org.junit.Test

class SourcepathReloadSuite extends BasePCSuite:
  private val dir: Path = Files.createDirectories(tmp.resolve("reloaded"))
  private def write(name: String, text: String): Path = Files.writeString(dir.resolve(name), text)

  private val sources: Seq[Path] = Seq(
    write(
      "Codec.scala",
      """|import model.{Channel, Peer, Update, User}
         |trait Codec[A]:
         |  def size(a: A): Int
         |  given peer: Codec[Peer] = p => p match
         |    case _: Update.Kind.User => 1
         |""".stripMargin
    ),
    write(
      "Update.scala",
      """|package model
         |sealed trait Update:
         |  def id: Long
         |object Update:
         |  final class User(val id: Long, val chat: Chat) extends Update
         |  final class Chat(val id: Long) extends Update
         |  sealed trait Kind
         |  object Kind:
         |    final class User extends Kind
         |sealed abstract class Peer
         |final class User(val id: Long) extends Peer
         |final class Channel(val id: Long) extends Peer
         |""".stripMargin
    ),
    write(
      "UserService.scala",
      """|import model.{Channel, Peer, Update, User}
         |  enum State:
         |    case User(u: model.User)
         |  sealed trait Reply
         |  object Reply:
         |    final class User(val u: model.User) extends Reply
         |  def reply(p: Peer): Reply = p match
         |    case u: User => Reply.User(u)
         |""".stripMargin
    )
  )

  // The buffer of Update.scala lacks some classes of the file, so using them loads the file from the source path too.
  @Test def `sealed-children-of-reloaded-file`: Unit =
    val classpath = TestResources.classpath.mkString(File.pathSeparator)
    val driver = CachingDriver(
      List("-Ylogical-package-loading", "-Ximport-suggestion-timeout", "0", "-classpath", classpath),
      () => sources.asJava,
      null,
      SourcePathMode.PRUNED
    )
    driver.run(
      dir.resolve("Update.scala").toUri,
      """|package model
      |sealed trait Update:
      |  def id: Long
      |object Update:
      |  final class User(val id: Long, val chat: Chat) extends Update
      |  final class Chat(val id: Long) extends Update
      |""".stripMargin
    )
    driver.run(
      dir.resolve("UserService.scala").toUri,
      """|import model.{Channel, Peer, Update, User}
      |final class UserService(codec: Codec[Update]):
      |  enum State:
      |    case User(u: model.User)
      |""".stripMargin
    )
    driver.run(
      dir.resolve("Codec.scala").toUri,
      """|import model.{Channel, Peer, Update, User}
      |  given update: Codec[Update] = u => u match
      |    case u: Update.User => u.chat.id.toInt
      |""".stripMargin
    )
