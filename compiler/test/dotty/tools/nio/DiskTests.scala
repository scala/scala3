package dotty.tools.nio

import org.junit.*
import org.junit.Assert.*
import dotty.tools.nio.*

import java.nio.charset.StandardCharsets
import scala.io.Codec

class DiskTests:
  private var path: String = ""

  @Before
  def setup(): Unit =
    path = java.nio.file.Files.createTempDirectory("io-tests").toAbsolutePath.toString

  @After
  def teardown(): Unit =
    FileContainer.getOnDisk(path).foreach(_.deleteRecursively())

  private def assertExistsAndDelete(first: String, more: String*): Unit =
    val javaNioPath = java.nio.file.Path.of(first, more*)
    assertTrue(java.nio.file.Files.exists(javaNioPath))
    java.nio.file.Files.delete(javaNioPath)

  private def assertDoesNotExist(first: String, more: String*): Unit =
    assertFalse(java.nio.file.Files.exists(java.nio.file.Path.of(first, more*)))

  private def touch(first: String, more: String*): Unit =
    java.nio.file.Files.createFile(java.nio.file.Path.of(first, more*))

  private def touchDir(first: String, more: String*): Unit =
    java.nio.file.Files.createDirectory(java.nio.file.Path.of(first, more*))

  private def touchLinkInPath(link: String, target: String) =
    java.nio.file.Files.createSymbolicLink(java.nio.file.Path.of(path, link), java.nio.file.Path.of(path, target))

  private def write(contents: Array[Byte], first: String, more: String*): Unit =
    java.nio.file.Files.write(java.nio.file.Path.of(first, more*), contents)

  @Test
  def `FileContainer.getOnDisk finds an existing directory`(): Unit =
    val existing = FileContainer.getOnDisk(path)
    assertTrue(existing.nonEmpty)
    assertEquals(path, existing.get.path)

  @Test
  def `FileContainer.getOnDisk does not find a file`(): Unit =
    touch(path, "f")
    val wrong = FileContainer.getOnDisk(path + FileSystemEntry.separator + "f")
    assertTrue(wrong.isEmpty)

  @Test
  def `FileContainer.getOnDisk does not find a missing directory`(): Unit =
    val missing = FileContainer.getOnDisk(path + "-doesnotexist")
    assertTrue(missing.isEmpty)

  @Test
  def `FileContainer.getOrCreateOnDisk creates a missing directory`(): Unit =
    val newPath = path + "-doesnotexist"
    val missing = FileContainer.getOrCreateOnDisk(newPath)
    assertEquals(missing.path, newPath)
    assertExistsAndDelete(newPath)

  @Test
  def `FileContainer.getOrCreateOnDisk fails on a file`(): Unit =
    touch(path, "f")
    assertThrows(classOf[IllegalArgumentException], () => FileContainer.getOrCreateOnDisk(path + FileSystemEntry.separator + "f"))

  @Test
  def `FileContainer.createTemporaryOnDisk creates a directory`(): Unit =
    val dir = FileContainer.createTemporaryOnDisk("test-name")
    assertTrue(dir.name.contains("test-name"))
    assertExistsAndDelete(dir.path)

  @Test
  def `File.getOnDisk finds an existing file`(): Unit =
    touch(path, "a")
    val existing = File.getOnDisk(path + FileSystemEntry.separator + "a")
    assertTrue(existing.nonEmpty)
    assertEquals(path + FileSystemEntry.separator + "a", existing.get.path)

  @Test
  def `File.getOnDisk normalizes the path`(): Unit =
    touch(path, "a")
    val existing = File.getOnDisk(List(path, ".", "other", "..", "a").mkString(FileSystemEntry.separator.toString))
    assertTrue(existing.nonEmpty)
    assertEquals(path + FileSystemEntry.separator + "a", existing.get.path)

  @Test
  def `File.getOnDisk finds a symlinked file but overwrites the link itself when writing`(): Unit =
    touch(path, "target")
    touchLinkInPath("link", "target")
    val existing = File.getOnDisk(path + FileSystemEntry.separator + "link")
    assertTrue(existing.nonEmpty)
    assertEquals(path + FileSystemEntry.separator + "link", existing.get.path)
    existing.get.writeText("Hello!", Codec.UTF8)
    assertExistsAndDelete(path, "target")
    val second = File.getOnDisk(path + FileSystemEntry.separator + "link")
    assertTrue(second.nonEmpty)
    assertEquals("Hello!", second.get.readText(Codec.UTF8))
    assertExistsAndDelete(path, "link") // no longer a link now!

  @Test
  def `File.getOnDisk does not find a missing file`(): Unit =
    val missing = File.getOnDisk(path + FileSystemEntry.separator + "doesnotexist")
    assertTrue(missing.isEmpty)

  @Test
  def `File.getOnDisk does not find a directory`(): Unit =
    val missing = File.getOnDisk(path)
    assertTrue(missing.isEmpty)

  @Test
  def `File.getOnDisk does not find a directory with a file-like name`(): Unit =
    val container = FileContainer.getOnDisk(path).get
    container.getOrCreateContainer("test.jar")
    val missing = container.getFile("test.jar")
    assertTrue(missing.isEmpty)

  @Test
  def `File.getOrCreateOnDisk creates a missing file`(): Unit =
    val existing = File.getOrCreateOnDisk(path + FileSystemEntry.separator + "a")
    assertEquals(existing.path, path + FileSystemEntry.separator + "a")
    assertExistsAndDelete(existing.path)

  @Test
  def `File.getOrCreateOnDisk fails on a directory`(): Unit =
    assertThrows(classOf[IllegalArgumentException], () => File.getOrCreateOnDisk(path))

  @Test
  def `DiskDirectory finds direct file entries`(): Unit =
    touch(path, "a")
    touch(path, "b.txt")
    val dir = FileContainer.getOnDisk(path).get

    val entries = dir.entries.toList
    assertEquals(2, entries.length)
    assertTrue(entries.exists(e => e.name == "a" && e.parent == dir))
    assertTrue(entries.exists(e => e.name == "b.txt" && e.parent == dir))

    assertTrue(dir.getFile("a").nonEmpty)
    assertTrue(dir.getContainer("a").isEmpty)
    assertTrue(dir.getFile("b").isEmpty)
    assertTrue(dir.getFile("b.txt").nonEmpty)
    assertTrue(dir.getFile("b.other").isEmpty)

  @Test
  def `DiskDirectory finds directory entries and indirect file entries`(): Unit =
    touchDir(path, "a")
    touch(path, "a", "x.scala")
    val dir = FileContainer.getOnDisk(path).get

    val entries = dir.entries.toList
    assertEquals(1, entries.length)
    assertTrue(entries.exists(_.name == "a"))

    val recursiveEntries = dir.recursiveEntries.toList
    assertEquals(2, recursiveEntries.length)
    assertTrue(recursiveEntries.filter(_.isInstanceOf[FileContainer]).exists(_.name == "a"))
    assertTrue(recursiveEntries.collect {
      case f: File if f.name == "x.scala" && f.nameWithoutExtension == "x" && f.extension.isScala => f
    }.nonEmpty)

    assertTrue(dir.getFile("a").isEmpty)
    assertTrue(dir.getContainer("a").nonEmpty)
    assertTrue(dir.getFile("a/x", "scala", separator = '/').nonEmpty)
    assertTrue(dir.getFile("a:x.scala", separator = ':').nonEmpty)
    assertTrue(dir.getFile("a:x", separator = ':').isEmpty)

  @Test
  def `DiskDirectory fails to find an absolute path in a relative lookup`(): Unit =
    val dir = FileContainer.getOnDisk(path).get
    // should not crash
    val opt = dir.getFile("/absolute/path")
    assertTrue(opt.isEmpty)
    val opt2 = dir.getContainer("/absolute/path")
    assertTrue(opt2.isEmpty)

  @Test
  def `DiskDirectory.getOrCreateFile can create a file`(): Unit =
    val container = FileContainer.getOnDisk(path).get
    container.getOrCreateFile("a", "txt")
    assertExistsAndDelete(path, "a.txt")

  @Test
  def `DiskDirectory.getOrCreateFile can create a nested file`(): Unit =
    val container = FileContainer.getOnDisk(path).get
    container.getOrCreateFile("a.b.c", "txt", separator = '.')
    assertExistsAndDelete(path, "a", "b", "c.txt")
    container.getOrCreateFile("x/y", separator = '/')
    assertExistsAndDelete(path, "x", "y")

  @Test
  def `DiskDirectory.getOrCreateContainer can create a directory`(): Unit =
    val container = FileContainer.getOnDisk(path).get
    container.getOrCreateContainer("a")
    assertExistsAndDelete(path, "a")

  @Test
  def `DiskDirectory.getOrCreateContainer can create a nested directory`(): Unit =
    val container = FileContainer.getOnDisk(path).get
    container.getOrCreateContainer("a.b.c", separator = '.')
    assertExistsAndDelete(path, "a", "b", "c")
    container.getOrCreateContainer("x/y", separator = '/')
    assertExistsAndDelete(path, "x", "y")

  @Test
  def `DiskDirectory can be deleted when empty`(): Unit =
    FileContainer.getOnDisk(path).get.deleteRecursively()
    assertDoesNotExist(path)

  @Test
  def `DiskDirectory can be deleted when nonempty`(): Unit =
    touchDir(path, "a")
    touch(path, "a", "x.txt")
    FileContainer.getOnDisk(path).get.deleteRecursively()
    assertDoesNotExist(path)

  @Test
  def `DiskFile can be deleted`(): Unit =
    touch(path, "a")
    FileContainer.getOnDisk(path).get.getFile("a").get.delete()
    assertDoesNotExist(path, "a")

  @Test
  def `DiskFile's contents are accurate`(): Unit =
    touch(path, "a")
    touch(path, "b")
    write(Array(1, 2, 3), path, "a")
    write(("hello" + System.lineSeparator() + "world").getBytes(StandardCharsets.UTF_8), path, "b")
    assertArrayEquals(Array[Byte](1, 2, 3), FileContainer.getOnDisk(path).get.getFile("a").get.readBytes())
    assertEquals("hello" + System.lineSeparator() + "world", FileContainer.getOnDisk(path).get.getFile("b").get.readText(Codec.UTF8))
    assertEquals(List("hello", "world"), FileContainer.getOnDisk(path).get.getFile("b").get.readLines(Codec.UTF8).toList)

  @Test
  def `DiskFile can be read after being written`(): Unit =
    val container = FileContainer.getOnDisk(path).get
    val a = container.getOrCreateFile("a")
    val b = container.getOrCreateFile("b")
    val c = container.getOrCreateFile("c")

    a.writeBytes(Array(1, 2))
    a.writeBytes(Array(3), append = true)
    assertArrayEquals(Array[Byte](1, 2, 3), a.readBytes())

    b.writeText("hell", Codec.UTF8)
    b.writeLines(List("o", "world"), Codec.UTF8, append = true)
    assertEquals(List("hello", "world"), b.readLines(Codec.UTF8).toList)

    b.copyTo(c)
    assertEquals(List("hello", "world"), c.readLines(Codec.UTF8).toList)

    // OK to copy a file to itself
    b.copyTo(b)
    assertEquals(List("hello", "world"), b.readLines(Codec.UTF8).toList)

  @Test
  def `pathRelativeTo works`(): Unit =
    val container = FileContainer.getOnDisk(path).get
    val file = container.getOrCreateFile("x.txt")
    assertEquals(file.name, file.pathRelativeTo(container))
    val nestedContainer = container.getOrCreateContainer("foo")
    assertEquals(nestedContainer.name, nestedContainer.pathRelativeTo(container))
    val nestedFile = nestedContainer.getOrCreateFile("bar.txt")
    assertEquals(nestedContainer.name + FileSystemEntry.separator + nestedFile.name, nestedFile.pathRelativeTo(container))

  @Test
  def `pathRelativeTo works with workingDirectory`(): Unit =
    val container = FileContainer.workingDirectory()
    val file = container.getOrCreateFile("x.txt")
    assertEquals(file.name, file.pathRelativeTo(container))
    file.delete()
    val nestedContainer = container.getOrCreateContainer("foo")
    assertEquals(nestedContainer.name, nestedContainer.pathRelativeTo(container))
    val nestedFile = nestedContainer.getOrCreateFile("bar.txt")
    assertEquals(nestedContainer.name + FileSystemEntry.separator + nestedFile.name, nestedFile.pathRelativeTo(container))
    nestedContainer.deleteRecursively()

  @Test
  def `DiskFile equality semantics`(): Unit =
    val container = FileContainer.getOnDisk(path).get
    val a1 = container.getOrCreateFile("a", "tasty")
    val a2 = container.getOrCreateFile("a.tasty")
    val b = container.getOrCreateFile("b.txt")
    assertEquals(a1, a2)
    assertEquals(a2, a1)
    assertEquals(a1.hashCode(), a2.hashCode())
    assertNotEquals(b, a1)

  @Test
  def `DiskDirectory equality semantics`(): Unit =
    val container = FileContainer.getOnDisk(path).get
    val a1 = container.getOrCreateContainer("a")
    val a2 = container.getOrCreateContainer("a")
    val b = container.getOrCreateContainer("b")
    assertEquals(a1, a2)
    assertEquals(a2, a1)
    assertEquals(a1.hashCode(), a2.hashCode())
    assertNotEquals(b, a1)

  @Test
  def `JRT has paths in a distinct namespace`(): Unit =
    val jrt = FileContainer.getJavaJrt("/").get
    assertEquals("jrt:/", jrt.path)