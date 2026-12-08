package dotty.tools.nio

import org.junit.*
import org.junit.Assert.*
import dotty.tools.nio.*

import java.nio.charset.StandardCharsets
import scala.collection.mutable
import scala.io.Codec
import scala.jdk.CollectionConverters.*

class ZipTests:
  protected val COMPRESSION = 1
  protected var path: String = ""

  protected def extension: String = ".zip"

  @Before
  def setup(): Unit =
    path = java.nio.file.Files.createTempFile("archive-tests", extension).toAbsolutePath.toString
    teardown() // we just want the path we don't want it to exist yet

  @After
  def teardown(): Unit =
    java.nio.file.Files.deleteIfExists(java.nio.file.Path.of(path))

  private def listFiles(): Map[String, String] =
    assertTrue(java.nio.file.Files.exists(java.nio.file.Path.of(path)))
    try
      val archive = new java.util.zip.ZipFile(path)
      try
        archive.entries().asScala
          .filterNot(_.isDirectory)
          .map(e => e.getName -> {
            val is = archive.getInputStream(e)
            try new String(is.readAllBytes(), StandardCharsets.UTF_8)
            finally is.close()
          })
          .toMap
      finally
        archive.close()
    catch
      case e if e.getMessage.contains("zip file is empty") => Map.empty

  protected def createArchive(entries: Map[String, String], compressionLevel: Int = COMPRESSION): Unit =
    val os = new java.util.zip.ZipOutputStream(new java.io.FileOutputStream(path))
    os.setLevel(compressionLevel)
    if compressionLevel == 0 then os.setMethod(java.util.zip.ZipOutputStream.STORED)
    val dirs = mutable.HashSet.empty[String]
    def addEntry(name: String, contents: String): Unit =
      // We do *not* add the directories containing the file as entries here as some real-world files don't have them
      val entry = new java.util.zip.ZipEntry(name)
      val entryContents = contents.getBytes(StandardCharsets.UTF_8)
      if compressionLevel == 0 then
        entry.setSize(entryContents.length)
        val crc = new java.util.zip.CRC32()
        crc.update(entryContents)
        entry.setCrc(crc.getValue)
      os.putNextEntry(entry)
      os.write(entryContents)
      os.flush()
      os.closeEntry()
    try
      for (name, contents) <- entries do addEntry(name, contents)
    finally
      os.close()

  protected def open(compressionLevel: Int = COMPRESSION): FileContainer =
    val underlying = File.getOrCreateOnDisk(path)
    FileContainer.getFromFile(underlying, jarVersion = "", compressionLevel = compressionLevel).get

  protected def output(compressionLevel: Int = COMPRESSION): FileContainer =
    FileContainer.outputArchiveFromPath(path, jarVersion = "", compressionLevel = compressionLevel)

  protected def manifestName(): Option[String] =
    None

  protected def assertManifestContents(map: Map[String, String]): Unit =
    ()

  @Test
  def `Creating an empty archive`(): Unit =
    val archive = open()
    archive.close()
    val files = listFiles()
    manifestName() match
      case Some(f) =>
        assertEquals(1, files.size)
        assertEquals("Manifest-Version: 1.0", files(f).trim())
      case None =>
        assertEquals(0, files.size)

  @Test
  def `Creating a non-empty archive`(): Unit =
    val archive = open()
    archive.getOrCreateFile("X.class").writeText("Hello, World!", Codec.UTF8)
    val sub = archive.getOrCreateContainer("D").getOrCreateFile("Y.tasty")
    sub.writeText("I'm", Codec.UTF8)
    sub.writeText(" tasty!", Codec.UTF8, append = true)
    archive.close()
    val onDisk = listFiles()
    assertEquals(manifestName().toSet ++ Set("X.class", "D/Y.tasty"), onDisk.keys)
    assertManifestContents(onDisk)
    assertEquals("Hello, World!", onDisk("X.class"))
    assertEquals("I'm tasty!", onDisk("D/Y.tasty"))

  @Test
  def `Adding files to an existing archive`(): Unit =
    createArchive(Map("A.class" -> "Hello"))
    val archive = open()
    archive.getOrCreateContainer("X").getOrCreateFile("B.class").writeText("World!", Codec.UTF8)
    archive.close()
    val onDisk = listFiles()
    assertEquals(manifestName().toSet ++ Set("A.class", "X/B.class"), onDisk.keys)
    assertManifestContents(onDisk)
    assertEquals("Hello", onDisk("A.class"))
    assertEquals("World!", onDisk("X/B.class"))

  @Test
  def `Listing files in an existing archive`(): Unit =
    createArchive(Map(
      "A.class" -> "Hello",
      "X/B.tasty" -> "World!",
      "X/Y/Z.class" -> "Zzz",
      "Some/Path/WithJustOneFile.class" -> "X"
    ))
    val archive = open()
    assertEquals(Set("A.class", "X", "Some"), archive.entries.toSet.map(_.name))
    assertEquals(Set("A.class", "X", "B.tasty", "Y", "Z.class", "Some", "Path", "WithJustOneFile.class"), archive.recursiveEntries.toSet.map(_.name))
    assertEquals(Set("B.tasty", "Y"), archive.getOrCreateContainer("X").entries.toSet.map(_.name))
    assertEquals(Set("B.tasty", "Y", "Z.class"), archive.getOrCreateContainer("X").recursiveEntries.toSet.map(_.name))
    archive.close()

  @Test
  def `Modifying files in an existing archive`(): Unit =
    createArchive(Map("A.class" -> "Hello", "X/B.tasty" -> "World!"))
    val archive = open()
    archive.getFile("A.class").get.writeText(" World!", Codec.UTF8, append = true)
    archive.getContainer("X").get.getFile("B.tasty").get.writeText("R", Codec.UTF8)
    archive.close()
    val onDisk = listFiles()
    assertEquals(manifestName().toSet ++ Set("A.class", "X/B.tasty"), onDisk.keys)
    assertManifestContents(onDisk)
    assertEquals("Hello World!", onDisk("A.class"))
    assertEquals("R", onDisk("X/B.tasty"))

  @Test
  def `Deleting files from an existing archive`(): Unit =
    createArchive(Map("A.class" -> "Hello", "B.class" -> "World!", "X/C.tasty" -> "nested"))
    val archive = open()
    archive.getFile("A.class").get.delete()
    archive.getContainer("X").get.deleteRecursively()
    archive.close()
    val onDisk = listFiles()
    assertEquals(manifestName().toSet ++ Set("B.class"), onDisk.keys)
    assertEquals("World!", onDisk("B.class"))

  @Test
  def `Reading from an existing archive`(): Unit =
    createArchive(Map("A.class" -> "Hello", "X/B.tasty" -> "World!", "X/Y/C.txt" -> "Text"))
    val archive = open()
    val a = archive.getFile("A.class")
    assertTrue(a.nonEmpty)
    assertEquals(archive, a.get.parent)
    assertEquals("Hello", a.get.readText(Codec.UTF8))
    val x = archive.getContainer("X")
    assertTrue(x.nonEmpty)
    assertEquals(archive, x.get.parent)
    val b = x.get.getFile("B.tasty")
    assertTrue(b.nonEmpty)
    assertEquals(x.get, b.get.parent)
    assertEquals("World!", b.get.readText(Codec.UTF8))
    assertTrue(archive.getFile("X/B.tasty", separator = '/').nonEmpty)
    val c = archive.getFile("X.Y.C", "txt", separator = '.')
    assertTrue(c.nonEmpty)
    val y = archive.getContainer("X/Y", separator = '/')
    assertTrue(y.nonEmpty)
    assertEquals(Set(b.get, y.get), x.get.entries.toSet)
    assertEquals(Set(b.get, y.get, c.get), x.get.recursiveEntries.toSet)
    archive.close()

  @Test
  def `The path of an entry is compatible with what other tools expect`(): Unit =
    createArchive(Map("X/A.class" -> "Hello"))
    val archive = open()
    assertEquals(path + "!X/A.class", archive.getFile("X.A", "class", separator = '.').get.path)

  @Test
  def `Read and write without compression`(): Unit =
    createArchive(Map("A.class" -> "Hello", "X/B.tasty" -> "World!"), compressionLevel = 0)
    val archive = open(0)
    assertEquals("Hello", archive.getFile("A.class").get.readText(Codec.UTF8))
    archive.getContainer("X").get.getFile("B.tasty").get.writeText("R", Codec.UTF8)
    archive.close()
    val onDisk = listFiles()
    assertEquals("R", onDisk("X/B.tasty"))

  @Test
  def `Getting an archive for output does not create it yet`(): Unit =
    val archive = output()
    assertFalse(java.nio.file.Files.exists(java.nio.file.Path.of(path)))

  @Test
  def `Getting an archive for output creates it when closed`(): Unit =
    val archive = output()
    archive.getOrCreateFile("X.class").writeText("Hello, World!", Codec.UTF8)
    archive.close()
    val onDisk = listFiles()
    assertEquals(manifestName().toSet ++ Set("X.class"), onDisk.keys)
    assertManifestContents(onDisk)
    assertEquals("Hello, World!", onDisk("X.class"))
