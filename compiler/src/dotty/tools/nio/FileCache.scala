package dotty.tools.nio

import scala.collection.mutable

/** Simple file-based cache that drops old entries if the file has changed. */
final class FileCache[T](closer: T => Unit):
  private final class CachedValue(val lastModifiedTime: Long, val value: T)
  private val values = mutable.Map.empty[String, CachedValue]

  /** Gets the cached value associated with the specified file if available, or creates a new value and caches it. */
  def getOrUpdate(key: File, creator: File => T): T =
    val lastModifiedTime = key.lastModifiedTime()
    values.get(key.path) match
      case Some(cv) if cv.lastModifiedTime == lastModifiedTime => cv.value
      case other =>
        other.foreach(cv => closer(cv.value))
        val newValue = creator(key)
        values(key.path) = new CachedValue(lastModifiedTime, newValue)
        newValue

  /** Clears the cache, closing all cached values. */
  def clear(): Unit =
    values.foreach((_, cv) => closer(cv.value))
    values.clear()
