/*
 * Scala (https://www.scala-lang.org)
 *
 * Copyright EPFL and Lightbend, Inc. dba Akka
 *
 * Licensed under Apache License 2.0
 * (http://www.apache.org/licenses/LICENSE-2.0).
 *
 * See the NOTICE file distributed with this work for
 * additional information regarding copyright ownership.
 */

package scala
package util.hashing

import scala.language.`2.13`
import java.lang.Integer.{ rotateLeft => rotl }

private[hashing] class MurmurHash3 {
  /** Mix in a block of data into an intermediate hash value.
   *
   *  @param hash the intermediate hash value
   *  @param data the new block of data to mix in
   *  @return the updated intermediate hash value with `data` mixed in
   */
  final def mix(hash: Int, data: Int): Int = {
    var h = mixLast(hash, data)
    h = rotl(h, 13)
    h * 5 + 0xe6546b64
  }

  /** May optionally be used as the last mixing step. Is a little bit faster than mix,
   *  as it does no further mixing of the resulting hash. For the last element this is not
   *  necessary as the hash is thoroughly mixed during finalization anyway. 
   *
   *  @param hash the intermediate hash value
   *  @param data the last block of data to mix in
   *  @return the hash value with `data` mixed in, without further rotation or mixing
   */
  final def mixLast(hash: Int, data: Int): Int = {
    var k = data

    k *= 0xcc9e2d51
    k = rotl(k, 15)
    k *= 0x1b873593

    hash ^ k
  }

  /** Finalize a hash to incorporate the length and make sure all bits avalanche.
   *
   *  @param hash the intermediate hash value after all mix steps
   *  @param length the number of elements hashed
   *  @return the finalized hash value with `length` incorporated and all bits avalanched
   */
  final def finalizeHash(hash: Int, length: Int): Int = avalanche(hash ^ length)

  /** Force all bits of the hash to avalanche. Used for finalizing the hash.
   *
   *  @param hash the intermediate hash value whose bits should be thoroughly mixed
   *  @return the hash value with all bits avalanched for a well-distributed result
   */
  private def avalanche(hash: Int): Int = {
    var h = hash

    h ^= h >>> 16
    h *= 0x85ebca6b
    h ^= h >>> 13
    h *= 0xc2b2ae35
    h ^= h >>> 16

    h
  }

  // The name Scala 2 gave `avalanche`, called by Scala 2 code that inlined `finalizeHash`
  // (e.g. scala-reflect), kept for binary compatibility
  private[hashing] final def `scala$util$hashing$MurmurHash3$$avalanche`(hash: Int): Int = avalanche(hash)

  private[scala] def tuple2Hash(x: Int, y: Int, seed: Int): Int = {
    var h = seed
    h = mix(h, "Tuple2".hashCode)
    h = mix(h, x)
    h = mix(h, y)
    finalizeHash(h, 2)
  }

  // @deprecated("use `caseClassHash` instead", "2.13.17")
  // The deprecation is commented because this method is called by the synthetic case class hashCode.
  // In this case, the `seed` already has the case class name mixed in and `ignorePrefix` is set to true.
  // Case classes compiled before 2.13.17 call this method with `productSeed` and `ignorePrefix = false`.
  // See `productHashCode` in `SyntheticMethods` for details.
  final def productHash(x: Product, seed: Int, ignorePrefix: Boolean = false): Int = {
    val arr = x.productArity
    if (arr == 0)
      if (!ignorePrefix) x.productPrefix.hashCode else seed
    else {
      var h = seed
      if (!ignorePrefix) h = mix(h, x.productPrefix.hashCode)
      var i = 0
      while (i < arr) {
        h = mix(h, x.productElement(i).##)
        i += 1
      }
      finalizeHash(h, arr)
    }
  }

  /** See the [[MurmurHash3.caseClassHash(x:Product,caseClassName:String)]] overload.
   *
   *  @param x the case class instance to hash
   *  @param seed the initial seed for the hash computation
   *  @param caseClassName the case class name used for hashing, or `null` to fall back to `x.productPrefix`
   *  @return the hash code of `x`, derived from the class name and each product element
   */
  final def caseClassHash(x: Product, seed: Int, caseClassName: String | Null): Int = {
    val arr = x.productArity
    val aye = (if (caseClassName != null) caseClassName else x.productPrefix).hashCode
    if (arr == 0) aye
    else {
      var h = seed
      h = mix(h, aye)
      var i = 0
      while (i < arr) {
        h = mix(h, x.productElement(i).##)
        i += 1
      }
      finalizeHash(h, arr)
    }
  }


  /** Computes the hash of a string.
   *
   *  @param str the string to hash
   *  @param seed the initial seed for the hash computation
   *  @return the hash of `str`, computed by packing successive pairs of UTF-16 chars into 32-bit blocks and finalizing with the string length
   */
  final def stringHash(str: String, seed: Int): Int = {
    var h = seed
    var i = 0
    while (i + 1 < str.length) {
      val data = (str.charAt(i) << 16) + str.charAt(i + 1)
      h = mix(h, data)
      i += 2
    }
    if (i < str.length) h = mixLast(h, str.charAt(i).toInt)
    finalizeHash(h, str.length)
  }

  /** Computes a hash that is symmetric in its arguments - that is a hash
   *  where the order of appearance of elements does not matter.
   *  This is useful for hashing sets, for example.
   *
   *  @param xs the elements to hash (order-independent)
   *  @param seed the initial seed for the hash computation
   *  @return a hash code that is the same for any permutation of `xs`
   */
  final def unorderedHash(xs: IterableOnce[Any], seed: Int): Int = {
    var a, b, n = 0
    var c = 1
    val iterator = xs.iterator
    while (iterator.hasNext) {
      val x = iterator.next()
      val h = x.##
      a += h
      b ^= h
      c *= h | 1
      n += 1
    }
    var h = seed
    h = mix(h, a)
    h = mix(h, b)
    h = mixLast(h, c)
    finalizeHash(h, n)
  }

  /** Computes a hash that depends on the order of its arguments. Potential range
   *  hashes are recognized to produce a hash that is compatible with rangeHash.
   *
   *  @param xs the elements to hash in traversal order
   *  @param seed the initial seed for the hash computation
   *  @return a hash code that depends on element order, matching `rangeHash` when `xs` has at least three elements and forms an arithmetic progression with non-zero step
   */
  final def orderedHash(xs: IterableOnce[Any], seed: Int): Int = {
    val it = xs.iterator
    var h = seed
    if(!it.hasNext) return finalizeHash(h, 0)
    val x0 = it.next()
    if(!it.hasNext) return finalizeHash(mix(h, x0.##), 1)
    val x1 = it.next()

    val initial = x0.##
    h = mix(h, initial)
    val h0 = h
    var prev = x1.##
    val rangeDiff = prev - initial
    var i = 2
    while (it.hasNext) {
      h = mix(h, prev)
      val hash = it.next().##
      if(rangeDiff != hash - prev || rangeDiff == 0) {
        h = mix(h, hash)
        i += 1
        while (it.hasNext) {
          h = mix(h, it.next().##)
          i += 1
        }
        return finalizeHash(h, i)
      }
      prev = hash
      i += 1
    }
    avalanche(mix(mix(h0, rangeDiff), prev))

  }

  /** Computes the hash of an array. Potential range hashes are recognized to produce a
   *  hash that is compatible with rangeHash.
   *
   *  @param a the array to hash
   *  @param seed the initial seed for the hash computation
   *  @return the hash of `a`, compatible with `rangeHash` when `a` has at least three elements forming an arithmetic progression with non-zero step
   */
  final def arrayHash[T](a: Array[T], seed: Int): Int = arrayHashImpl(a, seed)
  // Manually specialized with names compatible with Scala 2 for binary compatibility
  final def `arrayHash$mZc$sp`(a: Array[Boolean], seed: Int): Int = arrayHashImpl(a, seed)
  final def `arrayHash$mBc$sp`(a: Array[Byte], seed: Int): Int = arrayHashImpl(a, seed)
  final def `arrayHash$mCc$sp`(a: Array[Char], seed: Int): Int = arrayHashImpl(a, seed)
  final def `arrayHash$mDc$sp`(a: Array[Double], seed: Int): Int = arrayHashImpl(a, seed)
  final def `arrayHash$mFc$sp`(a: Array[Float], seed: Int): Int = arrayHashImpl(a, seed)
  final def `arrayHash$mIc$sp`(a: Array[Int], seed: Int): Int = arrayHashImpl(a, seed)
  final def `arrayHash$mJc$sp`(a: Array[Long], seed: Int): Int = arrayHashImpl(a, seed)
  final def `arrayHash$mSc$sp`(a: Array[Short], seed: Int): Int = arrayHashImpl(a, seed)
  final def `arrayHash$mVc$sp`(a: Array[Unit], seed: Int): Int = arrayHashImpl(a, seed)

  /** Implementation of `arrayHash`, inlined to get specialized versions for primitive arrays. */
  private[hashing] final inline def arrayHashImpl[T](a: Array[T], seed: Int): Int = {
    var h = seed
    val l = a.length
    l match {
      case 0 =>
        finalizeHash(h, 0)
      case 1 =>
        finalizeHash(mix(h, a(0).##), 1)
      case _ =>
        val initial = a(0).##
        h = mix(h, initial)
        val h0 = h
        var prev = a(1).##
        val rangeDiff = prev - initial
        var i = 2
        var earlyExit = false
        while (i < l && !earlyExit) {
          h = mix(h, prev)
          val hash = a(i).##
          if(rangeDiff != hash - prev || rangeDiff == 0) {
            h = mix(h, hash)
            i += 1
            while (i < l) {
              h = mix(h, a(i).##)
              i += 1
            }
            earlyExit = true
          }
          prev = hash
          i += 1
        }
        if earlyExit then finalizeHash(h, l)
        else avalanche(mix(mix(h0, rangeDiff), prev))
    }
  }

  /** Computes the hash of a Range with at least 2 elements. Ranges with fewer
   *  elements need to use seqHash instead. The `last` parameter must be the
   *  actual last element produced by a Range, not the nominal `end`.
   *
   *  @param start the first element of the range
   *  @param step the increment between successive elements
   *  @param last the actual last element produced by the range
   *  @param seed the initial seed for the hash computation
   *  @return the hash of the range, compatible with `orderedHash` and `arrayHash` for the same element sequence
   */
  final def rangeHash(start: Int, step: Int, last: Int, seed: Int): Int =
    avalanche(mix(mix(mix(seed, start), step), last))

  /** Computes the hash of a byte array. Faster than arrayHash, because
   *  it hashes 4 bytes at once. Note that the result is not compatible with
   *  arrayHash!
   *
   *  @param data the byte array to hash
   *  @param seed the initial seed for the hash computation
   *  @return the hash of `data` computed four bytes at a time (not compatible with `arrayHash`)
   */
  final def bytesHash(data: Array[Byte], seed: Int): Int = {
    var len = data.length
    var h = seed

    // Body
    var i = 0
    while(len >= 4) {
      var k = data(i + 0) & 0xFF
      k |= (data(i + 1) & 0xFF) << 8
      k |= (data(i + 2) & 0xFF) << 16
      k |= (data(i + 3) & 0xFF) << 24

      h = mix(h, k)

      i += 4
      len -= 4
    }

    // Tail
    var k = 0
    if(len == 3) k ^= (data(i + 2) & 0xFF) << 16
    if(len >= 2) k ^= (data(i + 1) & 0xFF) << 8
    if(len >= 1) {
      k ^= (data(i + 0) & 0xFF)
      h = mixLast(h, k)
    }

    // Finalization
    finalizeHash(h, data.length)
  }

  /** Computes the hash of an IndexedSeq. Potential range hashes are recognized to produce a
   *  hash that is compatible with rangeHash.
   *
   *  @param a the indexed sequence to hash
   *  @param seed the initial seed for the hash computation
   *  @return the hash of `a`, compatible with `rangeHash` when `a` has at least three elements forming an arithmetic progression with non-zero step
   */
  final def indexedSeqHash(a: scala.collection.IndexedSeq[Any], seed: Int): Int = {
    var h = seed
    val l = a.length
    l match {
      case 0 =>
        finalizeHash(h, 0)
      case 1 =>
        finalizeHash(mix(h, a(0).##), 1)
      case _ =>
        val initial = a(0).##
        h = mix(h, initial)
        val h0 = h
        var prev = a(1).##
        val rangeDiff = prev - initial
        var i = 2
        while (i < l) {
          h = mix(h, prev)
          val hash = a(i).##
          if(rangeDiff != hash - prev || rangeDiff == 0) {
            h = mix(h, hash)
            i += 1
            while (i < l) {
              h = mix(h, a(i).##)
              i += 1
            }
            return finalizeHash(h, l)
          }
          prev = hash
          i += 1
        }
        avalanche(mix(mix(h0, rangeDiff), prev))
    }
  }

  /** Computes the hash of a List. Potential range hashes are recognized to produce a
   *  hash that is compatible with rangeHash.
   *
   *  @param xs the list to hash
   *  @param seed the initial seed for the hash computation
   *  @return the hash of `xs`, compatible with `rangeHash` when `xs` has at least three elements forming an arithmetic progression with non-zero step
   */
  final def listHash(xs: scala.collection.immutable.List[?], seed: Int): Int = {
    var n = 0
    var h = seed
    var rangeState = 0 // 0 = no data, 1 = first elem read, 2 = has valid diff, 3 = invalid
    var rangeDiff = 0
    var prev = 0
    var initial = 0
    var elems = xs
    while (!elems.isEmpty) {
      val head = elems.head
      val tail = elems.tail
      val hash = head.##
      h = mix(h, hash)
      rangeState match {
        case 0 =>
          initial = hash
          rangeState = 1
        case 1 =>
          rangeDiff = hash - prev
          rangeState = 2
        case 2 =>
          if(rangeDiff != hash - prev || rangeDiff == 0) rangeState = 3
        case _ =>
      }
      prev = hash
      n += 1
      elems = tail
    }
    if(rangeState == 2) rangeHash(initial, rangeDiff, prev, seed)
    else finalizeHash(h, n)
  }
}

/** An implementation of Austin Appleby's MurmurHash 3 algorithm
 *  (MurmurHash3_x86_32). This object contains methods that hash
 *  values of various types as well as means to construct `Hashing`
 *  objects.
 *
 *  This algorithm is designed to generate well-distributed non-cryptographic
 *  hashes. It is designed to hash data in 32 bit chunks (ints).
 *
 *  The mix method needs to be called at each step to update the intermediate
 *  hash value. For the last chunk to incorporate into the hash mixLast may
 *  be used instead, which is slightly faster. Finally finalizeHash needs to
 *  be called to compute the final hash value.
 *
 *  This is based on the earlier MurmurHash3 code by Rex Kerr, but the
 *  MurmurHash3 algorithm was since changed by its creator Austin Appleby
 *  to remedy some weaknesses and improve performance. This represents the
 *  latest and supposedly final version of the algorithm (revision 136). Even
 *  so, test the generated hashes in between Scala versions, even for point
 *  releases, as fast, non-cryptographic hashing algorithms evolve rapidly.
 *
 *  @see [[https://github.com/aappleby/smhasher]]
 */
object MurmurHash3 extends MurmurHash3 {
  final val arraySeed       = 0x3c074a61
  final val stringSeed      = 0xf7ca7fd2
  final val productSeed     = 0xcafebabe
  final val symmetricSeed   = 0xb592f7ae
  final val traversableSeed = 0xe73a8b15
  final val seqSeed         = "Seq".hashCode
  final val mapSeed         = "Map".hashCode
  final val setSeed         = "Set".hashCode

  def arrayHash[T](a: Array[T]): Int = arrayHashImpl(a, arraySeed)
  // Manually specialized with names compatible with Scala 2
  def `arrayHash$mZc$sp`(a: Array[Boolean]): Int = arrayHashImpl(a, arraySeed)
  def `arrayHash$mBc$sp`(a: Array[Byte]): Int = arrayHashImpl(a, arraySeed)
  def `arrayHash$mCc$sp`(a: Array[Char]): Int = arrayHashImpl(a, arraySeed)
  def `arrayHash$mDc$sp`(a: Array[Double]): Int = arrayHashImpl(a, arraySeed)
  def `arrayHash$mFc$sp`(a: Array[Float]): Int = arrayHashImpl(a, arraySeed)
  def `arrayHash$mIc$sp`(a: Array[Int]): Int = arrayHashImpl(a, arraySeed)
  def `arrayHash$mJc$sp`(a: Array[Long]): Int = arrayHashImpl(a, arraySeed)
  def `arrayHash$mSc$sp`(a: Array[Short]): Int = arrayHashImpl(a, arraySeed)
  def `arrayHash$mVc$sp`(a: Array[Unit]): Int = arrayHashImpl(a, arraySeed)

  def bytesHash(data: Array[Byte]): Int                = bytesHash(data, arraySeed)
  def orderedHash(xs: IterableOnce[Any]): Int          = orderedHash(xs, symmetricSeed)
  def stringHash(x: String): Int                       = stringHash(x, stringSeed)
  def unorderedHash(xs: IterableOnce[Any]): Int        = unorderedHash(xs, traversableSeed)
  def rangeHash(start: Int, step: Int, last: Int): Int = rangeHash(start, step, last, seqSeed)

  @deprecated("use `caseClassHash` instead", "2.13.17")
  def productHash(x: Product): Int = caseClassHash(x, productSeed, null)

  /** Computes the `hashCode` of a case class instance. This method returns the same value as `x.hashCode`
   *  if `x` is an instance of a case class with the default, synthetic `hashCode`.
   *
   *  This method can be used to implement case classes with a cached `hashCode`:
   *  ```
   *  case class C(data: Data) {
   *   override lazy val hashCode: Int = MurmurHash3.caseClassHash(this)
   *  }
   *  ```
   *
   *  **NOTE**: For case classes (or subclasses) that override `productPrefix`, the `caseClassName` parameter
   *  needs to be specified in order to obtain the same result as the synthetic `hashCode`. Otherwise, the value
   *  is not in sync with the case class `equals` method (scala/bug#13033).
   *
   *  ```
   *  scala> case class C(x: Int) { override def productPrefix = "Y" }
   *
   *  scala> C(1).hashCode
   *  val res0: Int = -668012062
   *
   *  scala> MurmurHash3.caseClassHash(C(1))
   *  val res1: Int = 1015658380
   *
   *  scala> MurmurHash3.caseClassHash(C(1), "C")
   *  val res2: Int = -668012062
   *  ```
   *
   *  @param x the case class instance to hash
   *  @param caseClassName the case class name to use for hashing, or `null` to use `x.productPrefix`
   *  @return the hash code, equivalent to the synthetic `hashCode` when `caseClassName` matches the declared class name
   */
  def caseClassHash(x: Product, caseClassName: String | Null = null): Int = caseClassHash(x, productSeed, caseClassName)

  private[scala] def arraySeqHash[T](a: Array[T]): Int = arrayHashImpl(a, seqSeed)
  // Manually specialized with names compatible with Scala 2 for binary compatibility
  private[scala] def `arraySeqHash$mZc$sp`(a: Array[Boolean]): Int = arrayHashImpl(a, seqSeed)
  private[scala] def `arraySeqHash$mBc$sp`(a: Array[Byte]): Int = arrayHashImpl(a, seqSeed)
  private[scala] def `arraySeqHash$mCc$sp`(a: Array[Char]): Int = arrayHashImpl(a, seqSeed)
  private[scala] def `arraySeqHash$mDc$sp`(a: Array[Double]): Int = arrayHashImpl(a, seqSeed)
  private[scala] def `arraySeqHash$mFc$sp`(a: Array[Float]): Int = arrayHashImpl(a, seqSeed)
  private[scala] def `arraySeqHash$mIc$sp`(a: Array[Int]): Int = arrayHashImpl(a, seqSeed)
  private[scala] def `arraySeqHash$mJc$sp`(a: Array[Long]): Int = arrayHashImpl(a, seqSeed)
  private[scala] def `arraySeqHash$mSc$sp`(a: Array[Short]): Int = arrayHashImpl(a, seqSeed)
  private[scala] def `arraySeqHash$mVc$sp`(a: Array[Unit]): Int = arrayHashImpl(a, seqSeed)

  private[scala] def tuple2Hash(x: Any, y: Any): Int = tuple2Hash(x.##, y.##, productSeed)

  /** To offer some potential for optimization.
   *
   *  @param xs the sequence to hash (dispatches to specialized implementations for `IndexedSeq` and `List`)
   *  @return the order-dependent hash of `xs`, compatible with `rangeHash` for arithmetic progressions
   */
  def seqHash(xs: scala.collection.Seq[?]): Int    = xs match {
    case xs: scala.collection.IndexedSeq[?] => indexedSeqHash(xs, seqSeed)
    case xs: List[?] => listHash(xs, seqSeed)
    case xs => orderedHash(xs, seqSeed)
  }

  def mapHash(xs: scala.collection.Map[?, ?]): Int = {
    if (xs.isEmpty) emptyMapHash
    else {
      class accum extends Function2[Any, Any, Unit] {
        var a, b, n = 0
        var c = 1
        override def apply(k: Any, v: Any): Unit = {
          val h = tuple2Hash(k, v)
          a += h
          b ^= h
          c *= h | 1
          n += 1
        }
      }
      val accum = new accum
      var h = mapSeed
      xs.foreachEntry(accum)
      h = mix(h, accum.a)
      h = mix(h, accum.b)
      h = mixLast(h, accum.c)
      finalizeHash(h, accum.n)
    }
  }

  private[scala] val emptyMapHash = unorderedHash(Nil, mapSeed)
  def setHash(xs: scala.collection.Set[?]): Int    = unorderedHash(xs, setSeed)

  class ArrayHashing[T] extends Hashing[Array[T]] {
    def hash(a: Array[T]) = arrayHash(a)
    // Specialized variants of `hash` emitted by Scala 2 and called by Scala 2 code, kept for binary compatibility
    private[hashing] def `hash$mcZ$sp`(a: Array[Boolean]): Int = hash(a.asInstanceOf[Array[T]])
    private[hashing] def `hash$mcB$sp`(a: Array[Byte]): Int    = hash(a.asInstanceOf[Array[T]])
    private[hashing] def `hash$mcC$sp`(a: Array[Char]): Int    = hash(a.asInstanceOf[Array[T]])
    private[hashing] def `hash$mcD$sp`(a: Array[Double]): Int  = hash(a.asInstanceOf[Array[T]])
    private[hashing] def `hash$mcF$sp`(a: Array[Float]): Int   = hash(a.asInstanceOf[Array[T]])
    private[hashing] def `hash$mcI$sp`(a: Array[Int]): Int     = hash(a.asInstanceOf[Array[T]])
    private[hashing] def `hash$mcJ$sp`(a: Array[Long]): Int    = hash(a.asInstanceOf[Array[T]])
    private[hashing] def `hash$mcS$sp`(a: Array[Short]): Int   = hash(a.asInstanceOf[Array[T]])
    private[hashing] def `hash$mcV$sp`(a: Array[Unit]): Int    = hash(a.asInstanceOf[Array[T]])
  }
  def arrayHashing[T] = new ArrayHashing[T]
  // Manually specialized with names compatible with Scala 2 for binary compatibility
  private[hashing] class `ArrayHashing$mcZ$sp` extends ArrayHashing[Boolean] { override def hash(a: Array[Boolean]) = arrayHash(a) }
  private[hashing] class `ArrayHashing$mcB$sp` extends ArrayHashing[Byte]    { override def hash(a: Array[Byte]) = arrayHash(a) }
  private[hashing] class `ArrayHashing$mcC$sp` extends ArrayHashing[Char]    { override def hash(a: Array[Char]) = arrayHash(a) }
  private[hashing] class `ArrayHashing$mcD$sp` extends ArrayHashing[Double]  { override def hash(a: Array[Double]) = arrayHash(a) }
  private[hashing] class `ArrayHashing$mcF$sp` extends ArrayHashing[Float]   { override def hash(a: Array[Float]) = arrayHash(a) }
  private[hashing] class `ArrayHashing$mcI$sp` extends ArrayHashing[Int]     { override def hash(a: Array[Int]) = arrayHash(a) }
  private[hashing] class `ArrayHashing$mcJ$sp` extends ArrayHashing[Long]    { override def hash(a: Array[Long]) = arrayHash(a) }
  private[hashing] class `ArrayHashing$mcS$sp` extends ArrayHashing[Short]   { override def hash(a: Array[Short]) = arrayHash(a) }
  private[hashing] class `ArrayHashing$mcV$sp` extends ArrayHashing[Unit]    { override def hash(a: Array[Unit]) = arrayHash(a) }
  private[hashing] def `arrayHashing$mZc$sp`: ArrayHashing[Boolean] = new `ArrayHashing$mcZ$sp`
  private[hashing] def `arrayHashing$mBc$sp`: ArrayHashing[Byte] = new `ArrayHashing$mcB$sp`
  private[hashing] def `arrayHashing$mCc$sp`: ArrayHashing[Char] = new `ArrayHashing$mcC$sp`
  private[hashing] def `arrayHashing$mDc$sp`: ArrayHashing[Double] = new `ArrayHashing$mcD$sp`
  private[hashing] def `arrayHashing$mFc$sp`: ArrayHashing[Float] = new `ArrayHashing$mcF$sp`
  private[hashing] def `arrayHashing$mIc$sp`: ArrayHashing[Int] = new `ArrayHashing$mcI$sp`
  private[hashing] def `arrayHashing$mJc$sp`: ArrayHashing[Long] = new `ArrayHashing$mcJ$sp`
  private[hashing] def `arrayHashing$mSc$sp`: ArrayHashing[Short] = new `ArrayHashing$mcS$sp`
  private[hashing] def `arrayHashing$mVc$sp`: ArrayHashing[Unit] = new `ArrayHashing$mcV$sp`

  def bytesHashing = new Hashing[Array[Byte]] {
    def hash(data: Array[Byte]) = bytesHash(data)
  }

  def orderedHashing = new Hashing[IterableOnce[Any]] {
    def hash(xs: IterableOnce[Any]) = orderedHash(xs)
  }

  @deprecated("use `caseClassHashing` instead", "2.13.17")
  def productHashing = new Hashing[Product] {
    def hash(x: Product) = caseClassHash(x)
  }

  def caseClassHashing = new Hashing[Product] {
    def hash(x: Product) = caseClassHash(x)
  }

  def stringHashing = new Hashing[String] {
    def hash(x: String) = stringHash(x)
  }

  def unorderedHashing = new Hashing[IterableOnce[Any]] {
    def hash(xs: IterableOnce[Any]) = unorderedHash(xs)
  }

//  /** All this trouble and foreach still appears faster.
//   *  Leaving in place in case someone would like to investigate further.
//   */
//  def linearSeqHash(xs: scala.collection.LinearSeq[_], seed: Int): Int = {
//    var n = 0
//    var h = seed
//    var elems = xs
//    while (elems.nonEmpty) {
//      h = mix(h, elems.head.##)
//      n += 1
//      elems = elems.tail
//    }
//    finalizeHash(h, n)
//  }
}
