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
package collection
package mutable

import scala.language.`2.13`
import language.experimental.captureChecking
import scala.annotation.nowarn
import scala.collection.Stepper.EfficientSplit
import scala.collection.generic.{CommonErrors, DefaultSerializable}
import scala.reflect.ClassTag

/** An implementation of a double-ended queue that internally uses a resizable circular buffer.
  *
  *  Append, prepend, removeHead, removeLast and random-access (indexed-lookup and indexed-replacement)
  *  take amortized constant time. In general, removals and insertions at i-th index are O(min(i, n-i))
  *  and thus insertions and removals from end/beginning are fast.
  *
  *  @note Subclasses *must* override the `ofArray` protected method to return a more specific type.
  *
  *  @tparam A  the type of this ArrayDeque's elements.
  *
  *  @define Coll `mutable.ArrayDeque`
  *  @define coll array deque
  *  @define orderDependent
  *  @define orderDependentFold
  *  @define mayNotTerminateInf
  *  @define willNotTerminateInf
  */
class ArrayDeque[A] protected (
    protected var array: Array[AnyRef | Null],
    private[ArrayDeque] var start: Int,
    end: Int
) extends AbstractBuffer[A]
    with IndexedBuffer[A]
    with IndexedSeqOps[A, ArrayDeque, ArrayDeque[A]]
    with StrictOptimizedSeqOps[A, ArrayDeque, ArrayDeque[A]]
    with IterableFactoryDefaults[A, ArrayDeque]
    with ArrayDequeOps[A, ArrayDeque, ArrayDeque[A]]
    with Cloneable[ArrayDeque[A]]
    with DefaultSerializable {

  // The elements occupy `len` slots of `array` starting at `start`, wrapping around the end of the array.
  // Storing the length rather than an end index lets the deque fill its array completely.
  private var len: Int = 0

  {
    assert(isPowerOfTwo(array.length), s"Array.length must be power of 2")
    // `end == array.length` (with `start == 0`) denotes a full array
    requireBounds(idx = start, until = array.length)
    requireBounds(idx = end, until = array.length + 1)
    len = if (end >= start) end - start else end - start + array.length
  }

  def this(initialSize: Int = ArrayDeque.DefaultInitialSize) = this(ArrayDeque.alloc(initialSize), start = 0, end = 0)

  override def knownSize: Int = len

  // No-Op override to allow for more efficient stepper in a minor release.
  override def stepper[S <: Stepper[?]](implicit shape: StepperShape[A, S]): S & EfficientSplit = super.stepper(using shape)

  def apply(idx: Int): A = {
    requireBounds(idx)
    _get(idx)
  }

  def update(idx: Int, elem: A): Unit = {
    requireBounds(idx)
    _set(idx, elem)
  }

  def addOne(elem: A): this.type = {
    val n = len
    if (n == array.length) resize(growthCapacity(n + 1))
    len = n + 1
    array(start_+(n)) = elem.asInstanceOf[AnyRef]
    this
  }

  def prepend(elem: A): this.type = {
    val n = len
    if (n == array.length) resize(growthCapacity(n + 1))
    start = start_-(1)
    len = n + 1
    array(start) = elem.asInstanceOf[AnyRef]
    this
  }

  override def sortInPlace[B >: A]()(implicit ord: Ordering[B]): this.type = {
    if (len > 1) {
      if (start_+(len - 1) < start) resize(array.length) // Make the elements contiguous
      scala.util.Sorting.stableSort(array.asInstanceOf[Array[B]], start, start + len)
    }
    this
  }

  override def prependAll(elems: IterableOnce[A]^): this.type = {
    val it = elems.iterator
    if (it.nonEmpty) {
      val n = len
      // The following code resizes the current collection at most once and traverses elems at most twice
      elems.knownSize match {
        // Size is too expensive to compute AND we can traverse it only once - can't do much but retry with an IndexedSeq
        case srcLength if srcLength < 0 => prependAll(it.to(IndexedSeq: Factory[A, IndexedSeq[A]] /* type ascription needed by Dotty */))

        case srcLength =>
          val finalLength = srcLength + n
          if (finalLength > array.length) {
            // We need to resize to hold everything, might as well resize and memcopy upfront
            val array2 = ArrayDeque.alloc(growthCapacity(finalLength))
            @annotation.unused val copied = it.copyToArray(array2.asInstanceOf[Array[A]], 0, srcLength)
            //assert(copied == srcLength)
            copySliceToArray(srcStart = 0, dest = array2, destStart = srcLength, maxItems = n)
            setArray(array2, finalLength)
          } else {
            // Fill the gap in front, then move start back. The source may be a view of this deque, so it is
            // read before `start` moves.
            copyFromIterator(it, start_-(srcLength), srcLength)
            start = start_-(srcLength)
            len = finalLength
          }
      }
    }
    this
  }

  override def addAll(elems: IterableOnce[A]^): this.type = {
    elems.knownSize match {
      case srcLength if srcLength > 0 =>
        ensureSize(srcLength + len)
        val n = len
        val pos = start_+(n)
        if (srcLength <= array.length - pos) {
          // opt: copy in bulk when the free space is contiguous, which is an `arraycopy` for array-backed sources
          len = n + IterableOnce.copyElemsToArray(elems, array.asInstanceOf[Array[Any]], pos, srcLength)
        } else {
          copyFromIterator(elems.iterator, pos, srcLength)
          len = n + srcLength
        }
      case _ => super.addAll(elems)
    }
    this
  }

  def insert(idx: Int, elem: A): Unit = {
    requireBounds(idx, len+1)
    val n = len
    if (idx == 0) {
      prepend(elem)
    } else if (idx == n) {
      addOne(elem)
    } else {
      val finalLength = n + 1
      if (n == array.length) {
        val array2 = ArrayDeque.alloc(growthCapacity(finalLength))
        copySliceToArray(srcStart = 0, dest = array2, destStart = 0, maxItems = idx)
        array2(idx) = elem.asInstanceOf[AnyRef]
        copySliceToArray(srcStart = idx, dest = array2, destStart = idx + 1, maxItems = n)
        setArray(array2, finalLength)
      } else if (n <= idx * 2) { // Cheaper to shift the suffix right
        len = finalLength
        moveElems(idx, idx + 1, n - idx)
        _set(idx, elem)
      } else { // Cheaper to shift the prefix left
        start = start_-(1)
        len = finalLength
        moveElems(1, 0, idx)
        _set(idx, elem)
      }
    }
  }

  def insertAll(idx: Int, elems: IterableOnce[A]^): Unit = {
    requireBounds(idx, len+1)
    val n = len
    if (idx == 0) {
      prependAll(elems)
    } else if (idx == n) {
      addAll(elems)
    } else if (elems.asInstanceOf[AnyRef] eq this) {
      // Moving the elements would overwrite the source
      insertAll(idx, ArrayDeque.from(this))
    } else {
      // Get both an iterator and the length of the source (by copying the source to an IndexedSeq if needed)
      val (it, srcLength) = {
        val _srcLength = elems.knownSize
        if (_srcLength >= 0) (elems.iterator, _srcLength)
        else {
          val indexed = IndexedSeq.from(elems)
          (indexed.iterator, indexed.size)
        }
      }
      if (it.nonEmpty) {
        val finalLength = srcLength + n
        // Either we resize right away or move prefix left or suffix right
        if (finalLength > array.length) {
          val array2 = ArrayDeque.alloc(growthCapacity(finalLength))
          copySliceToArray(srcStart = 0, dest = array2, destStart = 0, maxItems = idx)
          @annotation.unused val copied = it.copyToArray(array2.asInstanceOf[Array[A]], idx, srcLength)
          //assert(copied == srcLength)
          copySliceToArray(srcStart = idx, dest = array2, destStart = idx + srcLength, maxItems = n)
          setArray(array2, finalLength)
        } else if (2*idx >= n) { // Cheaper to shift the suffix right
          len = finalLength
          moveElems(idx, idx + srcLength, n - idx)
          copyFromIterator(it, start_+(idx), srcLength)
        } else {  // Cheaper to shift prefix left
          start = start_-(srcLength)
          len = finalLength
          moveElems(srcLength, 0, idx)
          copyFromIterator(it, start_+(idx), srcLength)
        }
      }
    }
  }

  def remove(idx: Int, count: Int): Unit = {
    if (count > 0) {
      requireBounds(idx, len)
      val n = len
      val removals = Math.min(n - idx, count)
      val finalLength = n - removals
      val suffixStart = idx + removals
      // If we know we can resize after removing, do it right away using arrayCopy
      // Else, choose the shorter: either move the prefix (0 until idx) right OR the suffix (idx+removals until n) left
      if (shouldShrink(finalLength)) {
        val array2 = ArrayDeque.alloc(growthCapacity(shrunkCapacity(finalLength)))
        copySliceToArray(srcStart = 0, dest = array2, destStart = 0, maxItems = idx)
        copySliceToArray(srcStart = suffixStart, dest = array2, destStart = idx, maxItems = n)
        setArray(array2, finalLength)
      } else if (2*idx <= finalLength) { // Cheaper to move the prefix right
        moveElems(0, removals, idx)
        clearSlots(0, removals)
        start = start_+(removals)
        len = finalLength
      } else {  // Cheaper to move the suffix left
        moveElems(suffixStart, idx, n - suffixStart)
        clearSlots(finalLength, removals)
        len = finalLength
      }
    } else {
      require(count == 0, s"removing negative number of elements: $count")
    }
  }

  def remove(idx: Int): A = {
    val elem = this(idx)
    remove(idx, 1)
    elem
  }

  override def subtractOne(elem: A): this.type = {
    val idx = indexOf(elem)
    if (idx >= 0) remove(idx, 1) //TODO: SeqOps should be fluent API
    this
  }

  /**
    *
    * @param resizeInternalRepr If this is set, resize the internal representation to reclaim space once in a while
    * @return
    */
  def removeHeadOption(resizeInternalRepr: Boolean = false): Option[A] =
    if (isEmpty) None else Some(removeHeadAssumingNonEmpty(resizeInternalRepr))

  /**
    * Unsafely remove the first element (throws exception when empty)
    * See also removeHeadOption()
    *
    * @param resizeInternalRepr If this is set, resize the internal representation to reclaim space once in a while
    * @throws NoSuchElementException when empty
    * @return
    */
  def removeHead(resizeInternalRepr: Boolean = false): A =
    if (isEmpty) throw new NoSuchElementException(s"empty collection") else removeHeadAssumingNonEmpty(resizeInternalRepr)

  @inline private def removeHeadAssumingNonEmpty(resizeInternalRepr: Boolean = false): A = {
    val elem = array(start)
    array(start) = null
    start = start_+(1)
    len -= 1
    if (resizeInternalRepr) shrinkIfSparse()
    elem.asInstanceOf[A]
  }

  /**
    *
    * @param resizeInternalRepr If this is set, resize the internal representation to reclaim space once in a while
    * @return
    */
  def removeLastOption(resizeInternalRepr: Boolean = false): Option[A] =
    if (isEmpty) None else Some(removeLastAssumingNonEmpty(resizeInternalRepr))

  /**
    * Unsafely remove the last element (throws exception when empty)
    * See also removeLastOption()
    *
    * @param resizeInternalRepr If this is set, resize the internal representation to reclaim space once in a while
    * @throws NoSuchElementException when empty
    * @return
    */
  def removeLast(resizeInternalRepr: Boolean = false): A =
    if (isEmpty) throw new NoSuchElementException(s"empty collection") else removeLastAssumingNonEmpty(resizeInternalRepr)

  @`inline` private def removeLastAssumingNonEmpty(resizeInternalRepr: Boolean = false): A = {
    val last = start_+(len - 1)
    val elem = array(last)
    array(last) = null
    len -= 1
    if (resizeInternalRepr) shrinkIfSparse()
    elem.asInstanceOf[A]
  }

  /**
    * Removes all elements from this collection and returns the elements while emptying this data structure.
    * @return
    */
  def removeAll(): scala.collection.immutable.Seq[A] = {
    val elems = scala.collection.immutable.Seq.newBuilder[A]
    elems.sizeHint(length)
    while(nonEmpty) {
      elems += removeHeadAssumingNonEmpty()
    }
    elems.result()
  }

  /**
    * Removes all elements from this collection and returns the elements in reverse while emptying this data structure.
    * @return
    */
  def removeAllReverse(): scala.collection.immutable.Seq[A] = {
    val elems = scala.collection.immutable.Seq.newBuilder[A]
    elems.sizeHint(length)
    while(nonEmpty) {
      elems += removeLastAssumingNonEmpty()
    }
    elems.result()
  }

  /**
    * Returns and removes all elements from the left of this queue which satisfy the given predicate
    *
    *  @param f   the predicate used for choosing elements
    *  @return
    */
  def removeHeadWhile(f: A => Boolean): scala.collection.immutable.Seq[A] = {
    val elems = scala.collection.immutable.Seq.newBuilder[A]
    while(headOption.exists(f)) {
      elems += removeHeadAssumingNonEmpty()
    }
    elems.result()
  }

  /**
    * Returns and removes all elements from the right of this queue which satisfy the given predicate
    *
    *  @param f   the predicate used for choosing elements
    *  @return
    */
  def removeLastWhile(f: A => Boolean): scala.collection.immutable.Seq[A] = {
    val elems = scala.collection.immutable.Seq.newBuilder[A]
    while(lastOption.exists(f)) {
      elems += removeLastAssumingNonEmpty()
    }
    elems.result()
  }

  /** Returns the first element which satisfies the given predicate after or at some start index
    * and removes this element from the collections
    *
    *  @param p   the predicate used for choosing the first element
    *  @param from the start index
    *  @return the first element of the queue for which p yields true
    */
  def removeFirst(p: A => Boolean, from: Int = 0): Option[A] = {
    val i = indexWhere(p, from)
    if (i < 0) None else Some(remove(i))
  }

  /** Returns all elements in this collection which satisfy the given predicate
    * and removes those elements from this collections.
    *
    *  @param p   the predicate used for choosing elements
    *  @return    a sequence of all elements in the queue for which
    *             p yields true.
    */
  def removeAll(p: A => Boolean): scala.collection.immutable.Seq[A] = {
    val res = scala.collection.immutable.Seq.newBuilder[A]
    var i, j = 0
    while (i < size) {
      if (p(this(i))) {
        res += this(i)
      } else {
        if (i != j) {
          this(j) = this(i)
        }
        j += 1
      }
      i += 1
    }
    if (i != j) takeInPlace(j)
    res.result()
  }

  /** Ensures the internal array can hold at least `hint` elements. */
  def ensureSize(hint: Int): Unit = if (hint > array.length) resize(growthCapacity(hint))

  def length = len

  override def isEmpty = len == 0

  override protected def klone(): ArrayDeque[A] = {
    val res = new ArrayDeque[A](array.clone(), start = 0, end = 0)
    res.start = start
    res.len = len
    res
  }

  override def iterableFactory: SeqFactory[ArrayDeque] = ArrayDeque

  /**
    * Note: This does not actually resize the internal representation.
    * See clearAndShrink if you want to also resize internally
    */
  def clear(): Unit = {
    if (nonEmpty) {
      clearSlots(0, len)
      start = 0
      len = 0
    }
  }

  /**
    * Clears this buffer and shrinks to @param size
    *
    * @param size
    * @return
    */
  def clearAndShrink(size: Int = ArrayDeque.DefaultInitialSize): this.type = {
    setArray(ArrayDeque.alloc(size), 0)
    this
  }

  protected def ofArray(array: Array[AnyRef | Null], end: Int): ArrayDeque[A] =
    new ArrayDeque[A](array, start = 0, end)

  override def copyToArray[B >: A](dest: Array[B], destStart: Int, len: Int): Int = {
    val copied = IterableOnce.elemsToCopyToArray(length, dest.length, destStart, len)
    if (copied > 0) {
      copySliceToArray(srcStart = 0, dest = dest, destStart = destStart, maxItems = len)
    }
    copied
  }

  override def toArray[B >: A: ClassTag]: Array[B] =
    copySliceToArray(srcStart = 0, dest = new Array[B](length), destStart = 0, maxItems = length)

  /**
    * Trims the capacity of this ArrayDeque's instance to be the current size
    */
  def trimToSize(): Unit = if (len < array.length) resize(len)

  // Slot of element `idx`
  @inline protected def start_+(idx: Int) = (start + idx) & (array.length - 1)
  @inline private def start_-(idx: Int) = (start - idx) & (array.length - 1)

  // Assumes that 0 <= len < array.length!
  @inline private def shouldShrink(len: Int) = {
    // To avoid allocation churn, only shrink when the array is large and would at least halve
    array.length > ArrayDeque.StableSize && fitsInHalf(len)
  }

  // Assumes that 0 <= len.
  @inline private def canShrink(len: Int) = {
    array.length > ArrayDeque.DefaultInitialSize && fitsInHalf(len)
  }

  // Whether `len` elements and room to grow by half fit in half the array, without overflowing for large `len`
  @inline private def fitsInHalf(len: Int) = len <= (array.length >> 1) - (len >> 1)

  // Leaves room to grow by half, so that shrinking again needs a substantial number of removals
  @inline private def shrunkCapacity(len: Int) = Math.max(len + (len >> 1), ArrayDeque.DefaultInitialSize)

  private def shrinkIfSparse(): Unit = if (canShrink(len)) resize(growthCapacity(shrunkCapacity(len)))

  @inline private def _get(idx: Int): A = array(start_+(idx)).asInstanceOf[A]

  @inline private def _set(idx: Int, elem: A) = array(start_+(idx)) = elem.asInstanceOf[AnyRef]

  // Moves `count` elements from index `from` to index `to`; the ranges may overlap.
  // Indices are relative to `start` and must stay below `array.length`.
  @inline private def moveElems(from: Int, to: Int, count: Int): Unit = {
    val cap = array.length
    if (to > from) { // Copy back to front, in chunks that do not wrap around in source or destination
      var n = count
      while (n > 0) {
        val src = start_+(from + n - 1)
        val dst = start_+(to + n - 1)
        val chunk = Math.min(n, Math.min(src, dst) + 1)
        System.arraycopy(array, src - chunk + 1, array, dst - chunk + 1, chunk)
        n -= chunk
      }
    } else if (to < from) {
      var done = 0
      while (done < count) {
        val src = start_+(from + done)
        val dst = start_+(to + done)
        val chunk = Math.min(count - done, cap - Math.max(src, dst))
        System.arraycopy(array, src, array, dst, chunk)
        done += chunk
      }
    }
  }

  // Writes `count` elements of `it` to the slots from `pos` on
  private def copyFromIterator(it: Iterator[A]^, pos: Int, count: Int): Unit =
    if (count <= array.length - pos) it.copyToArray(array.asInstanceOf[Array[A]], pos, count)
    else { // An iterator may not be used after `copyToArray`, so a range that wraps around is filled one by one
      var p = pos
      var i = 0
      while (i < count) {
        array(p) = it.next().asInstanceOf[AnyRef]
        p += 1
        if (p == array.length) p = 0
        i += 1
      }
    }

  // Nulls out `count` slots from index `from` (relative to `start`), so that removed elements can be collected
  @inline private def clearSlots(from: Int, count: Int): Unit = {
    val pos = start_+(from)
    val first = Math.min(count, array.length - pos)
    java.util.Arrays.fill(array, pos, pos + first, null)
    if (first < count) java.util.Arrays.fill(array, 0, count - first, null)
  }

  private def setArray(array: Array[AnyRef | Null], len: Int): Unit = {
    this.array = array
    this.start = 0
    this.len = len
  }

  @inline private def isPowerOfTwo(capacity: Int) = (capacity & (capacity - 1)) == 0

  // At least `min` and `DefaultInitialSize` (`alloc` rounds it up to a power of two)
  private def growthCapacity(min: Int): Int = Math.max(min, ArrayDeque.DefaultInitialSize)

  // Assumes that `len <= capacity`.
  private def resize(capacity: Int): Unit =
    setArray(copySliceToArray(srcStart = 0, dest = ArrayDeque.alloc(capacity), destStart = 0, maxItems = len), len)

  @nowarn("""cat=deprecation&origin=scala\.collection\.Iterable\.stringPrefix""")
  override protected def stringPrefix = "ArrayDeque"
}

/**
  * $factoryInfo
  * @define coll array deque
  * @define Coll `ArrayDeque`
  */
@SerialVersionUID(3L)
object ArrayDeque extends StrictOptimizedSeqFactory[ArrayDeque] {

  def from[B](coll: collection.IterableOnce[B]^): ArrayDeque[B] = {
    val s = coll.knownSize
    if (s >= 0) {
      val array = alloc(s)
      val actual = IterableOnce.copyElemsToArray(coll, array.asInstanceOf[Array[Any]])
      if (actual != s) throw new IllegalStateException(s"Copied $actual of $s")
      new ArrayDeque[B](array, start = 0, end = s)
    } else new ArrayDeque[B]() ++= coll
  }

  def newBuilder[A]: Builder[A, ArrayDeque[A]] =
    new GrowableBuilder[A, ArrayDeque[A]](empty) {
      override def sizeHint(size: Int): Unit = {
        elems.ensureSize(size)
      }
    }

  def empty[A]: ArrayDeque[A] = new ArrayDeque[A]()

  final val DefaultInitialSize = 16

  /**
    * We try to not repeatedly resize arrays smaller than this
    */
  private[ArrayDeque] final val StableSize = 128

  // The largest power-of-two array
  private[ArrayDeque] final val MaxRingCapacity = 1 << 30

  /** Allocates an array whose length is the smallest power of two of at least `len`, and at least 1. */
  private[mutable] def alloc(len: Int) = {
    require(len >= 0, s"Non-negative array size required")
    require(len <= MaxRingCapacity, s"ArrayDeque too big - cannot allocate ArrayDeque of length $len")
    new Array[AnyRef | Null](if (len <= 1) 1 else Integer.highestOneBit(len - 1) << 1)
  }
}

transparent trait ArrayDequeOps[A, +CC[_] <: caps.Pure, +C <: AnyRef] extends StrictOptimizedSeqOps[A, CC, C] {
  protected def array: Array[AnyRef | Null]

  final override def clone(): C = klone()

  protected def klone(): C

  protected def ofArray(array: Array[AnyRef | Null], end: Int): C

  protected def start_+(idx: Int): Int

  @inline protected final def requireBounds(idx: Int, until: Int = length): Unit =
    if (idx < 0 || idx >= until)
      throw CommonErrors.indexOutOfBounds(index = idx, max = until - 1)

  /** This is a more general version of copyToArray - this also accepts a srcStart unlike copyToArray
   *  This copies maxItems elements from this collections srcStart to dest's destStart
   *  If we reach the end of either collection before we could copy maxItems, we simply stop copying
   *
   *  @param dest
   *  @param srcStart
   *  @param destStart
   *  @param maxItems
   *  @return the `dest` array, after the copied elements have been written into it
   */
  def copySliceToArray(srcStart: Int, dest: Array[?], destStart: Int, maxItems: Int): dest.type = {
    requireBounds(destStart, dest.length+1)
    val toCopy = Math.min(maxItems, Math.min(length - srcStart, dest.length - destStart))
    if (toCopy > 0) {
      requireBounds(srcStart)
      val startIdx = start_+(srcStart)
      val block1 = Math.min(toCopy, array.length - startIdx)
      Array.copy(src = array, srcPos = startIdx, dest = dest, destPos = destStart, length = block1)
      val block2 = toCopy - block1
      if (block2 > 0) Array.copy(src = array, srcPos = 0, dest = dest, destPos = destStart + block1, length = block2)
    }
    dest
  }

  override def reverse: C = {
    val n = length
    val arr = ArrayDeque.alloc(n)
    var i = 0
    while(i < n) {
      arr(i) = this(n - i - 1).asInstanceOf[AnyRef]
      i += 1
    }
    ofArray(arr, n)
  }

  override def slice(from: Int, until: Int): C = {
    val n = length
    val left = Math.max(0, Math.min(n, from))
    val right = Math.max(0, Math.min(n, until))
    val len = right - left
    if (len <= 0) {
      empty
    } else if (len >= n) {
      klone()
    } else {
      val array2 = copySliceToArray(srcStart = left, dest = ArrayDeque.alloc(len), destStart = 0, maxItems = len)
      ofArray(array2, len)
    }
  }

  override def sliding(@deprecatedName("window") size: Int, step: Int): Iterator[C] =
    super.sliding(size = size, step = step)

  override def grouped(n: Int): Iterator[C] = sliding(n, n)
}
