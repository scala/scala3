package scala

import language.experimental.captureChecking
import annotation.{showAsInfix, targetName}
import compiletime.*
import compiletime.ops.int.*
import quoted.{Expr, Quotes, Varargs}

/** Tuple of arbitrary arity. */
sealed trait Tuple extends Product {
  import Tuple.*

  /** Creates a copy of this tuple as an Array. */
  inline def toArray: Array[Object] =
    runtime.Tuples.toArray(this)

  /** Creates a copy of this tuple as a List. */
  inline def toList: List[Union[this.type]] =
    this.productIterator.toList
      .asInstanceOf[List[Union[this.type]]]

  /** Creates a copy of this tuple as an IArray. */
  inline def toIArray: IArray[Object] =
    runtime.Tuples.toIArray(this)

  /** Returns a copy of `this` tuple with an element appended. */
  inline def :* [This >: this.type <: Tuple, L] (x: L): This :* L =
    runtime.Tuples.append(x, this).asInstanceOf[This :* L]

  /** Returns a new tuple by prepending the element to `this` tuple.
   *  This operation is O(this.size)
   */
  inline def *: [H, This >: this.type <: Tuple] (x: H): H *: This =
    runtime.Tuples.cons(x, this).asInstanceOf[H *: This]

  /** Gets the i-th element of this tuple.
   *  Equivalent to productElement but with a precise return type.
   *
   *  @tparam This the exact type of this tuple
   *  @param n the zero-based index of the element to retrieve
   *  @return the element at position `n`, with its precise static type `Elem[This, n.type]`
   */
  inline def apply[This >: this.type <: Tuple](n: Int): Elem[This, n.type] =
    runtime.Tuples.apply(this, n).asInstanceOf[Elem[This, n.type]]

  /** Gets the head of this tuple.
   *
   *  @tparam This the exact type of this tuple
   *  @return the first element of this tuple, with its precise static type `Head[This]`
   */
  inline def head[This >: this.type <: Tuple]: Head[This] =
    runtime.Tuples.apply(this, 0).asInstanceOf[Head[This]]

  /** Gets the initial part of the tuple without its last element.
   *
   *  @tparam This the exact type of this tuple
   *  @return a new tuple containing all elements of this tuple except the last one
   */
  inline def init[This >: this.type <: Tuple]: Init[This] =
    runtime.Tuples.init(this).asInstanceOf[Init[This]]

  /** Gets the last of this tuple.
   *
   *  @tparam This the exact type of this tuple
   *  @return the last element of this tuple, with its precise static type `Last[This]`
   */
  inline def last[This >: this.type <: Tuple]: Last[This] =
    runtime.Tuples.last(this).asInstanceOf[Last[This]]

  /** Gets the tail of this tuple.
   *  This operation is O(this.size)
   *
   *  @tparam This the exact type of this tuple
   *  @return a new tuple containing all elements of this tuple except the first one
   */
  inline def tail[This >: this.type <: Tuple]: Tail[This] =
    runtime.Tuples.tail(this).asInstanceOf[Tail[This]]

  /** Returns a new tuple by concatenating `this` tuple with `that` tuple.
   *  This operation is O(this.size + that.size)
   *
   *  @tparam This the exact type of this tuple
   *  @param that the tuple to append to this tuple
   */
  inline def ++ [This >: this.type <: Tuple](that: Tuple): This ++ that.type =
    runtime.Tuples.concat(this, that).asInstanceOf[This ++ that.type]

  /** Returns the size (or arity) of the tuple.
   *
   *  @tparam This the exact type of this tuple
   *  @return the arity of this tuple, returned as an `Int` whose precise static type is the singleton `Size[This]`
   */
  inline def size[This >: this.type <: Tuple]: Size[This] =
    runtime.Tuples.size(this).asInstanceOf[Size[This]]

  /** Given two tuples, `(a1, ..., an)` and `(b1, ..., bn)`, returns a tuple
   *  `((a1, b1), ..., (an, bn))`. If the two tuples have different sizes,
   *  the extra elements of the larger tuple will be disregarded.
   *  The result is typed as `((A1, B1), ..., (An, Bn))` if at least one of the
   *  tuple types has a `EmptyTuple` tail. Otherwise the result type is
   *  `(A1, B1) *: ... *: (Ai, Bi) *: Tuple`
   *
   *  @tparam This the exact type of this tuple
   *  @tparam T2 the type of the other tuple to zip with
   *  @param t2 the tuple to zip with this tuple
   *  @return a tuple of pairs formed from corresponding elements of this tuple and `t2`, truncated to the length of the shorter tuple
   */
  inline def zip[This >: this.type <: Tuple, T2 <: Tuple](t2: T2): Zip[This, T2] =
    runtime.Tuples.zip(this, t2).asInstanceOf[Zip[This, T2]]

  /** Called on a tuple `(a1, ..., an)`, returns a new tuple `(f(a1), ..., f(an))`.
   *  The result is typed as `(F[A1], ..., F[An])` if the tuple type is fully known.
   *  Otherwise the result type is `F[A1] *: Tuple`.
   *
   *  @tparam F the type constructor applied to each element type
   *  @param f the polymorphic function to apply to each element, mapping a value of type `t` to a value of type `F[t]`
   *  @return a new tuple containing the result of applying `f` to each element of this tuple
   */
  inline def map[F[_]](f: [t] -> t -> F[t]): Map[this.type, F] =
    runtime.Tuples.map(this, f).asInstanceOf[Map[this.type, F]]

  /** Given a tuple `(a1, ..., am)`, returns the tuple `(a1, ..., an)` consisting
   *  of its first n elements.
   *
   *  @tparam This the exact type of this tuple
   *  @param n the number of elements to take from the beginning
   *  @return a tuple containing the first `n` elements of this tuple
   */
  inline def take[This >: this.type <: Tuple](n: Int): Take[This, n.type] =
    runtime.Tuples.take(this, n).asInstanceOf[Take[This, n.type]]

  /** Given a tuple `(a1, ..., am)`, returns the tuple `(an+1, ..., am)` consisting
   *  all its elements except the first n ones.
   *
   *  @tparam This the exact type of this tuple
   *  @param n the number of elements to drop from the beginning
   *  @return a tuple containing all elements of this tuple after the first `n` elements
   */
  inline def drop[This >: this.type <: Tuple](n: Int): Drop[This, n.type] =
    runtime.Tuples.drop(this, n).asInstanceOf[Drop[This, n.type]]

  /** Given a tuple `(a1, ..., am)`, returns a pair of the tuple `(a1, ..., an)`
   *  consisting of the first n elements, and the tuple `(an+1, ..., am)` consisting
   *  of the remaining elements.
   *
   *  @tparam This the exact type of this tuple
   *  @param n the number of elements in the first part of the split
   *  @return a pair of tuples, the first containing the first `n` elements of this tuple, and the second containing the remaining elements
   */
  inline def splitAt[This >: this.type <: Tuple](n: Int): Split[This, n.type] =
    runtime.Tuples.splitAt(this, n).asInstanceOf[Split[This, n.type]]

  /** Given a tuple `(a1, ..., am)`, returns the reversed tuple `(am, ..., a1)`
   *  consisting all its elements.
   *
   *  @tparam This the exact type of this tuple
   *  @return a new tuple containing the elements of this tuple in reverse order
   */
  inline def reverse[This >: this.type <: Tuple]: Reverse[This] =
    runtime.Tuples.reverse(this).asInstanceOf[Reverse[This]]
}

object Tuple {

  /** Type of a tuple with an element appended. */
  type Append[X <: Tuple, Y] <: NonEmptyTuple = X match {
    case EmptyTuple => Y *: EmptyTuple
    case x *: xs => x *: Append[xs, Y]
  }

  /** An infix shorthand for `Append[X, Y]`. */
  infix type :*[X <: Tuple, Y] = Append[X, Y]

  /** Type of the head of a tuple. */
  type Head[X <: Tuple] = X match {
    case x *: _ => x
  }

  /** Type of the initial part of the tuple without its last element. */
  type Init[X <: Tuple] <: Tuple = X match {
    case _ *: EmptyTuple => EmptyTuple
    case x *: xs =>
      x *: Init[xs]
  }

  /** Type of the tail of a tuple. */
  type Tail[X <: Tuple] <: Tuple = X match {
    case _ *: xs => xs
  }

  /** Type of the last element of a tuple. */
  type Last[X <: Tuple] = X match {
    case x *: EmptyTuple => x
    case _ *: xs => Last[xs]
  }

  /** Type of the concatenation of two tuples. */
  type Concat[X <: Tuple, +Y <: Tuple] <: Tuple = X match {
    case EmptyTuple => Y
    case x1 *: xs1 => x1 *: Concat[xs1, Y]
  }

  /** An infix shorthand for `Concat[X, Y]`. */
  infix type ++[X <: Tuple, +Y <: Tuple] = Concat[X, Y]

  /** Type of the element at position N in the tuple X. */
  type Elem[X <: Tuple, N <: Int] = X match {
    case x *: xs =>
      N match {
        case 0 => x
        case S[n1] => Elem[xs, n1]
      }
  }

  /** Literal constant Int size of a tuple. */
  type Size[X <: Tuple] <: Int = X match {
    case EmptyTuple => 0
    case x *: xs => S[Size[xs]]
  }

  /** Folds a tuple `(T1, ..., Tn)` into `F[T1, F[... F[Tn, Z]...]]]`. */
  type Fold[Tup <: Tuple, Z, F[_, _]] = Tup match
    case EmptyTuple => Z
    case h *: t => F[h, Fold[t, Z, F]]

  /** Converts a tuple `(T1, ..., Tn)` to `(F[T1], ..., F[Tn])`. */
  type Map[Tup <: Tuple, F[_ <: Union[Tup]]] <: Tuple = Tup match {
    case EmptyTuple => EmptyTuple
    case h *: t => F[h] *: Map[t, F]
  }

  /** Converts a tuple `(T1, ..., Tn)` to a flattened `(..F[T1], ..., ..F[Tn])`. */
  type FlatMap[Tup <: Tuple, F[_ <: Union[Tup]] <: Tuple] <: Tuple = Tup match {
    case EmptyTuple => EmptyTuple
    case h *: t => Concat[F[h], FlatMap[t, F]]
  }

  /** Filters out those members of the tuple for which the predicate `P` returns `false`.
   *  A predicate `P[X]` is a type that can be either `true` or `false`. For example:
   *  ```scala
   *  type IsString[x] <: Boolean = x match {
   *    case String => true
   *    case _ => false
   *  }
   *  summon[Tuple.Filter[(1, "foo", 2, "bar"), IsString] =:= ("foo", "bar")]
   *  ```
   *  @syntax markdown
   */
  type Filter[Tup <: Tuple, P[_ <: Union[Tup]] <: Boolean] <: Tuple = Tup match {
    case EmptyTuple => EmptyTuple
    case h *: t => P[h] match {
      case true => h *: Filter[t, P]
      case false => Filter[t, P]
    }
  }

  /** Given two tuples, `A1 *: ... *: An * At` and `B1 *: ... *: Bn *: Bt`
   *  where at least one of `At` or `Bt` is `EmptyTuple`,
   *  returns the tuple type `(A1, B1) *: ... *: (An, Bn) *: EmptyTuple`.
   */
  type Zip[T1 <: Tuple, T2 <: Tuple] <: Tuple = (T1, T2) match {
    case (h1 *: t1, h2 *: t2) => (h1, h2) *: Zip[t1, t2]
    case _ => EmptyTuple
  }

  /** Converts a tuple `(F[T1], ..., F[Tn])` to `(T1,  ... Tn)`. */
  type InverseMap[X <: Tuple, F[_]] <: Tuple = X match {
    case F[x] *: t => x *: InverseMap[t, F]
    case EmptyTuple => EmptyTuple
  }

  /** Implicit evidence. IsMappedBy[F][X] is present in the implicit scope iff
   *  X is a tuple for which each element's type is constructed via `F`. E.g.
   *  (F[A1], ..., F[An]), but not `(F[A1], B2, ..., F[An])` where B2 does not
   *  have the shape of `F[A]`.
   */
  type IsMappedBy[F[_]] = [X <: Tuple] =>> X =:= Map[InverseMap[X, F], F]

  /** Type of the reversed tuple. */
  type Reverse[X <: Tuple] = ReverseOnto[X, EmptyTuple]

  /** Prepends all elements of a tuple in reverse order onto the other tuple. */
  type ReverseOnto[From <: Tuple, +To <: Tuple] <: Tuple = From match
    case x *: xs => ReverseOnto[xs, x *: To]
    case EmptyTuple => To

  /** Transforms a tuple `(T1, ..., Tn)` into `(T1, ..., Ti)`. */
  type Take[T <: Tuple, N <: Int] <: Tuple = N match {
    case 0 => EmptyTuple
    case S[n1] => T match {
      case EmptyTuple => EmptyTuple
      case x *: xs => x *: Take[xs, n1]
    }
  }

  /** Transforms a tuple `(T1, ..., Tn)` into `(Ti+1, ..., Tn)`. */
  type Drop[T <: Tuple, N <: Int] <: Tuple = N match {
    case 0 => T
    case S[n1] => T match {
      case EmptyTuple => EmptyTuple
      case x *: xs => Drop[xs, n1]
    }
  }

  /** Splits a tuple (T1, ..., Tn) into a pair of two tuples `(T1, ..., Ti)` and
   *  `(Ti+1, ..., Tn)`.
   */
  type Split[T <: Tuple, N <: Int] = (Take[T, N], Drop[T, N])

  /** Given a tuple `(T1, ..., Tn)`, returns a union of its
   *  member types: `T1 | ... | Tn`. Returns `Nothing` if the tuple is empty.
   */
  type Union[T <: Tuple] = Fold[T, Nothing, [x, y] =>> x | y]

  /** A type level Boolean indicating whether the tuple `X` has an element
   *  that matches `Y`.
   *  @pre  The elements of `X` are assumed to be singleton types
   */
  type Contains[X <: Tuple, Y] <: Boolean = X match
    case Y *: _ => true
    case _ *: xs => Contains[xs, Y]
    case EmptyTuple => false

  /** A type level Boolean indicating whether the type `Y` contains
   *  none of the elements of `X`.
   *  @pre  The elements of `X` and `Y` are assumed to be singleton types
   */
  type Disjoint[X <: Tuple, Y <: Tuple] <: Boolean = X match
    case x *: xs => Contains[Y, x] match
      case true => false
      case false => Disjoint[xs, Y]
    case EmptyTuple => true

  /** Empty tuple. */
  def apply(): EmptyTuple = EmptyTuple

  /** Tuple with one element.
   *
   *  @tparam T the type of the element
   *  @param x the single element of the tuple
   *  @return a `Tuple1` containing `x` as its only element
   */
  def apply[T](x: T): T *: EmptyTuple = Tuple1(x)

  /** Tuple with 2 elements. */
  inline def apply[T1, T2](x1: T1, x2: T2): (T1, T2) = (x1, x2)

  /** Tuple with 3 elements. */
  inline def apply[T1, T2, T3](x1: T1, x2: T2, x3: T3): (T1, T2, T3) = (x1, x2, x3)

  /** Tuple with 4 elements. */
  inline def apply[T1, T2, T3, T4](x1: T1, x2: T2, x3: T3, x4: T4): (T1, T2, T3, T4) = (x1, x2, x3, x4)

  /** Tuple with 5 elements. */
  inline def apply[T1, T2, T3, T4, T5](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5): (T1, T2, T3, T4, T5) = (x1, x2, x3, x4, x5)

  /** Tuple with 6 elements. */
  inline def apply[T1, T2, T3, T4, T5, T6](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5, x6: T6): (T1, T2, T3, T4, T5, T6) = (x1, x2, x3, x4, x5, x6)

  /** Tuple with 7 elements. */
  inline def apply[T1, T2, T3, T4, T5, T6, T7](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5, x6: T6, x7: T7): (T1, T2, T3, T4, T5, T6, T7) = (x1, x2, x3, x4, x5, x6, x7)

  /** Tuple with 8 elements. */
  inline def apply[T1, T2, T3, T4, T5, T6, T7, T8](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5, x6: T6, x7: T7, x8: T8): (T1, T2, T3, T4, T5, T6, T7, T8) = (x1, x2, x3, x4, x5, x6, x7, x8)

  /** Tuple with 9 elements. */
  inline def apply[T1, T2, T3, T4, T5, T6, T7, T8, T9](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5, x6: T6, x7: T7, x8: T8, x9: T9): (T1, T2, T3, T4, T5, T6, T7, T8, T9) = (x1, x2, x3, x4, x5, x6, x7, x8, x9)

  /** Tuple with 10 elements. */
  inline def apply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5, x6: T6, x7: T7, x8: T8, x9: T9, x10: T10): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10) = (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10)

  /** Tuple with 11 elements. */
  inline def apply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5, x6: T6, x7: T7, x8: T8, x9: T9, x10: T10, x11: T11): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11) = (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11)

  /** Tuple with 12 elements. */
  inline def apply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5, x6: T6, x7: T7, x8: T8, x9: T9, x10: T10, x11: T11, x12: T12): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12) = (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12)

  /** Tuple with 13 elements. */
  inline def apply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5, x6: T6, x7: T7, x8: T8, x9: T9, x10: T10, x11: T11, x12: T12, x13: T13): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13) = (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13)

  /** Tuple with 14 elements. */
  inline def apply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5, x6: T6, x7: T7, x8: T8, x9: T9, x10: T10, x11: T11, x12: T12, x13: T13, x14: T14): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14) = (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14)

  /** Tuple with 15 elements. */
  inline def apply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5, x6: T6, x7: T7, x8: T8, x9: T9, x10: T10, x11: T11, x12: T12, x13: T13, x14: T14, x15: T15): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15) = (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15)

  /** Tuple with 16 elements. */
  inline def apply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5, x6: T6, x7: T7, x8: T8, x9: T9, x10: T10, x11: T11, x12: T12, x13: T13, x14: T14, x15: T15, x16: T16): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16) = (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15, x16)

  /** Tuple with 17 elements. */
  inline def apply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5, x6: T6, x7: T7, x8: T8, x9: T9, x10: T10, x11: T11, x12: T12, x13: T13, x14: T14, x15: T15, x16: T16, x17: T17): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17) = (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15, x16, x17)

  /** Tuple with 18 elements. */
  inline def apply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5, x6: T6, x7: T7, x8: T8, x9: T9, x10: T10, x11: T11, x12: T12, x13: T13, x14: T14, x15: T15, x16: T16, x17: T17, x18: T18): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18) = (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15, x16, x17, x18)

  /** Tuple with 19 elements. */
  inline def apply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5, x6: T6, x7: T7, x8: T8, x9: T9, x10: T10, x11: T11, x12: T12, x13: T13, x14: T14, x15: T15, x16: T16, x17: T17, x18: T18, x19: T19): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19) = (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15, x16, x17, x18, x19)

  /** Tuple with 20 elements. */
  inline def apply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5, x6: T6, x7: T7, x8: T8, x9: T9, x10: T10, x11: T11, x12: T12, x13: T13, x14: T14, x15: T15, x16: T16, x17: T17, x18: T18, x19: T19, x20: T20): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20) = (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15, x16, x17, x18, x19, x20)

  /** Tuple with 21 elements. */
  inline def apply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5, x6: T6, x7: T7, x8: T8, x9: T9, x10: T10, x11: T11, x12: T12, x13: T13, x14: T14, x15: T15, x16: T16, x17: T17, x18: T18, x19: T19, x20: T20, x21: T21): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21) = (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15, x16, x17, x18, x19, x20, x21)

  /** Tuple with 22 elements. */
  inline def apply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21, T22](x1: T1, x2: T2, x3: T3, x4: T4, x5: T5, x6: T6, x7: T7, x8: T8, x9: T9, x10: T10, x11: T11, x12: T12, x13: T13, x14: T14, x15: T15, x16: T16, x17: T17, x18: T18, x19: T19, x20: T20, x21: T21, x22: T22): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21, T22) = (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15, x16, x17, x18, x19, x20, x21, x22)

  /** Tuple with more than 22 elements.
   *
   *  The element types are the types of the arguments, widened: `Tuple(1, "a", ...)` has elements
   *  of type `Int` and `String`, and `Tuple(if c then 1 else 2, ...)` a first element of type `Int`.
   *  Unlike with the overloads for up to 22 elements, the expected type is not used to infer them.
   *
   *  Example:
   *  ```
   *  Tuple(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23)
   *  ```
   */
  transparent inline def apply(inline args: Any*): Tuple = ${ applyImpl('args) }

  private def applyImpl(args: Expr[Seq[Any]])(using quotes: Quotes): Expr[Tuple] =
    import quotes.reflect.*
    args match
      case Varargs(elements) =>
        // Widen singletons, also in unions, as type inference does for `(x1, ..., xn)`:
        // `1`, `"a"` and `1 | 2` are widened to `Int`, `String` and `Int`.
        def widen(tp: TypeRepr): TypeRepr = tp.widen match
          case OrType(left, right) =>
            val (l, r) = (widen(left), widen(right))
            if l <:< r then r else if r <:< l then l else OrType(l, r)
          case tp1 => tp1
        val widened = elements.map: elem =>
          val term = elem.asTerm
          Typed(term, Inferred(widen(term.tpe))).asExpr
        Expr.ofTupleFromSeq(widened)
      case _ => report.errorAndAbort("Expected literal varargs")

  /** Matches an empty tuple.
   *
   *  `unapply` is overloaded for each arity, so to use this extractor as a function, give its type:
   *  `val f: EmptyTuple => true = Tuple.unapply`, or `Tuple.unapply(_: EmptyTuple)`.
   *
   *  @param x the empty tuple to match
   *  @return `true`, indicating a successful match against the empty tuple
   */
  def unapply(x: EmptyTuple): true = true

  // These overloads cannot be replaced by a generic `unapply[T <: Tuple](x: T): x.type`.
  // Such an extractor is selected for an abstract `Tuple`, whose product shape is not
  // statically known. This prevents selection of `unapplySeq` for arities above 22.
  /** Matches a 1-tuple, extracting its element. */
  @targetName("unapply1")
  def unapply[T1](x: Tuple1[T1]): Tuple1[T1] = x

  /** Matches a 2-tuple, extracting its elements. */
  @targetName("unapply2")
  def unapply[T1, T2](x: (T1, T2)): (T1, T2) = x

  /** Matches a 3-tuple, extracting its elements. */
  @targetName("unapply3")
  def unapply[T1, T2, T3](x: (T1, T2, T3)): (T1, T2, T3) = x

  /** Matches a 4-tuple, extracting its elements. */
  @targetName("unapply4")
  def unapply[T1, T2, T3, T4](x: (T1, T2, T3, T4)): (T1, T2, T3, T4) = x

  /** Matches a 5-tuple, extracting its elements. */
  @targetName("unapply5")
  def unapply[T1, T2, T3, T4, T5](x: (T1, T2, T3, T4, T5)): (T1, T2, T3, T4, T5) = x

  /** Matches a 6-tuple, extracting its elements. */
  @targetName("unapply6")
  def unapply[T1, T2, T3, T4, T5, T6](x: (T1, T2, T3, T4, T5, T6)): (T1, T2, T3, T4, T5, T6) = x

  /** Matches a 7-tuple, extracting its elements. */
  @targetName("unapply7")
  def unapply[T1, T2, T3, T4, T5, T6, T7](x: (T1, T2, T3, T4, T5, T6, T7)): (T1, T2, T3, T4, T5, T6, T7) = x

  /** Matches an 8-tuple, extracting its elements. */
  @targetName("unapply8")
  def unapply[T1, T2, T3, T4, T5, T6, T7, T8](x: (T1, T2, T3, T4, T5, T6, T7, T8)): (T1, T2, T3, T4, T5, T6, T7, T8) = x

  /** Matches a 9-tuple, extracting its elements. */
  @targetName("unapply9")
  def unapply[T1, T2, T3, T4, T5, T6, T7, T8, T9](x: (T1, T2, T3, T4, T5, T6, T7, T8, T9)): (T1, T2, T3, T4, T5, T6, T7, T8, T9) = x

  /** Matches a 10-tuple, extracting its elements. */
  @targetName("unapply10")
  def unapply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10](x: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10)): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10) = x

  /** Matches an 11-tuple, extracting its elements. */
  @targetName("unapply11")
  def unapply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11](x: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11)): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11) = x

  /** Matches a 12-tuple, extracting its elements. */
  @targetName("unapply12")
  def unapply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12](x: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12)): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12) = x

  /** Matches a 13-tuple, extracting its elements. */
  @targetName("unapply13")
  def unapply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13](x: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13)): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13) = x

  /** Matches a 14-tuple, extracting its elements. */
  @targetName("unapply14")
  def unapply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14](x: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14)): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14) = x

  /** Matches a 15-tuple, extracting its elements. */
  @targetName("unapply15")
  def unapply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15](x: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15)): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15) = x

  /** Matches a 16-tuple, extracting its elements. */
  @targetName("unapply16")
  def unapply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16](x: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16)): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16) = x

  /** Matches a 17-tuple, extracting its elements. */
  @targetName("unapply17")
  def unapply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17](x: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17)): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17) = x

  /** Matches an 18-tuple, extracting its elements. */
  @targetName("unapply18")
  def unapply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18](x: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18)): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18) = x

  /** Matches a 19-tuple, extracting its elements. */
  @targetName("unapply19")
  def unapply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19](x: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19)): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19) = x

  /** Matches a 20-tuple, extracting its elements. */
  @targetName("unapply20")
  def unapply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20](x: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20)): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20) = x

  /** Matches a 21-tuple, extracting its elements. */
  @targetName("unapply21")
  def unapply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21](x: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21)): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21) = x

  /** Matches a 22-tuple, extracting its elements. */
  @targetName("unapply22")
  def unapply[T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21, T22](x: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21, T22)): (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21, T22) = x

  /** Matches a tuple whose type does not determine its arity, or that has more than
   *  22 elements. The arity is checked at runtime and the elements are extracted as `Any`,
   *  without copying the tuple.
   *
   *  As for the extractors of sequences, the pattern is not checked to be refutable in a
   *  definition: `val Tuple(x, y) = t` with `t: Tuple` compiles without a warning, and
   *  throws a `MatchError` if `t` does not have 2 elements.
   */
  def unapplySeq(x: Tuple): UnapplySeqWrapper = new UnapplySeqWrapper(x)

  /** The elements of a tuple matched by [[unapplySeq]]. */
  final class UnapplySeqWrapper(private val t: Tuple) extends AnyVal {
    def isEmpty: false = false
    def get: UnapplySeqWrapper = this
    def lengthCompare(len: Int): Int = Integer.compare(t.productArity, len)
    def apply(i: Int): Any = t.productElement(i)
    def drop(n: Int): Seq[Any] = toSeq.drop(n)
    def toSeq: Seq[Any] = IArray.genericWrapArray(t.toIArray) // copies the elements
  }

  /** Converts an array into a tuple of unknown arity and types.
   *
   *  @tparam T the element type of the array
   *  @param xs the array to convert into a tuple
   *  @return a tuple whose elements are the elements of `xs` in order
   */
  def fromArray[T](xs: Array[T]): Tuple = {
    val xs2 = xs match {
      case xs: Array[Object] => xs
      case xs => xs.map(_.asInstanceOf[Object])
    }
    runtime.Tuples.fromArray(xs2)
  }

  /** Converts an immutable array into a tuple of unknown arity and types.
   *
   *  @tparam T the element type of the immutable array
   *  @param xs the immutable array to convert into a tuple
   *  @return a tuple whose elements are the elements of `xs` in order
   */
  def fromIArray[T](xs: IArray[T]): Tuple = {
    val xs2: IArray[Object] = xs match {
      case xs: IArray[Object] @unchecked => xs
      case _ =>
        xs.map(_.asInstanceOf[Object])
    }
    runtime.Tuples.fromIArray(xs2)
  }

  /** Converts a Product into a tuple of unknown arity and types.
   *
   *  @param product the product to convert into a tuple
   *  @return a tuple whose elements are the elements of `product` in declaration order
   */
  def fromProduct(product: Product): Tuple =
    runtime.Tuples.fromProduct(product)

  def fromProductTyped[P <: Product](p: P)(using m: scala.deriving.Mirror.ProductOf[P]): m.MirroredElemTypes =
    runtime.Tuples.fromProduct(p).asInstanceOf[m.MirroredElemTypes]

  given canEqualEmptyTuple: CanEqual[EmptyTuple, EmptyTuple] = CanEqual.derived
  given canEqualTuple[H1, T1 <: Tuple, H2, T2 <: Tuple](
    using eqHead: CanEqual[H1, H2], eqTail: CanEqual[T1, T2]
  ): CanEqual[H1 *: T1, H2 *: T2] = CanEqual.derived
}

/** A tuple of 0 elements. */
type EmptyTuple = EmptyTuple.type

/** A tuple of 0 elements. */
case object EmptyTuple extends Tuple {
  override def toString(): String = "()"
}

/** Tuple of arbitrary non-zero arity. */
sealed trait NonEmptyTuple extends Tuple

@showAsInfix
sealed abstract class *:[+H, +T <: Tuple] extends NonEmptyTuple

object *: {
  def unapply[H, T <: Tuple](x: H *: T): (H, T) = (x.head, x.tail)
}
