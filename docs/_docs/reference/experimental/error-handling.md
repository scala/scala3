---
layout: doc-page
title: "Error Handling"
nightlyOf: https://docs.scala-lang.org/scala3/reference/experimental/error-handling.html
---

The language import
```scala
import scala.language.experimental.errorHandling
```
enables a new style of error handling based on maybe types `T?` and `T ? E`. The import is legal only under explicit nulls, i.e. setting `-Yexplicit-nulls` must be on.

## Motivation

When it comes to optionals and error handling, do you prefer safety or convenience? You should not have to choose. After all, that's Scala's motto -- combining safety and convenience in one package.

And yet, in this particular area there are real tradeoffs between the two, and they will only get worse.

Take optional data. You can express the absence of a value with `None` or with `null`. Of course, `null`s are terribly unsafe, so Scala programmers have generally avoided them, with some exceptions: Java interop is one, high-performance code another. But with explicit nulls, the balance shifts. Nulls are now much safer to use, because the type system knows whether a value can be null or not. That puts them closer to `Option` when it comes to safety. And nulls are both more convenient and more efficient than `Option`.

They are more convenient since we don't have to wrap a value with `Some` to make it an `Option`. Say we have a function `f` that takes a parameter `nickname` of type `String` that could be undefined. If `f` was defined like this
```scala
  def f(nickname: Option[String])
```
we'd have to call it with `f(Some("Pete"))`. The `Some` is annoying, since it is clear that `"Pete"` is not `None`, so no ceremonial wrapping should be needed. By contrast, if we define `f` like this
```scala
  def f(nickname: String | Null)
```
then we _can_ call it with just `f("Pete")`. That's not only more convenient, it is also more efficient, since no wrapper is needed.

On the other hand, even with explicit nulls, `T | Null` is not as safe as `Option[T]`. The problem is that `T | Null` is not parametric, which is to say that it does not always produce a type that's different from `T` -- `(String | Null) | Null` is the same as `String | Null`. This is a problem if, for instance, you want to use `null` to signal a missing entry when looking up a value in a map. If `lookup` is defined like this
```scala
  def lookup[Key, Value](m: Map[Key, Value], k: Key): Value | Null
```
and `Value` is instantiated with `String | Null`, then a returned `null` is indistinguishable from a missing entry. In other words, abstractions using `Null` types are leaky and lead to fragile code.

So, even with explicit nulls arriving, there are still good reasons to stick with the parametric types `Option` or `Either`. It's just a shame that these are less convenient and efficient.

But what if we _don't_ have to choose? What if there was a type constructor that is parametric and at the same time just as efficient as, and even more convenient than, unions with `Null`? It turns out that
such a type constructor can be designed, if we assume a bit of support from the compiler. This SIP
explains the details and proposes to add this new type constructor to the Scala language.

## A better type for optional values

Ideally, the construct to express optional values should combine the best aspects of `Option` and union types. Like union types, it should require no ceremonial wrapping in `Some` if the intent is clear, which helps both readability and performance. But like `Option`, it should be parametric. And as an extra bonus, it should provide an easy way to upgrade from legacy code using nulls.

We can achieve this by designing a new type with carefully crafted semantics and  typing rules. Let's call that new type `T?` (pronounced _maybe T_), acting as a replacement for `Option[T]`.

`T?` is used in C#, Kotlin, and other languages to mean essentially `T | Null`. The type described here has a crucial difference that makes it parametric: internally, the maybe type `T?` can be seen as a union of _three_ possible types, `T`, `Null`, and `Valid`.
Even though the actual implementation is different (see below), we can think of it for now
like this:
```scala
  opaque type T? = T | Null | Valid
```
`Valid` is an internal type in `scala.runtime` that can be represented by the following class:
```scala
  class Valid(val elem: Any)
```
`Valid(x)` represents a "valid value", even if the element `x` happens to be `null`. Compared to `Option`, we have the following analogies:
```scala
  null                  None
  Valid(null)           Some(None)
  Valid(Valid(null))    Some(Some(None))
  ...
```
In fact, `Valid` can only wrap elements that are either `null` or other `Valid` instances. But this is not enforced in its type signature, since `Valid` is hidden from user programs anyway. In place of `Valid`, there is a public-facing `Ok` data constructor in the `scala` package that evaluates as follows:
```scala
  Ok(x)     --->     Valid(x)   if x == null or x is a Valid instance
            --->     x          otherwise
```
That is, `Ok(x)` is simply `x`, unless `x` is `null` or some wrapped version of `null`.

To take a maybe type apart, one can use a pattern match, just like for `Option`. `Ok` corresponds to `Some`, and `null` corresponds to `None`.
```scala
  def maybeReverse(s: String?): String? = s match
    case Ok(str) => str.reverse
    case null    => null
```
That pattern match can be compiled to very efficient code.

The representation of maybe types is very similar to [@sjrd](https://github.com/sjrd)'s [unboxed option type](https://github.com/sjrd/scala-unboxed-option). The main differences are that maybe types identify `null` with `None`, and that they allow automatic widening through the following **subtyping and adaptation rules**:

 - `Null <: T?`, for all types `T`
 - `T? <: T | Null`, for all types `T` that are disjoint from `Null` and that are not themselves maybe types.
 - The maybe type constructor is covariant: if `T1 <: T2` then `T1? <: T2?`.
 - An expression of type `T` or `T | Null` is automatically widened to an expected
   type `T?` if `T` is disjoint from `Null` and is not itself a maybe type. `T` is known to be disjoint from `Null` if it is, for instance, a non-nullable class type, a constant type other than `Null`, or a union or intersection of such types. The widening is tried when adapting a term to an expected type, before and independently of the implicit conversions defined in Section 6.26 of the language spec.

Since widening is an adaptation of a term to its expected type and not a subtyping rule, it applies only at the top level of an expected type, and only if that type is itself a maybe type. For instance:
```scala
  def g(nicknames: List[String?]) = ...
  val xs: List[String] = ...
  g(List("a", "b"))  // ok: the elements are widened to String?
  g(xs)              // error: List[String] is not a subtype of List[String?]
```
The same holds for an expected type that is an abstract type with a maybe type as upper bound: a term of type `String` is not widened to a type parameter `U <: String?`.

**Pattern Matching**

We now allow `T?` as a possible result type of `unapply` methods. This means that extractors can be defined without the usual boxing overhead implied by an `Option` result.

**Erasure**

The erasure of `T?` is the erasure of `T` if `T` is a reference type that is disjoint from `Null`, and `Object` otherwise. For instance, the following overloads are possible, since `String` and `List[String]` are concrete types that do not contain `null`:
```scala
  def f(x: String?) = ...
  def f(x: List[String]?) = ...
```
If we replace `?` with `Option`, then the erasure of the two arguments would be the same, and we'd need a `@targetName` annotation on one of the methods.

Conversely, the following overloads would clash:
```scala
  def f[T](x: T?) = ...
  def f[T](x: T) = ...
```
Here, both `T` and `T?` erase to `Object`. On the other hand, the same example written with an `Option` argument would pass:
```scala
  def f[T](x: Option[T]) = ...
  def f[T](x: T) = ...
```

**Evaluation**

 `T?` combines the best aspects of both `Option[T]` and `T | Null`.

 - Like `Option[T]`, it is parametric. If type arguments `A` and `B` are different, then so are `A?` and `B?`.
 - If `T` is known to not contain `null` (i.e. in most cases), it can be widened automatically to `T?`, just like `T | Null`.
 - `T?` is practically as efficient as `T | Null`. For injection, most types are widened automatically, which is free. Even when injection goes through `Ok(t)`, a single type test will in most cases establish that no wrapping is needed. An extra object is created only in the case where we do wrap `null` as a normal value, and this case should be rare. For decomposition, the situation is similar. If the type `T` is known to not contain `null`, decomposition of `T?` amounts to a single comparison with `null`, plus possibly a downcast. Otherwise, we need one additional type test.

Since `T?` is also shorter to write than either `T | Null` or `Option[T]`, there should be a natural tendency to make it the preferred solution for all new code.


## A better type for error handling

`T?` generalizes naturally to a type that's ideal for error handling. It can be seen as a special case of a type `T ? E`, which can also carry additional error information of type `E` for missing values. So `T ? E` (pronounced _maybe T unless E_) would be an alternative to `Either[E, T]`.

To go from values `T` to maybe types `T ? E` and back, we use `Ok` as before. For the error part, which was handled by just `null` for unary maybe types, we now use a new constructor and extractor `Err`. Example:
```scala
  def testPos(x: Int): Int ? String =
    if x >= 0 then x else Err(s"negative $x")

  def usePos(x: Int): Int = testPos(x) match
    case Ok(y) => y
    case Err(s) =>
      log(s)
      0
```
The unary maybe type `T?` is now simply an abbreviation for `T ? Null`, where the error component carries no particular information. One tricky aspect is that there are now two ways to signal an error for a maybe type: `null` and `Err(null)`. The two ways must come down to the same representation. So we make sure in the `Err` constructor that `Err(null) = null`, and in the `Err` extractor that a `null` value matches an `Err(null)` pattern.

The mechanics of all this are a straightforward extension of the scheme for maybe types.

Internally, the maybe type `T ? E` can be seen as a union of four possible types:
```scala
  opaque type T ? E = T | Valid | Null | Fail[E]
```
Here, `Fail` is the type of invalid (error) values. Like `Valid`, it is an internal type in package `scala.runtime`. It can be represented by the following class:
```scala
  class Fail[+E](val elem: E)
```

The `Err` constructor produces `null` if it is given a `null` argument.
```
Err(x)    --->     null      if x == null
          --->     Fail(x)   otherwise
```
The `Err` pattern match goes the other way, producing a `null` error value when matching `null`.

The `Ok` constructor is now defined as follows:
```scala
  Ok(x)     --->    Valid(x)   if x == null or x is a `Valid` or `Fail` instance
            --->    x          otherwise
```

The subtyping and adaptation rules subsume the ones for maybe types. We have additionally:
 - `Null <: T ? E`, if `Null <: E`.
 - The maybe type constructor is also covariant in its error part: if `E1 <: E2` then `T ? E1 <: T ? E2`.
 - An expression of type `T` is automatically widened to an expected
   type `T ? E` if `T` is disjoint from `Null` and is not itself a maybe type.
 - An expression of type `T | Null` is automatically widened to an expected type `T ? E`
   if in addition `E` admits `Null`. The `null` value then represents `Err(null)`.

In terms of the model above, we also have `Fail[E] <: T ? E`. This is not a rule
that user programs can observe, since `Fail` is an internal type.


## Higher-kinded type inference

Higher-kinded type inference in Scala is usually right-biased. This means that
if an actual type constructor has more type parameters than a higher-kinded type parameter, the leftmost parameters are fixed and the rightmost parameters are lambda-abstracted. For instance, matching a type constructor `F[_]` with a type argument `Either[E, R]` would infer `[X] =>> Either[E, X]`. This is the right thing for
`Either`, but would be counter-intuitive for maybe types, since matching `F[_]` with
`R ? E` would infer `[X] =>> R ? X`, whereas we would usually want to have `[X] =>> X ? E` inferred instead.

Right biased higher-kinded type inference was arguably a design mistake caused by overfitting to the `Either` type and blindly copying Haskell. In Haskell, right bias makes sense because type parameters are curried, but in Scala and most other languages it feels unnatural.

We fix the problem by making an exception specifically for maybe types, which use left bias instead. I.e. matching `F[_]` with `R ? E` will now infer `[X] =>> X ? E`,
so the result is morally the same as for `Either`, even though the roles of the type parameters are swapped.


## One error type with many uses

The new type `T ? E` can express a panoply of existing types in Scala:

```scala
  Option[T]       ~~    T ? Null  =  T?
  Either[E, T]    ~~    T ? E
  Try[T]          ~~    T ? Exception
```

Arguably, `T ? E` is more efficient and ergonomic than these types. For instance, compared to `Either[E, T]`, `T ? E` is

 - more ergonomic, because one does not need ceremonial `Right(...)` wrapping,
 - more efficient, because the runtime usually does not wrap either,
 - more intuitive, because result and error parts appear in the natural order.

Another advantage is that `T ? E` is a single type with a large usability spectrum, covering several existing types. So one needs to learn error handling patterns only once, and it becomes easier to build re-usable abstractions for error handling (more on that below).

On the other hand, the existing types won't go away, and current and future code bases will surely continue to use them. So, it's fair to ask whether there is room for another error type to compete with the existing patterns?

There are two arguments in favor:

 - Adoption of maybe types will likely begin in codebases where interop with Java is needed, and in greenfield projects where one can start from scratch. We should not deprive ourselves to use a better possible
 technical solution if one exists.
 - Non-parametric `T | Null` has enough advantages by itself to attract
   adoption. This would cause just as bad a split in the ecosystem than `T?`
   and would be a strictly worse solution because it gives up on parametricity.

In summary, if `T?` manages to convince people not to use the non-parametric `T | Null` form, it's already a win.

But it's also important that code can convert smoothly between `Option` and `Either` and the new maybe types. The standard library will define extension methods that implement such conversions.


## Higher level usage patterns

Optionals and error handling are often used in higher-level abstractions. For instance, both `Option` and `Either` can be used in for expressions, which replace explicit pattern matching and construction with a higher-level monadic abstraction. Maybe types can do that as well. The standard library defines the appropriate `map`, `flatMap` and `withFilter` functions to make this work.

As an example of monadic error handling, consider the task of parsing a string as a date in the format "`day/month/year`". For parsing integers, we define an extension method `parseInt`:
```scala
  extension (str: String) def parseInt: Int? =
    try str.toInt
    catch case ex: NumberFormatException => null
```
`parseDate` can then be written as follows:
```scala
  case class Date(day: Int, month: Int, year: Int)

  def parseDate(str: String): Date? =
    str.split("/") match
      case Array(d, m, y) =>
        for
          day <- d.parseInt
          month <- m.parseInt
          year <- y.parseInt
        yield
          Date(day, month, year)
      case _ =>
        null
```
In fact, this code would look exactly the same if we had used `Option[T]` instead of `T?`.

## Direct Style

We can also define higher-level direct style abstractions that are more flexible and efficient than the monadic ones.

Since we already spent the postfix `?` syntax on types, we might as well use the same syntax on terms to support direct style ([Ox](https://github.com/softwaremill/ox) and [Steps](https://github.com/lampepfl/steps) use `.ok` instead). So we define a postfix operator `?` for terms as well. How it works is best illustrated by porting the `parseDate` function above to direct style:
```scala
  def parseDate(str: String): Date? =
    str.split("/") match
      case Array(d, m, y) =>
        maybe:
          Date(d.parseInt?, m.parseInt?, y.parseInt?)
      case _ =>
        null
```
Here, each usage of `?` works on a left operand of type `Int?`. It checks that the operand is an `Ok` value and produces the underlying integer. If the operand is `null` instead, it aborts to the enclosing `maybe` scope.

That mechanism can be implemented in the library, using implicit function types and `boundary`. The `maybe` object defines an error capability that allows to abort with an error of a given type `E`:

```scala
@experimental
object maybe:
  type CanErr[E] = boundary.Label[Nothing ? E]

```
It also defines an `apply` method that opens a `CanErr` scope:

```scala
  inline def apply[T, E](inline body: CanErr[E] ?=> T): T ? E =
    boundary(Ok(body))
```
It runs its `body` while providing an abort capability, and wraps the final result in `Ok`.

The `?` postfix operator is defined as follows in the `Maybe` companion object:
```scala
  extension [T, E](x: T ? E)
    inline def ? (using CanErr[E]): T = x match
      case Ok(y) => y
      case Err(e) => break(Err(e))
```
Because everything is inline, the existing implementation of `boundary` will translate `maybe` blocks to tight code that uses jumps instead of exceptions for aborting.

The `maybe` object also defines two `provided` methods that abort a `maybe` block if a condition does not hold. `provided(cond)` aborts with a `null` error, and `provided(cond, err)` aborts with error `err`:
```scala
  inline def provided(inline cond: Boolean)(using CanErr[Null]): Unit
  inline def provided[E](inline cond: Boolean, inline err: E)(using CanErr[E]): Unit
```
For instance:
```scala
  import maybe.provided

  def parseNat(str: String): Int? =
    maybe:
      val n = str.parseInt?
      provided(n >= 0)
      n

  def safeSqrt(x: Double): Double ? String =
    maybe:
      provided(x >= 0, "number may not be negative")
      math.sqrt(x)
```

If we look at the implied typing rules for `maybe` and `?`, we notice a pleasing duality:

```
          t: R ? E
    ----------------------
     t?: CanErr[E] ?=> R

      t: CanErr[E] ?=> R
    ----------------------
        maybe(t): R ? E
```
So, in terms of types, `maybe` and `?` are duals of each other. `maybe` maps a body with implicit function type to a result, whereas `?` maps that result to an implicit function type.

## Internals

 - Maybe types are represented internally as instances of trait `scala.compiletime.Maybe`. `T?` is represented as `Maybe[T, Null]` and `T ? E` is represented as `Maybe[T, E]`. The `Maybe` trait
   is defined as follows:

    ```scala
    package scala.compiletime

    @experimental
    sealed trait Maybe[+T, +E] extends Any, Matchable:
      def isEmpty: Boolean
      private[compiletime] def get: T
    ```
   The trait is a only a compile-time artifact, since the erasure of a maybe type
   is either the erasure of the underlying result type `T` or `Object`

   The trait has members `isEmpty` and `get`, which makes it eligible as a
   result type of `unapply` methods. Their implementations are special-cased in the pattern matcher.

   The `get` method is not accessible from user programs. Therefore, the only way to decompose a maybe type is via a pattern match.

 - The companion object of `Maybe` defines various extension methods on maybe types. They implement:

    - the postfix operator `?`,
    - functions `map`, `flatMap`, and `withFilter` to implement monadic for expressions over maybe types,
    - functions `withErr` and `mapErr` to replace or map the error portion of a maybe type,
    - functions `toOption` and `toEither` to convert maybe types to `Option` and `Either`.

    ```scala
    object Maybe {
      extension [A, E](x: A ? E)
        inline def ? (using maybe.CanErr[E]): A = x match
          case Ok(y) => y
          case Err(e) => break(Err(e))

        def withErr[E1](e: E1): A ? E1 = x match
          case Ok(y) => Ok(y)
          case Err(_) => Err(e)

        def mapErr[E1](f: E => E1): A ? E1 = x match
          case Ok(y) => Ok(y)
          case Err(e) => Err(f(e))

        def map[B](f: A => B): B ? E = x match
          case Ok(y) => Ok(f(y))
          case Err(e) => Err(e)

        def flatMap[B](f: A => B ? E): B ? E = x match
          case Ok(y) => f(y)
          case Err(e) => Err(e)

        def toEither: Either[E, A] = x match
          case Ok(y) => Right(y)
          case Err(e) => Left(e)
        ...

      extension [A](x: A?)
        def toOption: Option[A] = x match
          case Ok(y) => Some(y)
          case Err(_) => None
    ```

   Since a type `T` is not a subtype of `T ? E`, the companion object also defines `CanEqual`
   instances that allow comparing values of types `T` and `U ? E` with `==` and `!=`, provided
   values of types `T` and `U` can be compared:

    ```scala
      given canEqualMaybeRight[T, U, E](using eq: CanEqual[T, U]): CanEqual[T, U ? E] = CanEqual.derived
      given canEqualMaybeLeft[T, U, E](using eq: CanEqual[T, U]): CanEqual[T ? E, U] = CanEqual.derived
    ```

   The standard library also adds methods that map `Option` and `Either` to the corresponding maybe types.

    ```scala
    class Option[+A]
      ...
      final def toMaybe: A? = this match
        case Some(y) => Ok(y)
        case None => null

    class Either[+A, +B]
      ...
      final def toMaybe: B? = this match
        case Right(b) => Ok(b)
        case _ => null

      final def toResult: B ? A = this match
        case Right(b) => Ok(b)
        case Left(a) => Err(a)
    ```

 - The parser now understands postfix `?` for both types and terms.
 - The printer prints instances of `Maybe` using the source-level `?` form.
 - TypeComparer handles two new cases

    - `T? <: T | Null` if `T` is disjoint from `Null` and `Maybe[?, ?]`
    - `Null <: T ? E` if `Null <: E`, in particular `Null <: T?`
 - Typer widens a term of type `T` or `T | Null` to an expected maybe type `T ? E` when
   adapting the term to its expected type, following the rules given above. The widening
   is a cast that keeps the precise type of the term, i.e. the term is cast to `T ? E` where `T`
   is the term's (possibly singleton) type without `Null`. When inferring the type arguments of a
   method call with an expected type `T ? E`, the result type of the method is constrained to
   be a subtype of `T` (or `T | Null`, if `E` admits `Null`) if it cannot be constrained to be a
   subtype of `T ? E`.
 - TypeErasure erases `T ? E` to the erasure of `T` if the following
   conditions are met:
     - `T` is a reference type disjoint from `Null`
     - `E` is `Null` or `Nothing`

   Otherwise `T ? E` is erased to `Object`.

## Prerequisite

The proposed extensions need explicit nulls to be enabled. This SIP therefore
depends on the SIP for explicit nulls to be accepted.

## Comparison with other languages

 - Many languages use the syntax `T?` for essentially `T | Null`. I don't know of a language that makes this type parametric.
 - Kotlin treats `T?` as `T | Null` but the union is second class. That means optional types are not first-class types. Type variables cannot be instantiated to them. The [rich errors proposal](https://github.com/Kotlin/KEEP/blob/main/proposals/KEEP-0441-rich-errors-motivation.md#error-unions) would extend `T?` to `T | E` (with the same second class restrictions).
 - I don't know of any other language that lets one treat `T?` as an instance of a maybe type `T ? E`.
 - The postfix `?` operator for expressions looks like the one in Rust, but is more general. Rust always aborts to the enclosing function. The scheme presented here introduces `maybe` as an abort scope, and therefore allows multiple such scopes per function, as well as aborting from nested closures.

