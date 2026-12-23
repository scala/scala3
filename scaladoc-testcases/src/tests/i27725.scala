package tests.i27725

import language.experimental.captureChecking

// Issue #27725 reproducer: top-level opaque aliases of function types
opaque type EmptyHandler = () => Any //expected: opaque type EmptyHandler
opaque type NonEmptyHandler[A] = A => Any //expected: opaque type NonEmptyHandler[A]

def handle(h: EmptyHandler | NonEmptyHandler[Int]): Unit = () //expected: def handle(h: EmptyHandler | NonEmptyHandler[Int]): Unit

// Additional opaque aliases of function types used in their own defining scope
opaque type PureHandler[A] = A -> Any //expected: opaque type PureHandler[A]
opaque type TwoArgHandler[A, B] = (A, B) => Any //expected: opaque type TwoArgHandler[A, B]
opaque type DepHandler[A] = (x: AnyRef^) -> AnyRef^{x} //expected: opaque type DepHandler[A]
opaque type ~!>[A, B] = A -> Option[B] //expected: opaque type ~!>[A, B]

type AliasOfOpaque[A] = NonEmptyHandler[A]
type AliasOfPureOpaque[A] = PureHandler[A]

def topPureOpaque(h: PureHandler[Int]): Unit = () //expected: def topPureOpaque(h: PureHandler[Int]): Unit
def topImpureOpaque(h: PureHandler[Int]^): Unit = () //expected: def topImpureOpaque(h: PureHandler[Int]^): Unit
def topCapturingOpaque(a: AnyRef^)(h: PureHandler[Int]^{a}): Unit = () //expected: def topCapturingOpaque(a: AnyRef^)(h: PureHandler[Int]^{a}): Unit
def topTwoArgOpaque(h: TwoArgHandler[Int, String]): Unit = () //expected: def topTwoArgOpaque(h: TwoArgHandler[Int, String]): Unit
def topDepOpaque(h: DepHandler[Int]): Unit = () //expected: def topDepOpaque(h: DepHandler[Int]): Unit
def topCapturingDepOpaque(a: AnyRef^)(h: DepHandler[Int]^{a}): Unit = () //expected: def topCapturingDepOpaque(a: AnyRef^)(h: DepHandler[Int]^{a}): Unit
def topOpaqueInFunParam(f: NonEmptyHandler[Int] => Unit): Unit = () //expected: def topOpaqueInFunParam(f: NonEmptyHandler[Int] => Unit): Unit
def topPureOpaqueInFunParam(a: AnyRef^)(f: PureHandler[Int]^{a} -> Unit): Unit = () //expected: def topPureOpaqueInFunParam(a: AnyRef^)(f: PureHandler[Int]^{a} -> Unit): Unit
def topOpaqueIntersection(h: NonEmptyHandler[Int] & Serializable): Unit = () //expected: def topOpaqueIntersection(h: NonEmptyHandler[Int] & Serializable): Unit
def topAliasOfOpaque(h: AliasOfOpaque[Int]): Unit = () //expected: def topAliasOfOpaque(h: NonEmptyHandler[Int]): Unit
def topAliasOfPureOpaque(a: AnyRef^)(h: AliasOfPureOpaque[Int]^{a}): Unit = () //expected: def topAliasOfPureOpaque(a: AnyRef^)(h: PureHandler[Int]^{a}): Unit
def topRefinedOpaque(h: NonEmptyHandler[Int] { def apply(x: Int): Int }): Unit = () //expected: def topRefinedOpaque(h: NonEmptyHandler[Int] { def apply(x: Int): Int; }): Unit
def topOpaqueInfix(h: Int ~!> String): Unit = () //expected: def topOpaqueInfix(h: Int ~!> String): Unit
def topOpaqueInfixCapturing(a: AnyRef^)(h: (Int ~!> String)^{a}): Unit = () //expected: def topOpaqueInfixCapturing(a: AnyRef^)(h: (Int ~!> String)^{a}): Unit

object ScopedHandlers:
  opaque type ScopedHandler[A] = A => Any //expected: opaque type ScopedHandler[A]
  opaque type ScopedPureHandler[A] = A -> Any //expected: opaque type ScopedPureHandler[A]

  def scopedHandle(h: EmptyHandler | ScopedHandler[Int]): Unit = () //expected: def scopedHandle(h: EmptyHandler | ScopedHandler[Int]): Unit
  def scopedPure(h: ScopedPureHandler[Int]): Unit = () //expected: def scopedPure(h: ScopedPureHandler[Int]): Unit
  def scopedImpure(h: ScopedPureHandler[Int]^): Unit = () //expected: def scopedImpure(h: ScopedPureHandler[Int]^): Unit
  def scopedCapturing(a: AnyRef^)(h: ScopedPureHandler[Int]^{a}): Unit = () //expected: def scopedCapturing(a: AnyRef^)(h: ScopedPureHandler[Int]^{a}): Unit

// Transparent aliases (regular and infix) and capturing compound types
type PureCallback[A] = A -> Unit
type ImpureCallback[A] = A => Unit
type PureCtxCallback[A] = A ?-> Unit
type DepCallback[A] = (x: AnyRef^) -> AnyRef^{x}
type ~|>[A, B] = A -> Option[B]
class <=>[A, B]

trait Callbacks:
  val a: AnyRef^
  val b: AnyRef^

  type CapCallback[A] = A ->{b} Unit
  type RdCallback[A] = A ->{a.rd} Unit

  def externalOpaque(h: NonEmptyHandler[Int]): Unit
  def externalAliasOfOpaque(h: AliasOfOpaque[Int]): Unit //expected: def externalAliasOfOpaque(h: NonEmptyHandler[Int]): Unit
  def externalAliasOfPureOpaque(h: AliasOfPureOpaque[Int]^{a}): Unit //expected: def externalAliasOfPureOpaque(h: PureHandler[Int]^{a}): Unit

  def pureCallbackPure(cb: PureCallback[Int]): Unit //expected: def pureCallbackPure(cb: Int -> Unit): Unit
  def pureCallbackImpure(cb: PureCallback[Int]^): Unit //expected: def pureCallbackImpure(cb: Int => Unit): Unit
  def pureCallbackCapturing(cb: PureCallback[Int]^{a}): Unit //expected: def pureCallbackCapturing(cb: Int ->{a} Unit): Unit
  def impureCallback(cb: ImpureCallback[Int]): Unit //expected: def impureCallback(cb: Int => Unit): Unit
  def impureCallbackCap(cb: ImpureCallback[Int]^): Unit //expected: def impureCallbackCap(cb: Int => Unit): Unit
  def impureCallbackCapturing(cb: ImpureCallback[Int]^{a}): Unit //expected: def impureCallbackCapturing(cb: Int => Unit): Unit
  def capCallbackCapturing(cb: CapCallback[Int]^{a}): Unit //expected: def capCallbackCapturing(cb: Int ->{a, b} Unit): Unit
  def capCallbackDup(cb: CapCallback[Int]^{b}): Unit //expected: def capCallbackDup(cb: Int ->{b} Unit): Unit
  def capCallbackRoot(cb: CapCallback[Int]^): Unit //expected: def capCallbackRoot(cb: Int => Unit): Unit
  def rdCallbackDup(cb: RdCallback[Int]^{a.rd}): Unit //expected: def rdCallbackDup(cb: Int ->{a.rd} Unit): Unit
  def pureCtxCallbackCapturing(cb: PureCtxCallback[Int]^{a}): Unit //expected: def pureCtxCallbackCapturing(cb: Int ?->{a} Unit): Unit
  def depCallbackCapturing(cb: DepCallback[Int]^{a}): Unit //expected: def depCallbackCapturing(cb: (x: AnyRef^) ->{a} AnyRef^{x}): Unit

  // Infix types (transparent function alias, opaque function alias, regular class) with capture sets
  def infixAliasPure(x: Int ~|> String): Unit
  def infixAliasCapturing(x: (Int ~|> String)^{a}): Unit
  def infixAliasImpure(x: (Int ~|> String)^): Unit
  def infixClassCapturing(x: (Int <=> String)^{a}): Unit

  // Nested capturing types, non-retaining annotations, compound types, and parentheses
  def directImpureCapturing(f: (Int => Unit)^{a}): Unit //expected: def directImpureCapturing(f: Int => Unit): Unit
  def nestedFunCapturing(f: (Int ->{b} Unit)^{a}): Unit //expected: def nestedFunCapturing(f: Int ->{a, b} Unit): Unit
  def nestedRefCapturing(x: (AnyRef^{b})^{a}): Unit //expected: def nestedRefCapturing(x: AnyRef^{a, b}): Unit
  def annotatedFunCapturing(f: ((Int -> Unit) @unchecked)^{a}): Unit //expected: def annotatedFunCapturing(f: Int ->{a} Unit): Unit
  def unionCapturing(x: (AnyRef | String)^{a}): Unit
  def intersectionCapturing(x: (AnyRef & Serializable)^{a}): Unit
  def unionWithCapturingArrow(x: EmptyHandler | (Int ->{a} Unit)): Unit
  def unionWithCapturingAlias(x: EmptyHandler | PureCallback[Int]^{a}): Unit //expected: def unionWithCapturingAlias(x: EmptyHandler | (Int ->{a} Unit)): Unit
  def unionWithCapturingOpaque(x: EmptyHandler | PureHandler[Int]^{a}): Unit
  def intersectionWithCapturingArrow(x: (Int ->{a} Unit) & Serializable): Unit
