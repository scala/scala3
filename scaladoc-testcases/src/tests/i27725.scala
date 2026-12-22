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

object ScopedHandlers:
  opaque type ScopedHandler[A] = A => Any //expected: opaque type ScopedHandler[A]
  opaque type ScopedPureHandler[A] = A -> Any //expected: opaque type ScopedPureHandler[A]

  def scopedHandle(h: EmptyHandler | ScopedHandler[Int]): Unit = () //expected: def scopedHandle(h: EmptyHandler | ScopedHandler[Int]): Unit
  def scopedPure(h: ScopedPureHandler[Int]): Unit = () //expected: def scopedPure(h: ScopedPureHandler[Int]): Unit
  def scopedImpure(h: ScopedPureHandler[Int]^): Unit = () //expected: def scopedImpure(h: ScopedPureHandler[Int]^): Unit
  def scopedCapturing(a: AnyRef^)(h: ScopedPureHandler[Int]^{a}): Unit = () //expected: def scopedCapturing(a: AnyRef^)(h: ScopedPureHandler[Int]^{a}): Unit

// Transparent aliases of function types (with and without capture sets)
type PureCallback[A] = A -> Unit
type ImpureCallback[A] = A => Unit
type PureCtxCallback[A] = A ?-> Unit
type DepCallback[A] = (x: AnyRef^) -> AnyRef^{x}

trait Callbacks:
  val a: AnyRef^

  def externalOpaque(h: NonEmptyHandler[Int]): Unit
  def externalAliasOfOpaque(h: AliasOfOpaque[Int]): Unit //expected: def externalAliasOfOpaque(h: NonEmptyHandler[Int]): Unit
  def externalAliasOfPureOpaque(h: AliasOfPureOpaque[Int]^{a}): Unit //expected: def externalAliasOfPureOpaque(h: PureHandler[Int]^{a}): Unit

  def pureCallbackPure(cb: PureCallback[Int]): Unit //expected: def pureCallbackPure(cb: Int -> Unit): Unit
  def pureCallbackImpure(cb: PureCallback[Int]^): Unit //expected: def pureCallbackImpure(cb: Int => Unit): Unit
  def pureCallbackCapturing(cb: PureCallback[Int]^{a}): Unit //expected: def pureCallbackCapturing(cb: Int ->{a} Unit): Unit
  def impureCallback(cb: ImpureCallback[Int]): Unit //expected: def impureCallback(cb: Int => Unit): Unit
  def pureCtxCallbackCapturing(cb: PureCtxCallback[Int]^{a}): Unit //expected: def pureCtxCallbackCapturing(cb: Int ?->{a} Unit): Unit
  def depCallbackCapturing(cb: DepCallback[Int]^{a}): Unit //expected: def depCallbackCapturing(cb: (x: AnyRef^) ->{a} AnyRef^{x}): Unit
