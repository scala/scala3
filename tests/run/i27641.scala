// Methods of local traits that capture locals must still be overridable.
// Each result names the method body that ran and the captured values it saw:
// `U.m(j)` is the body of `U.m` reading the captured `j`.
trait Ext { def m: String = "Ext.m" }

object Test:
  def checkOverrideNoCapture(k: String) =
    trait T { def kk: String = s"T.kk($k)" }
    class C extends T { override def kk: String = "C.kk" }
    val t: T = new C
    check(t.kk, "C.kk")

  def checkOverrideCapturing(k: String) =
    trait T { def kk: String = s"T.kk($k)"; def other: String }
    class C extends T { override def kk: String = other; def other = s"C.other($k)" }
    val t: T = new C
    check(t.kk, "C.other(k)")

  def checkCallThroughThis(k: String) =
    trait T { def kk: String = s"T.kk($k)"; def viaThis: String = kk }
    class C extends T { override def kk: String = "C.kk" }
    check((new C).viaThis, "C.kk")

  def checkOverrideObjectMethod(k: String) =
    trait T { override def toString: String = s"T.toString($k)" }
    class C extends T { override def toString = "C.toString" }
    class D extends T
    val t: T = new C
    check(s"${t.toString} ${new D}", "C.toString T.toString(k)")

  def checkOverrideExternalTraitMethod(k: String) =
    trait T extends Ext { override def m: String = s"T.m($k)" }
    class C extends T { override def m: String = "C.m" }
    class D extends T
    val t: T = new C
    check(s"${t.m} ${(new D: Ext).m}", "C.m T.m(k)")

  // The override's captured variable is not in scope where the method is called.
  def checkOverrideCapturingOutOfScope(k: String) =
    trait T { def m: String = s"T.m($k)" }
    def g(j: String): T =
      trait U extends T { override def m: String = s"U.m($j)" }
      new U {}
    check(g("j").m, "U.m(j)")

  def checkTraitOverridesClass(k: String) =
    class B { def kk: String = "B.kk" }
    trait T extends B { override def kk: String = s"T.kk($k)" }
    class C extends T
    val b: B = new C
    check(b.kk, "T.kk(k)")

  def checkSubTraits(j: String, k: String) =
    trait T { def a: String = s"T.a($j)" }
    trait U extends T { def b: String = s"U.b($k, $a)" }
    trait V extends T { override def a: String = s"V.a($j)" }
    class C extends U with V
    class D extends C
    val c: U = new D
    check((c.a, c.b), ("V.a(j)", "U.b(k, V.a(j))"))

  def checkSameVarTwoTraits(k: String) =
    trait T1 { def a: String = s"T1.a($k)" }
    trait T2 { def b: String = s"T2.b($k)" }
    class C extends T1 with T2
    val c = new C
    check((c.a, c.b), ("T1.a(k)", "T2.b(k)"))

  def checkSuperClassImplements(k: String) =
    trait T { def kk: String = s"T.kk($k)" }
    class B extends T
    class C extends B { override def kk: String = s"C.kk(${super.kk})" }
    val t: T = new C
    check(t.kk, "C.kk(T.kk(k))")

  def checkAnonymousClass(k: String) =
    trait T { def kk: String = s"T.kk($k)"; def copy: T = new T {} }
    val t: T = new T {}
    check((t.copy.kk, (new T { override def kk = "anon.kk" }).kk), ("T.kk(k)", "anon.kk"))

  def checkTraitInit(k: String) =
    trait T { val v: String = s"T.v($k)"; def vv = v }
    class C extends T
    check((new C).vv, "T.v(k)")

  def checkLambdas(k: String) =
    trait T { def f: String => String = x => s"T.f($x, $k)"; def g = List("a", "b").map(x => s"$x$k") }
    class C extends T
    val c = new C
    check((c.f("x"), c.g), ("T.f(x, k)", List("ak", "bk")))

  def checkMutableVar(n: String) =
    var k = n
    trait T { def kk: String = s"T.kk($k)"; def inc(): Unit = k += "+" }
    class C extends T
    val c = new C
    c.inc(); c.inc()
    check((c.kk, k), ("T.kk(k++)", "k++"))

  def checkNestedTraits(k: String) =
    trait T {
      trait U { def kk: String = s"U.kk($k)" }
      def mk: U = new U {}
    }
    class C extends T
    check((new C).mk.kk, "U.kk(k)")

  def checkLocalObject(k: String) =
    trait T { def kk: String = s"T.kk($k)" }
    object O extends T { override def kk: String = s"O.kk(${super.kk})" }
    check((O: T).kk, "O.kk(T.kk(k))")

  def checkNestedMethods(k: String) =
    trait T { def kk: String = { def inner(x: String) = s"inner($x, $k)"; inner("x") } }
    class C extends T
    check((new C).kk, "inner(x, k)")

  def checkTraitChain(k: String) =
    trait T1 { def a: String = s"T1.a($k)" }
    trait T2 extends T1 { def b: String = s"T2.b($k)"; override def a: String = s"T2.a($k, ${super.a})" }
    class C extends T2
    val c = new C
    check((c.a, c.b), ("T2.a(k, T1.a(k))", "T2.b(k)"))

  // Same-named traits capturing the same variable, inherited by one class
  def checkSameNameSameVar(k: String) =
    trait T { def a: String = s"T.a($k)" }
    type Outer = T
    def g =
      trait T { def b: String = s"T.b($k)" }
      class C extends Outer with T
      val c = new C
      (c.a, c.b)
    check(g, ("T.a(k)", "T.b(k)"))

  // Same-named traits capturing different variables of the same name
  def checkSameNameShadowedVar(k: String) =
    trait T { def a: String = s"T.a($k)" }
    type Outer = T
    def g(k: String) =
      trait T { def b: String = s"T.b($k)" }
      class C extends Outer with T
      val c = new C
      (c.a, c.b)
    check(g("k2"), ("T.a(k)", "T.b(k2)"))

  def checkSameNameSiblings(k: String) =
    def g(k: String) = { trait T { def a: String = s"g.T.a($k)" }; class C extends T; (new C).a }
    def h(k: String) = { trait T { def a: String = s"h.T.a($k)" }; class C extends T; (new C).a }
    check((g("k1"), h("k2")), ("g.T.a(k1)", "h.T.a(k2)"))

  def checkTraitOverrideNoCapture(k: String) =
    trait T { def m: String = s"T.m($k)" }
    trait U extends T { override def m: String = "U.m" }
    check((new U {}: T).m, "U.m")

  def checkTraitOverrideSameVar(k: String) =
    trait T { def m: String = s"T.m($k)" }
    trait U extends T { override def m: String = s"U.m($k)" }
    check((new U {}: T).m, "U.m(k)")

  def checkClassOverrideSameVar(k: String) =
    trait T { def m: String = s"T.m($k)" }
    class C extends T { override def m: String = s"C.m($k)" }
    check((new C: T).m, "C.m(k)")

  // The captured variables have different types, so the lifted methods have different descriptors.
  def checkOverrideCapturingOtherType(k: Int) =
    trait T { def m: String = s"T.m($k)" }
    def g(s: String): T = { trait U extends T { override def m: String = s"U.m($s)" }; new U {} }
    check(g("s").m, "U.m(s)")

  def checkOverrideCallsSuper(k: String) =
    trait T { def m: String = s"T.m($k)" }
    def g(j: String): T = { trait U extends T { override def m: String = s"U.m(${super.m}, $j)" }; new U {} }
    check(g("j").m, "U.m(T.m(k), j)")

  def checkCapturesInOppositeOrder(a: String, b: String) =
    trait T { def m: String = s"T.m($a, $b)" }
    trait U extends T { override def m: String = s"U.m($b, $a)" }
    check((new U {}: T).m, "U.m(b, a)")

  def checkCallThroughOverridingTrait(k: String) =
    trait T { def m: String = s"T.m($k)" }
    def g(j: String): String =
      trait U extends T { override def m: String = s"U.m($j)" }
      class C extends U { override def m: String = "C.m" }
      (new C: U).m
    check(g("j"), "C.m")

  def checkCallFromTrait(k: String) =
    trait T { def m: String = s"T.m($k)"; def callM: String = m }
    def g(j: String): T = { trait U extends T { override def m: String = s"U.m($j)" }; new U {} }
    check(g("j").callM, "U.m(j)")

  def checkOverrideSkipsLevel(k: String) =
    trait T { def m: String = s"T.m($k)" }
    trait U extends T { override def m: String = "U.m" }
    def g(j: String): T = { trait V extends U { override def m: String = s"V.m($j)" }; new V {} }
    check(g("j").m, "V.m(j)")

  def checkOverrideObjectMethodCapturing(k: String) =
    trait T { override def toString: String = s"T.toString($k)" }
    def g(j: String): T = { trait U extends T { override def toString: String = s"U.toString($j)" }; new U {} }
    check(((g("j"): Any).toString, g("j").toString), ("U.toString(j)", "U.toString(j)"))

  def checkOverrideWithParam(k: String) =
    trait T { def m(x: String): String = s"T.m($x, $k)" }
    def g(j: String): T = { trait U extends T { override def m(x: String): String = s"U.m($x, $j)" }; new U {} }
    check(g("j").m("x"), "U.m(x, j)")

  def checkOverloadSameErasure(k: String) =
    trait T { def m(x: String): String = s"m($x, $k)"; def m(x: String, y: String): String = s"m($x, $y)" }
    val t = new T {}
    check((t.m("x"), t.m("x", "y")), ("m(x, k)", "m(x, y)"))

  def check(got: Any, expected: Any): Unit =
    assert(got == expected, s"got $got, expected $expected")

  def main(args: Array[String]): Unit =
    checkOverrideNoCapture("k")
    checkOverrideCapturing("k")
    checkCallThroughThis("k")
    checkOverrideObjectMethod("k")
    checkOverrideExternalTraitMethod("k")
    checkOverrideCapturingOutOfScope("k")
    checkTraitOverridesClass("k")
    checkSubTraits("j", "k")
    checkSameVarTwoTraits("k")
    checkSuperClassImplements("k")
    checkAnonymousClass("k")
    checkTraitInit("k")
    checkLambdas("k")
    checkMutableVar("k")
    checkNestedTraits("k")
    checkLocalObject("k")
    checkNestedMethods("k")
    checkTraitChain("k")
    checkSameNameSameVar("k")
    checkSameNameShadowedVar("k")
    checkSameNameSiblings("k")
    checkTraitOverrideNoCapture("k")
    checkTraitOverrideSameVar("k")
    checkClassOverrideSameVar("k")
    checkOverrideCapturingOtherType(3)
    checkOverrideCallsSuper("k")
    checkCapturesInOppositeOrder("a", "b")
    checkCallThroughOverridingTrait("k")
    checkCallFromTrait("k")
    checkOverrideSkipsLevel("k")
    checkOverrideObjectMethodCapturing("k")
    checkOverrideWithParam("k")
    checkOverloadSameErasure("k")
