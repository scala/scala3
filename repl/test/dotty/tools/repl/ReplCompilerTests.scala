package dotty.tools
package repl

import java.util.regex.Pattern

import org.junit.Assert.{assertEquals, assertFalse, assertTrue}
import org.junit.Assert.{assertTrue as assert}
import org.junit.Test
import dotc.core.Contexts.Context

class ReplCompilerTests extends ReplTest:
  import ReplCompilerTests.*

  private def lines() =
    storedOutput().trim.linesIterator.toList

  @Test def compileSingle = initially {
    run("def foo: 1 = 1")
    assertEquals("def foo: 1", storedOutput().trim)
  }

  @Test def i18383NoWarnOnUnusedImport: Unit = {
    initially {
      run("import scala.collection.*")
    } andThen {
      assertEquals(0, lines().length)
    }
  }

  @Test def compileTwo =
    initially {
      run("def foo: 1 = 1")
    } andThen {
      val s2 = run("def foo(i: Int): i.type = i")
      assertEquals(2, s2.objectIndex)
    }

  @Test def inspectWrapper =
    initially {
      run("def foo = 1")
    } andThen {
      storedOutput() // discard output
      run("val x = rs$line$1.foo")
      assertEquals("val x: Int = 1", storedOutput().trim)
    }

  @Test def testVar = initially {
    run("var x = 5")
    assertEquals("var x: Int = 5", storedOutput().trim)
  }

  @Test def testRes = initially {
    run {
      """|def foo = 1 + 1
         |val x = 5 + 5
         |1 + 1
         |var y = 5
         |10 + 10""".stripMargin
    }

    val expected = List(
      "def foo: Int",
      "val x: Int = 10",
      "val res0: Int = 2",
      "var y: Int = 5",
      "val res1: Int = 20"
    )

    assertEquals(expected, lines())
  }

  @Test def testImportMutable =
    initially {
      run("import scala.collection.mutable")
    } andThen {
      assertEquals(1, summon[State].imports.size)
      run("""mutable.Map("one" -> 1)""")
      assertEquals(
        """val res0: mutable.Map[String, Int] = HashMap("one" -> 1)""",
        storedOutput().trim
      )
    }

  @Test def rebindVariable =
    initially {
      val state = run("var x = 5")
      assertEquals("var x: Int = 5", storedOutput().trim)
      state
    } andThen {
      run("x = 10")
      assertEquals("x: Int = 10", storedOutput().trim)
    }

  @Test def defaultParameter = initially {
    run("def foo(a: Int = 1): 1 = 1")
    assertEquals("def foo(a: Int): 1", storedOutput().trim)
  }

  @Test def i8677 = initially {
    run {
      """|sealed trait T1
         |case class X() extends T1
         |case class Y() extends T1
         |case object O extends T1
         """.stripMargin
    }

    val expected = List(
     "// defined trait T1",
     "// defined case class X",
     "// defined case class Y",
     "// defined case object O"
    )

    assertEquals(expected, lines())
  }

  @Test def `i3305 SOE meh`: Unit = initially:
    run("def foo: Int = 1 + foo; foo")
    assert(storedOutput().startsWith("java.lang.StackOverflowError"))

  @Test def `i3305 NPE`: Unit = initially:
    run("null.toString")
    assert(storedOutput().startsWith("java.lang.NullPointerException"))

  @Test def `i3305 IAE`: Unit = initially:
    run("""throw new IllegalArgumentException("Hello")""")
    assertTrue(storedOutput().startsWith("java.lang.IllegalArgumentException: Hello"))

  @Test def `i3305 ME`: Unit = initially:
    run("import scala.language.unsafeNulls; val (x, y) = null")
    assert(storedOutput().startsWith("scala.MatchError: null"))

  @Test def i2789: Unit = initially {
    run("(x: Int) => println(x)")
    assert(storedOutput().startsWith("val res0: Int => Unit ="))
  }

  @Test def byNameParam: Unit = initially {
    run("def f(g: => Int): Int = g")
    assert(storedOutput().startsWith("def f(g: => Int): Int"))
  }

  @Test def i4051 = initially {
    val source =
      """val x: PartialFunction[Int, Int] = { case x => x }
        |val y = Map(("A", 1), ("B", 2), ("X", 3)).collect { case (k, v) => v }.toList""".stripMargin

    val expected = List(
      "val x: PartialFunction[Int, Int] = <function1>",
      "val y: List[Int] = List(1, 2, 3)"
    )

    run(source)
    assertEquals(expected, lines())
  }

  @Test def i5897 =
    initially {
      run("given Int = 10")
    } andThen {
      assertEquals(
        "lazy val given_Int: Int",
        storedOutput().trim
      )
      run("implicitly[Int]")
      assertEquals(
        "val res0: Int = 10",
        storedOutput().trim
      )
    }

  @Test def i16596 =
    initially {
      run("""
        |import scala.compiletime.{error, ops, requireConst}, ops.int.*
        |import scala.quoted.*
        |
        |sealed trait Nat
        |object Nat:
        |  case object Zero extends Nat
        |  case class Succ[N <: Nat](prev: N) extends Nat
        |
        |  given zero: Zero.type = Zero
        |  given buildSucc[N <: Nat](using n: N): Succ[N] = Succ(n)
        |
        |  def value[N <: Nat](using n: N): N = n
        |
        |  def prevImpl[I <: Int: Type](expr: Expr[I])(using Quotes): Expr[I - 1] =
        |    val prev = expr.valueOrAbort - 1
        |    // this compiles, but fails at use time
        |    //Expr(prev).asExprOf[ops.int.-[I, 1]]
        |    Expr(prev).asInstanceOf[Expr[I - 1]]
        |
        |  inline def prevOf[I <: Int](inline i: I): I - 1 = ${prevImpl('i)}
        |
        |  type FromInt[I <: Int] <: Nat = I match
        |     case 0 => Zero.type
        |     case _ => Succ[FromInt[I - 1]]
        |
        |  inline def fromInt[I <: Int & Singleton](i: I): FromInt[i.type] =
        |    requireConst(i)
        |    inline i match
        |      case _: 0 => Zero
        |      case _ =>
        |        inline if i < 0
        |        then error("cannot convert negative to Nat")
        |        else Succ(fromInt(prevOf[i.type](i)))
      """.stripMargin)
    }.andThen {
      assertMultiLineEquals(
        """// defined trait Nat
          |// defined object Nat
          |""".stripMargin, storedOutput())
      run("Nat.fromInt(2)")
    }.andThen {
      assertEquals("val res0: Nat.Succ[Nat.Succ[Nat.Zero.type]] = Succ(Succ(Zero))", storedOutput().trim)
      run("summon[Nat.FromInt[2]]")
    }.andThen {
      assertEquals("val res1: Nat.Succ[Nat.Succ[Nat.Zero.type]] = Succ(Succ(Zero))", storedOutput().trim)
      run("Nat.fromInt(3)")
    }.andThen {
      assertEquals("val res2: Nat.Succ[Nat.Succ[Nat.Succ[Nat.Zero.type]]] = Succ(Succ(Succ(Zero)))", storedOutput().trim)
      run("summon[Nat.FromInt[3]]")
    }.andThen {
      assertEquals("val res3: Nat.Succ[Nat.Succ[Nat.Succ[Nat.Zero.type]]] = Succ(Succ(Succ(Zero)))", storedOutput().trim)
    }

  @Test def i6200 =
    initially {
      run("""
        |trait Ord[T] {
        |  def compare(x: T, y: T): Int
        |  extension (x: T) def < (y: T) = compare(x, y) < 0
        |  extension (x: T) def > (y: T) = compare(x, y) > 0
        |}
        |
        |given IntOrd: Ord[Int] with {
        |  def compare(x: Int, y: Int) =
        |  if (x < y) -1 else if (x > y) +1 else 0
        |}
      """.stripMargin)
    } andThen {
      assertMultiLineEquals(
        """// defined trait Ord
          |// defined object IntOrd""".stripMargin,
        storedOutput().trim
      )
      run("IntOrd")
      assert(storedOutput().startsWith("val res0: IntOrd.type ="))
    }

  @Test def i7934: Unit = contextually {
    assertFalse(ParseResult.isIncomplete("_ + 1"))  // was: assertThrows[NullPointerException]
  }

  @Test def `i9374 accept collective extensions`: Unit = contextually {
    assert(ParseResult.isIncomplete("extension (x: String)"))
    assert(ParseResult.isIncomplete("extension (x: String) {"))
  }

  @Test def testSingletonPrint = initially {
    run("""val a = "hello"; val x: a.type = a""")
    assertMultiLineEquals("val a: String = \"hello\"\nval x: a.type = \"hello\"", storedOutput().trim)
  }

  @Test def i6574 = initially {
    run("val a: 1 | 0 = 1")
    assertEquals("val a: 1 | 0 = 1", storedOutput().trim)
  }

  @Test def `i10214 must show classic MatchError` = initially {
    run("val 1 = 2: @unchecked")
    assertEquals("scala.MatchError: 2 (of class java.lang.Integer)", storedOutput().linesIterator.next())
  }
  @Test def `i10214 must show useful regex MatchError` =
    initially {
      run("""val r = raw"\d+".r""")
    } andThen {
      run("""val r() = "abc": @unchecked""")
      assertEquals("scala.MatchError: abc (of class java.lang.String)", storedOutput().linesIterator.drop(1).next())
    }
  @Test def `i10214 must show MatchError on literal type` = initially {
    run("val (x: 1) = 2: @unchecked")
    assertEquals("scala.MatchError: 2 (of class java.lang.Integer)", storedOutput().linesIterator.next())
  }
  @Test def `i12920 must truncate stack trace to user code` = initially {
    run("???")
    val all = lines()
    assertEquals(3, all.length)
    assertEquals("scala.NotImplementedError: an implementation is missing", all.head)
    /* avoid asserting much about line number or elided count
    scala.NotImplementedError: an implementation is missing
      at scala.Predef$.$qmark$qmark$qmark(Predef.scala:344)
      ... 28 elided
     */
  }
  @Test def `i14281 context class loader must be REPL class loader` = initially {
    run("class C ; assert(classOf[C].getClassLoader eq Thread.currentThread.getContextClassLoader)")
    assertEquals(List("// defined class C"), lines())
  }

  def assertNotFoundError(id: String): Unit =
    val lines = storedOutput().linesIterator
    assert(lines.next().startsWith("-- [E006] Not Found Error:"))
    assert(lines.drop(2).next().trim().endsWith(s"Not found: $id"))

  @Test def i4416 = initially {
    val state = run("val x = 1 / 0")
    val all = lines()
    assertEquals(2, all.length)
    assert(all.head.startsWith("java.lang.ArithmeticException:"))
    state
  } andThen {
    val state = run("def foo = x")
    assertNotFoundError("x")
    state
  } andThen {
    run("x")
    assertNotFoundError("x")
  }

  @Test def i4416b = initially {
    val state = run("val a = 1234")
    val _ = storedOutput() // discard output
    state
  } andThen {
    val state = run("val a = 1; val x = ???; val y = x")
    val all = lines()
    assertEquals(3, all.length)
    assertEquals("scala.NotImplementedError: an implementation is missing", all.head)
    state
  } andThen {
    val state = run("x")
    assertNotFoundError("x")
    state
  } andThen {
    val state = run("y")
    assertNotFoundError("y")
    state
  } andThen {
    run("a")   // `a` should retain its original binding
    assertEquals("val res0: Int = 1234", storedOutput().trim)
  }

  @Test def i4416_imports = initially {
    run("import scala.collection.mutable")
  } andThen {
    val state = run("import scala.util.Try; val x = ???")
    val _ = storedOutput() // discard output
    state
  } andThen {
    run(":imports")  // scala.util.Try should not be imported
    assertEquals("import scala.collection.mutable", storedOutput().trim)
  }

  @Test def i4416_types_defs_aliases = initially {
    val state =
      run("""|type Foo = String
             |trait Bar
             |def bar: Bar = ???
             |val x = ???
             |""".stripMargin)
    val all = lines()
    assertEquals(3, all.length)
    assertEquals("scala.NotImplementedError: an implementation is missing", all.head)
    assert("type alias in failed wrapper should not be rendered",
      !all.exists(_.startsWith("// defined alias type Foo = String")))
    assert("type definitions in failed wrapper should not be rendered",
      !all.exists(_.startsWith("// defined trait Bar")))
    assert("defs in failed wrapper should not be rendered",
      !all.exists(_.startsWith("def bar: Bar")))
    state
  } andThen {
    val state = run("def foo: Foo = ???")
    assertNotFoundError("type Foo")
    state
  } andThen {
    val state = run("type B = Bar")
    assertNotFoundError("type Bar")
    state
  } andThen {
    run("bar")
    assertNotFoundError("bar")
  }

  @Test def i14473 = initially {
    run("""val (x,y) = (if true then "hi" else (42,17)): @unchecked""")
    val all = lines()
    assertEquals(2, all.length)
    assertEquals("scala.MatchError: hi (of class java.lang.String)", all.head)
  }

  @Test def i14701 = initially {
    val state = run("val _ = ???")
    val all = lines()
    assertEquals(3, all.length)
    assertEquals("scala.NotImplementedError: an implementation is missing", all.head)
    state
  } andThen {
    run("val _ = assert(false)")
    val all = lines()
    assertEquals(3, all.length)
    assertEquals("java.lang.AssertionError: assertion failed", all.head)
  }

  @Test def `i13097 expect lambda after colon` = contextually:
    assert(ParseResult.isIncomplete("val x = List(42).foreach:"))

  @Test def `i13097 expect template after colon` = contextually:
    assert(ParseResult.isIncomplete("class C:"))

  @Test def `i26585 expect more members in braceless template` = contextually:
    assert(ParseResult.isIncomplete("class C:\n  private var i = 0"))
    assert(ParseResult.isIncomplete("class C:\n  private var i = 0\n  def get = i"))
    assertFalse(ParseResult.isIncomplete("class C:\n  private var i = 0\n"))

  @Test def i15562: Unit = initially {
    val s1 = run("List(1, 2).filter(_ % 2 == 0).foreach(println)")
    assertEquals("2", storedOutput().trim)
    s1
  } andThen { s1 ?=>
    val comp = tabComplete("List(1, 2).filter(_ % 2 == 0).fore")
    assertEquals(List("foreach"), comp.distinct)
    s1
  } andThen {
    val s2 = run("List(1, 2).filter(_ % 2 == 0).foreach(println)")
    assertEquals("2", storedOutput().trim)
    s2
  }

  @Test def i15562b: Unit = initially {
    val s1 = run("List(1, 2).filter(_ % 2 == 0).foreach(println)")
    assertEquals("2", storedOutput().trim)
    s1
  } andThen { s1 ?=>
    val comp = tabComplete("val x = false + true; List(1, 2).filter(_ % 2 == 0).fore")
    assertEquals(List("foreach"), comp.distinct)
    s1
  } andThen {
    val s2 = run("List(1, 2).filter(_ % 2 == 0).foreach(println)")
    assertEquals("2", storedOutput().trim)
    s2
  }

  @Test def `i17333 print null result of toString`: Unit =
    initially:
      run("import scala.language.unsafeNulls; val tpolecat = new Object { override def toString(): String = null }")
    .andThen:
      val last = lines().last
      assertTrue(last, last.startsWith("val tpolecat: Object = null"))

  @Test def `i17333 print toplevel object with null toString`: Unit =
    initially:
      run("import scala.language.unsafeNulls; object tpolecat { override def toString(): String = null }")
    .andThen:
      run("tpolecat")
      val last = lines().last
      assertTrue(last, last.startsWith("val res0: tpolecat.type = null"))

  @Test def `i21431 filter out best effort options`: Unit =
    initially:
      run(":settings -Ybest-effort -Ywith-best-effort-tasty")
    .andThen:
      run("0") // check for crash
      val last = lines()
      assertTrue(last(0), last(0) == ("Options incompatible with repl will be ignored: -Ybest-effort, -Ywith-best-effort-tasty"))
      assertTrue(last(1), last(1) == ("val res0: Int = 0"))

  @Test def `i9879`: Unit = initially:
    run {
      """|opaque type A = Int; def getA: A = 0
         |object Wrapper { opaque type A = Int; def getA: A = 1 }
         |val x = getA
         |val y = Wrapper.getA""".stripMargin
    }
    val expected = List(
      "def getA: A",
      "// defined object Wrapper",
      "val x: A = 0",
      "val y: Wrapper.A = 1"
    )
    assertEquals(expected, lines())

  @Test def `i9879b`: Unit = initially:
    run {
      """|def test =
         |  type A = Int
         |  opaque type B = String
         |  object Wrapper { opaque type C = Int }
         |  ()""".stripMargin
    }
    val all = lines()
    assertEquals(6, all.length)
    assertTrue(all.head.startsWith("-- [E103] Syntax Error"))
    assertTrue(all.exists(_.trim().startsWith("|  Illegal start of statement: this modifier is not allowed here")))

  @Test def `i16250a`: Unit =
    initially:
      run("import language.experimental.captureChecking")
    .andThen:
      assertEquals("", storedOutput().trim)
      // Verify capture checking syntax is accepted in subsequent inputs
      run("def foo[C^](x: AnyRef^{C}): AnyRef^{x} = x")
      assertEquals(
        "def foo[C^](x: AnyRef^{C}): AnyRef^{x}",
        storedOutput().trim)

  @Test def `i16250b`: Unit =
    initially:
      run("import language.experimental.pureFunctions")
    .andThen:
      assertEquals("", storedOutput().trim)
      // Pure function arrow syntax requires pureFunctions
      run("val f: Int -> Int = (x: Int) => x + 1")
      assertTrue("(?s)val f: Int -> Int = Lambda[$/].*".r.matches(storedOutput()))

  @Test def `i16250c`: Unit =
    initially:
      run("import language.experimental.separationChecking")
    .andThen:
      assertEquals("", storedOutput().trim)
      // separationChecking implies captureChecking
      run("def foo[C^](x: AnyRef^{C}): AnyRef^{x} = x")
      assertEquals(
        "def foo[C^](x: AnyRef^{C}): AnyRef^{x}",
        storedOutput().trim)

  @Test def `i16250d`: Unit =
    initially:
      run("import language.experimental.safe")
    .andThen:
      assertEquals("", storedOutput().trim)
      // safe implies captureChecking
      run("def foo[C^](x: AnyRef^{C}): AnyRef^{x} = x")
      assertEquals(
        "def foo[C^](x: AnyRef^{C}): AnyRef^{x}",
        storedOutput().trim)

  @Test def `i16250e cc inferred capture sets on function types`: Unit =
    initially:
      run("import language.experimental.captureChecking")
    .andThen:
      assertEquals("", storedOutput().trim)
      // Return type is inferred — capture set {a} should still be displayed
      run("def mkFn(a: AnyRef^) = () => a.toString()")
      assertEquals(
        "def mkFn(a: AnyRef^): () ->{a} String",
        storedOutput().trim)

  @Test def `cc pretty print capturing types`: Unit =
    initially:
      run("import language.experimental.captureChecking")
    .andThen:
      assertEquals("", storedOutput().trim)
      // Multiple captures in a set
      run("def withCaps(a: AnyRef^, b: AnyRef^): AnyRef^{a, b} = a")
      assertEquals(
        "def withCaps(a: AnyRef^, b: AnyRef^): AnyRef^{a, b}",
        storedOutput().trim)

  @Test def `cc pretty print arrows with capture sets`: Unit =
    initially:
      run("import language.experimental.captureChecking")
    .andThen:
      assertEquals("", storedOutput().trim)
      // Function type with named capture set in arrow
      run("def impureFn(a: AnyRef^)(f: Int ->{a} Int): Int = f(0)")
      assertEquals(
        "def impureFn(a: AnyRef^)(f: Int ->{a} Int): Int",
        storedOutput().trim)

  @Test def `cc pretty print by-name with captures`: Unit =
    initially:
      run("import language.experimental.captureChecking")
    .andThen:
      assertEquals("", storedOutput().trim)
      run("def byName(a: AnyRef^)(f: ->{a} Int): Int = f")
      assertEquals(
        "def byName(a: AnyRef^)(f: () ?->{a} Int): Int",
        storedOutput().trim)

  @Test def `cc pretty print read-only captures`: Unit =
    initially:
      run("import language.experimental.captureChecking")
      run("import caps.Mutable")
    .andThen:
      storedOutput() // discard
      run("class Ref(var x: Int) extends Mutable; def readRef(r: Ref^{caps.any.rd}): Int = r.x")
      assertEquals(
        "// defined class Ref\ndef readRef(r: Ref^{any.rd}): Int",
        storedOutput().trim)

  @Test def `cc pretty print classifier restricted`: Unit =
    initially:
      run("import language.experimental.captureChecking")
      run("import caps.{SharedCapability, Classifier}")
    .andThen:
      storedOutput() // discard
      run("trait Control extends SharedCapability, Classifier; def restricted(f: () ->{caps.any.only[Control]} Unit): Unit = f()")
      assertEquals(
        "// defined trait Control\ndef restricted(f: () ->{any.only[Control]} Unit): Unit",
        storedOutput().trim)

  @Test def `cc pretty print capset var with bounds`: Unit =
    initially:
      run("import language.experimental.captureChecking")
    .andThen:
      assertEquals("", storedOutput().trim)
      // Vals must have capability type so they can be tracked
      run("val a: AnyRef^ = new Object; val b: AnyRef^ = new Object; def bounded[C^ <: {a, b}](x: AnyRef^{C}): AnyRef^{C} = x")
      val out = storedOutput().trim
      // Output starts with val lines containing runtime object hashes; assert on the def line
      assertTrue(s"expected bounded capset def, got: $out",
        out.contains("def bounded[C^ <: {a, b}](x: AnyRef^{C}): AnyRef^{C}"))

  @Test def `cc pretty print consume param`: Unit =
    initially:
      run("import language.experimental.captureChecking")
    .andThen:
      assertEquals("", storedOutput().trim)
      run("def sink(consume x: AnyRef^): Unit = ()")
      assertEquals(
        "def sink(consume x: Object^): Unit",
        storedOutput().trim)

  @Test def `cc pretty print pure arrows`: Unit =
    initially:
      run("import language.experimental.captureChecking")
    .andThen:
      assertEquals("", storedOutput().trim)
      run("def pure(f: Int -> Int): Int = f(0); def pureNoArgs(f: () -> Int): Int = f()")
      assertEquals(
        "def pure(f: Int -> Int): Int\ndef pureNoArgs(f: () -> Int): Int",
        storedOutput().trim)

  @Test def `cc pretty print context function with captures`: Unit =
    initially:
      run("import language.experimental.captureChecking")
    .andThen:
      assertEquals("", storedOutput().trim)
      run("def ctxFn(a: AnyRef^)(f: AnyRef^{a} ?=> Int): Int = f(using a)")
      assertEquals(
        "def ctxFn(a: AnyRef^)(f: (AnyRef^{a}) ?=> Int): Int",
        storedOutput().trim)

  @Test def `cc pretty print path-dependent captures`: Unit =
    initially:
      run("import language.experimental.captureChecking")
    .andThen:
      assertEquals("", storedOutput().trim)
      run("trait Nested { val c: AnyRef^; val next: Nested }; def pathDep(n: Nested^)(g: AnyRef^{n.c} => Any): Any = g(n.c)")
      assertEquals(
        "// defined trait Nested\ndef pathDep(n: Nested^)(g: AnyRef^{n.c} => Any): Any",
        storedOutput().trim)

  @Test def `cc pretty print fresh in result type`: Unit =
    initially:
      run("import language.experimental.captureChecking")
      run("import caps.{Mutable, fresh}")
    .andThen:
      storedOutput() // discard
      run("class Ref(var x: Int) extends Mutable; lazy val mkRef: () -> Ref^{fresh} = ???")
      assertEquals(
        "// defined class Ref\nlazy val mkRef: () -> Ref^{fresh}",
        storedOutput().trim)

  @Test def `cc uses clause on nested class`: Unit =
    initially:
      run("import language.experimental.captureChecking")
    .andThen:
      storedOutput() // discard
      // Inner class uses the outer's capability — should be able to call methods on it
      run("class Outer(val io: AnyRef^) { class Inner uses io { def doIt: String = io.toString } }")
      assertEquals("// defined class Outer", storedOutput().trim)

  @Test def `cc uses clause with initially`: Unit =
    initially:
      run("import language.experimental.captureChecking")
      run("import caps.SharedCapability")
    .andThen:
      storedOutput() // discard
      // `uses c initially` means c is only available in the constructor, not in methods
      run("class Stream extends SharedCapability { def println(): Unit = () }")
    .andThen:
      storedOutput() // discard
      run("object Console extends SharedCapability { val out: Stream = new Stream(); def println(): Unit = out.println() }")
    .andThen:
      storedOutput() // discard
      // uses Console initially: constructor can use Console, methods cannot
      run("object Greeter uses Console initially { Console.println(); def greet(): Unit = () }")
      assertEquals("// defined object Greeter", storedOutput().trim)

  @Test def `cc Mutable class with update def`: Unit =
    initially:
      run("import language.experimental.captureChecking")
      run("import caps.Mutable")
    .andThen:
      storedOutput() // discard
      run("class Ref(init: Int) extends Mutable { private var current = init; def get: Int = current; update def put(x: Int): Unit = current = x }")
      assertEquals(
        "// defined class Ref",
        storedOutput().trim)

  @Test def `cc Mutable class pretty print update method`: Unit =
    initially:
      run("import language.experimental.captureChecking")
      run("import caps.Mutable")
    .andThen:
      storedOutput() // discard
      // Define a Mutable class and a function that takes a mutable ref
      run("class Ref(init: Int) extends Mutable { private var current = init; def get: Int = current; update def put(x: Int): Unit = current = x }")
    .andThen:
      storedOutput() // discard
      run("def setRef(r: Ref^)(v: Int): Unit = r.put(v)")
      assertEquals(
        "def setRef(r: Ref^)(v: Int): Unit",
        storedOutput().trim)

  @Test def `cc consume def on method`: Unit =
    initially:
      run("import language.experimental.captureChecking")
      run("import caps.Mutable")
    .andThen:
      storedOutput() // discard
      run("trait Sink extends Mutable { consume def close: Unit }")
      assertEquals(
        "// defined trait Sink",
        storedOutput().trim)

  @Test def `cc type member Cap^`: Unit =
    initially:
      run("import language.experimental.captureChecking")
    .andThen:
      storedOutput() // discard
      run("trait Reactor { type Cap^; def handler: () ->{Cap} Unit }")
      assertEquals(
        "// defined trait Reactor",
        storedOutput().trim)

  @Test def `cc pretty print consume def on method`: Unit =
    initially:
      run("import language.experimental.captureChecking")
      run("import caps.Mutable")
    .andThen:
      storedOutput() // discard
      run("trait Sink extends Mutable { consume def close: Unit; consume def transfer: Sink^ }")
    .andThen:
      assertEquals("// defined trait Sink", storedOutput().trim)
      run("def closeSink(consume s: Sink^): Unit = s.close")
      assertEquals("def closeSink(consume s: Sink^): Unit", storedOutput().trim)

  @Test def `cc pretty print type member Cap^`: Unit =
    initially:
      run("import language.experimental.captureChecking")
    .andThen:
      storedOutput() // discard
      run("trait Reactor { type Cap^; def handler: () ->{Cap} Unit }")
      assertEquals(
        "// defined trait Reactor",
        storedOutput().trim)

  @Test def `cc pretty print ExclusiveCapability with consume val`: Unit =
    initially:
      run("import language.experimental.captureChecking")
      run("import caps.{Mutable, ExclusiveCapability}")
    .andThen:
      storedOutput() // discard
      run("class Ref(init: Int) extends Mutable { private var current = init; def get: Int = current; update def put(x: Int): Unit = current = x }")
    .andThen:
      storedOutput() // discard
      run("class Owned(consume val inner: Ref^) extends ExclusiveCapability")
      assertEquals(
        "// defined class Owned",
        storedOutput().trim)

  @Test def `cc separation checking accepts valid code`: Unit =
    initially:
      run("import language.experimental.separationChecking")
    .andThen:
      storedOutput() // discard
      // separationChecking implies captureChecking; verify CC syntax works
      run("def foo[C^](x: AnyRef^{C}): AnyRef^{x} = x")
      assertEquals(
        "def foo[C^](x: AnyRef^{C}): AnyRef^{x}",
        storedOutput().trim)

  @Test def `cc multi-line materialized inferred types`: Unit =
    initially:
      run("import language.experimental.captureChecking")
    .andThen:
      run("import caps.{Mutable, ExclusiveCapability}")
    .andThen:
      storedOutput() // discard
      run("""class Ref extends Mutable {
            |  var x = 0
            |  def get: Int = x
            |  update def put(y: Int): Unit = x = y
            |}
            |class Counter extends ExclusiveCapability {
            |  val count = Ref()
            |  val incr = () => count.put(count.get + 1)
            |  val read = () => count.get
            |}
            |inline def mkIncr(c: Counter^) = c.incr""".stripMargin)
    .andThen:
      assertTrue(storedOutput().contains("// defined class Counter"))
      run("""def ok(c: Counter^): Unit = {
            |  val _: () ->{c} Unit = c.incr
            |  val _: () ->{c.rd} Int = c.read
            |  val _: () ->{c} Unit = mkIncr(c)
            |}""".stripMargin)
    .andThen:
      assertEquals("def ok(c: Counter^): Unit", storedOutput().trim)
      run("def bad(c: Counter^): () -> Unit = c.incr")
    .andThen:
      val out = storedOutput()
      assertTrue(s"expected capture error, got:\n$out",
        out.contains("cannot flow into capture set {}"))
      run("def badInline(c: Counter^): () -> Unit = mkIncr(c)")
    .andThen:
      val out = storedOutput()
      assertTrue(s"expected capture error for inline def, got:\n$out",
        out.contains("cannot flow into capture set {}"))

  @Test def `cc multi-line materialized self types and dependent methods`: Unit =
    initially:
      run("import language.experimental.captureChecking")
    .andThen:
      run("import caps.{Mutable, ExclusiveCapability}")
    .andThen:
      storedOutput() // discard
      run("""class File extends ExclusiveCapability
            |class Ref extends Mutable { var x = 0; def get: Int = x }
            |class Outer(val a: File^, val b: File^, val c: File^) {
            |  trait Base1 { self: Base1^{a, b} => }
            |  trait Base2 { self: Base2^{a, c} => }
            |  open class Sub extends Base1, Base2 { val x = () => a }
            |}
            |open class NamedSelf(f: File^) { self => val g = () => f }
            |def mkReader(r: Ref^) = () => r.get""".stripMargin)
    .andThen:
      assertTrue(storedOutput().contains("// defined class NamedSelf"))
      run("""def ok(o: Outer, f: File^, r: Ref^): Unit = {
            |  class GoodSub extends o.Sub { self: GoodSub^{o.a} => }
            |  class GoodNamed extends NamedSelf(f)
            |  val _: () ->{r.rd} Int = mkReader(r)
            |}""".stripMargin)
    .andThen:
      val out = storedOutput().trim
      assertTrue(s"expected ok definition, got:\n$out", out.startsWith("def ok("))
      run("""def badSub(o: Outer): Unit = {
            |  class BadSub extends o.Sub { self: BadSub^{o.a, o.b} => }
            |}""".stripMargin)
    .andThen:
      val out = storedOutput()
      assertTrue(s"expected self-type capture error, got:\n$out",
        out.contains("does not conform to self type"))
      run("""def badSubInferred(o: Outer): Unit = {
            |  class BadSub2 extends o.Sub { val y = o.b }
            |}""".stripMargin)
    .andThen:
      val out = storedOutput()
      assertTrue(s"expected inferred self-type capture error, got:\n$out",
        out.contains("does not conform to self type") || out.contains("not included in the allowed capture set"))
      run("def badReader(r: Ref^): () -> Int = mkReader(r)")
    .andThen:
      val out = storedOutput()
      assertTrue(s"expected capture error for dependent method, got:\n$out",
        out.contains("cannot flow into capture set {}"))

  @Test def `cc multi-line materialized mutable var setter`: Unit =
    initially:
      run("import language.experimental.captureChecking")
    .andThen:
      run("import caps.{Stateful, ExclusiveCapability}")
    .andThen:
      storedOutput() // discard
      run("""class File extends ExclusiveCapability
            |class Pair(val f: () => File^)
            |class VarHolder(val f: File^) extends Stateful {
            |  var fn = () => f
            |  var curPair = Pair(() => f)
            |}""".stripMargin)
    .andThen:
      assertTrue(storedOutput().contains("// defined class VarHolder"))
      run("""def okVar(vh: VarHolder^): Unit = {
            |  vh.fn = () => vh.f
            |  vh.fn_=(() => vh.f)
            |  vh.curPair = Pair(() => vh.f)
            |  vh.curPair_=(Pair(() => vh.f))
            |  val _: () ->{vh.f} File^{vh.f} = vh.fn
            |  val _: () ->{vh.f} File^{vh.f} = vh.curPair.f
            |}""".stripMargin)
    .andThen:
      val out = storedOutput().trim
      assertTrue(s"expected okVar definition, got:\n$out", out.startsWith("def okVar("))
      run("""def badVar(vh: VarHolder^, other: File^): Unit = {
            |  vh.fn = () => other
            |}""".stripMargin)
    .andThen:
      val out = storedOutput()
      assertTrue(s"expected capture error for var assignment, got:\n$out",
        out.contains("not included in the allowed capture set") || out.contains("cannot flow into capture set"))
      run("""def badSetter(vh: VarHolder^, other: File^): Unit = {
            |  vh.fn_=(() => other)
            |}""".stripMargin)
    .andThen:
      val out = storedOutput()
      assertTrue(s"expected capture error for var setter, got:\n$out",
        out.contains("not included in the allowed capture set") || out.contains("cannot flow into capture set"))
      run("""def badPairSetter(vh: VarHolder^, other: File^): Unit = {
            |  vh.curPair_=(Pair(() => other))
            |}""".stripMargin)
    .andThen:
      val out = storedOutput()
      assertTrue(s"expected capture error for curPair setter, got:\n$out",
        out.contains("not included in the allowed capture set") || out.contains("cannot flow into capture set"))

  @Test def `i16250 nested global language imports error`: Unit = initially:
    for feature <- List("captureChecking", "pureFunctions", "separationChecking", "safe") do
      run(s"def test = { import language.experimental.$feature; 1 }")
      assertTrue(s"expected toplevel error for $feature",
        storedOutput().contains("this language import is only allowed at the toplevel"))

  @Test def `i22844 regression colon eol`: Unit = initially:
    run:
      """|println:
         |  "hello, world"
         |""".stripMargin // outdent, but this test does not exercise the bug
    assertEquals(List("hello, world"), lines())

  @Test def `i22844b regression colon arrow eol`: Unit = contextually:
    assertTrue(ParseResult.isIncomplete("List(42).map: x =>"))

  // i24142: Colon operator at line beginning should be treated as Scala code, not REPL command
  @Test def `i24142 cons operator`: Unit = initially:
    run("::(1, Nil)")
    assertEquals("val res0: ::[Int] = List(1)", storedOutput().trim)

  @Test def `i24142 symbolic identifier starting with colon`: Unit = initially:
    // Test a custom identifier starting with :
    run("val `:test` = 42")
    assertEquals("val :test: Int = 42", storedOutput().trim)

  @Test def `i24142 colon as infix`: Unit = initially:
    run("1 :: 2 :: Nil")
    assertEquals("val res0: List[Int] = List(1, 2)", storedOutput().trim)

  @Test def `i24142 commands still work`: Unit = initially:
    run(":help")
    assertTrue(storedOutput().contains("The REPL has several commands available"))

  @Test def `i24142 abbreviated commands still work`: Unit = initially:
    run(":he")
    assertTrue(storedOutput().contains("The REPL has several commands available"))

  @Test def `i25116 LazyList printing`: Unit = initially:
    run:
      """
      |lazy val foo = println(23)
      |foo #:: LazyList.empty
      |""".stripMargin
    val expected = List(
      "lazy val foo: Unit",
      "val res0: LazyList[Unit] = LazyList(<not computed>)"
    )
    assertEquals(expected, lines())

  @Test def `i25691 scala xml printing`: Unit = initially:
    run:
      """
      |import scala.xml.*
      |<foo/>
      |""".stripMargin
    val expected = List(
      "val res0: Elem = <foo/>"
    )
    assertEquals(expected, lines())

object ReplCompilerTests:

  private val pattern = Pattern.compile("\\r[\\n]?|\\n");

  // Ensure 'expected' and 'actual' contain the same line separator(s).
  def assertMultiLineEquals(expected: String, actual: String): Unit =
    val expected0 = pattern.matcher(expected).replaceAll(System.lineSeparator)
    val actual0 = pattern.matcher(actual).replaceAll(System.lineSeparator)
    assertEquals(expected0, actual0)

end ReplCompilerTests

class ReplXPrintTyperTests extends ReplTest(ReplTest.defaultOptions :+ "-Vprint:typer"):
  @Test def i9111 = initially {
    run("""|enum E {
           |  case A
           |}""".stripMargin)
    assert(storedOutput().trim().endsWith("// defined class E"))
  }

  @Test def i10883 = initially {
    run("val a = 42")
    assert(storedOutput().trim().endsWith("val a: Int = 42"))
  }
end ReplXPrintTyperTests

class ReplVerboseTests extends ReplTest(ReplTest.defaultOptions :+ "-verbose"):
  @Test def i9111 = initially {
    run("""|enum E {
           |  case A
           |}""".stripMargin)
    assert(storedOutput().trim().endsWith("// defined class E"))
  }

  @Test def i10883 = initially {
    run("val a = 42")
    assert(storedOutput().trim().endsWith("val a: Int = 42"))
  }

  @Test def `i4393-incomplete-catch`: Unit = contextually {
    assert(ParseResult.isIncomplete("""|try {
                                       |  ???
                                       |} catch""".stripMargin))
    assert(ParseResult.isIncomplete("""|try {
                                       |  ???
                                       |} catch {""".stripMargin))
  }

end ReplVerboseTests

class ReplHighlightTests extends ReplTest(ReplTest.defaultOptions.filterNot(_.startsWith("-color")) :+ "-color:always"):
  @Test def i18596: Unit = initially:
    run("""(1 to 500).foldRight("x") { case (_, n) => s"<x>$n</x>" }""")

  @Test def i16904: Unit = initially:
    run(""""works not fine"* 10000""")

    run("""
      case class Tree(left: Tree, right: Tree)
      def deepTree(depth: Int): Tree
      deepTree(300)""")

class ReplUnrollTests extends ReplTest(ReplTest.defaultOptions ++ Seq("-preview", "-Vprint:pickler")):
  override val redirectOutput = true
  @Test def i23408: Unit = initially:
    run("""
      import scala.annotation.unroll
      case class Foo(x: Int, @unroll y: Option[String] = None)"""
    )
    val expected = List(
      "def copy(x: Int, y: Option[String]): Foo = new Foo(x, y)",
      "def copy(x: Int): Foo = this.copy(x, this.copy$default$2)",
      "def copy$default$1: Int @uncheckedVariance = Foo.this.x",
      "def copy$default$2: Option[String] @uncheckedVariance = Foo.this.y",
      "def apply(x: Int, y: Option[String]): Foo = new Foo(x, y)",
      "def apply(x: Int): Foo = this.apply(x, Foo.$lessinit$greater$default$2)",
      """def fromProduct(x$0: Product): Foo.MirroredMonoType = {
          val arity: Int = x$0.productArity
          val x$1: Int = x$0.productElement(0).$asInstanceOf[Int]
          val y$1: Option[String] = (if arity > 1 then x$0.productElement(1) else Foo.$lessinit$greater$default$2).$asInstanceOf[Option[String]]
          new Foo(x$1, y$1)
        }"""
    )
    def trimWhitespaces(input: String): String = input.replaceAll("\\s+", " ")
    val output = storedOutput()
    val normalizedOutput = trimWhitespaces(output)
    expected.foreach: defn =>
      val normalizedDefn = trimWhitespaces(defn)
      assertTrue(
        s"Output: '$output' did not contain expected definition: ${defn}",
        normalizedOutput.contains(normalizedDefn)
      )

class ReplInferUnionTests extends ReplTest(ReplTest.defaultOptions :+ "-Wall"):
  @Test def i25991: Unit = initially:
    run("""Some(42).contains("answer")""")
    val expected =
      """#1 warning found
         #-- [E225] Type Warning: --------------------------------------------------------
         #1 |Some(42).contains("answer")
         #  |^^^^^^^^^^^^^^^^^
         #  |A type argument was inferred to be union type Int | String
         #  |This may indicate a programming error.
         #val res0: Boolean = false""".stripMargin('#')
    assertEquals(expected, storedOutput().trim())

class ReplPrintDimentionsTests extends ReplTest(ReplTest.defaultOptions) {
  private def runTest(settings: List[String], expected: String): Unit =
    resetToInitial(settings)

    initially:
      run("""
        case class Test(i: Int, s: String)
        val t = Test(1, "test")""")

      assertEquals("// defined case class Test\n" + expected, storedOutput().trim())

  @Test def testDefaults =
    runTest(Nil, """val t: Test = Test(i = 1, s = "test")""")

  @Test def testWidth =
    runTest(
      List("-pagewidth", "15"),
      """
        |val t: Test = Test(
        |  i = 1,
        |  s = "test"
        |)""".stripMargin.trim
    )

  @Test def testWidthAndHeight =
    runTest(
      List("-pagewidth", "15", "-Xrepl-print-height", "3"),
      """
        |val t: Test = Test(
        |  i = 1,
        |...""".stripMargin.trim
    )
}
