// scalajs: --skip
//> using options -language:experimental.specializedTraits

inline trait T1[A: Specialized]

inline trait T2[B: Specialized]:
    def foo(x: T1[B]) = "bungle"

// Should be inlined by trait inlining then the inlined T1[Int] should be specialized.
class Bar extends T2[Int]          
@main def Test = 
    val fooMethods = classOf[Bar].getDeclaredMethods.iterator
        .filter(_.getName.startsWith("foo"))
        .map(m => m.getName -> m.getParameterTypes.head.getName)
        .toList
    assert(fooMethods.exists(_._2 == "T1$$sp$scala$Int"))
