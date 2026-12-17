import language.experimental.errorHandling
import language.strictEquality

def f1(a: Int?, b: Int) = a == b
def f2(a: Int, b: Int?) = a == b
def f3(a: Int?, b: Int?) = a == b
def f4(a: Int ? String, b: Int ? Boolean)(using CanEqual[String, Boolean]) = a == b


// def f(a: (String | Null)?, b: (String | Null)?) = a == b
// def g(a: (String | Null), b: (String | Null)) = a == b
