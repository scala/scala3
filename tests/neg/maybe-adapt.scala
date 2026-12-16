//> using options -Yexplicit-nulls
import language.experimental.errorHandling

// null is not a value of String ? Int, so String | Null does not adapt to it
def g(x: String | Null): String ? Int = x // error

// Maybe values are not widened again
def m(x: String?): (String?) ? Int = x // error

// No widening to types that only have a maybe type as upper bound
def u[U <: String?](): U = "a" // error
def v(x: String?): x.type = "a" // error

// AnyRef values may be maybe values at runtime (`Fail` / `Valid`), so they are not widened
def r(x: AnyRef): AnyRef ? Int = x // error
