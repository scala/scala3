class A[T]

class B extends A[?] // error: type argument must be fully defined

class C extends A[? >: Any <: Nothing]  // error: conflicting bounds // error: type argument must be fully defined
