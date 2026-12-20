package test
import language.experimental.captureChecking
import language.experimental.separationChecking

object Console extends caps.SharedCapability:
    def println() = ()

class C:
    class D uses Console:
        def f() = Console.println()  // error
