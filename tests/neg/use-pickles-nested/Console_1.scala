package test
import language.experimental.captureChecking
object Console extends caps.SharedCapability:
    def println() = ()
