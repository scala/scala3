package q
import language.experimental.captureChecking
import p.*

def testOk(io: File^) =
  O.mk1(io).get(io)
  O.mk2(io).get(io)
  O.mk3(io).get(io)

def testErr(io: File^, other: File^) =
  O.mk1(io).get(other) // error
  O.mk2(io).get(other) // error
  O.mk3(io).get(other) // error
