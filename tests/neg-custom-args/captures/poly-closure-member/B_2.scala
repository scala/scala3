package q
import language.experimental.captureChecking
import p.*

def testOk(io: File^): File^{io} =
  O.l.head[{io}](io)

def testErr(io: File^): File =
  O.l.head[{io}](io) // error
