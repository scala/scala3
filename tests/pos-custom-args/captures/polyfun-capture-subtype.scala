import language.experimental.captureChecking

class File:
  def use(): Unit = ()

def ok1(f: File^): ([T] -> () ->{f} Unit)^{f} =
  [T] => () => f.use()

def ok2(f: File^, pf: ([T] -> () -> Unit)^{f}): ([T] -> () -> Unit)^{f} = pf

def ok3(f: File^, pf: [T] -> () -> Unit): ([T] -> () -> Unit)^{f} = pf

def ok4(f: File^, pf: ([C^] -> () ->{C} Unit)^{f}): ([C^] -> () ->{C} Unit)^{f} = pf

def ok5(pf: [T] -> () -> Unit): [T] -> () -> Unit = pf
