import language.experimental.captureChecking

def byName[T](value: => T): T = value
inline def inlineByName[T](inline value: => T): T = value
