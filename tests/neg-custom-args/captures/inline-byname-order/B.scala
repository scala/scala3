import language.experimental.captureChecking

inline def pureInlineByName[T](inline value: -> T): T = value
