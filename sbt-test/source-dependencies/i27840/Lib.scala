import scala.compiletime.constValue

inline def inlineSize(): Int = constValue[Size]
