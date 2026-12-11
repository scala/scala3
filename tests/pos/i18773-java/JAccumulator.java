public interface JAccumulator<T extends Number> {
  JAccumulator<T> observe(T n);
  JAccumulator<T> observe(java.math.BigInteger bi);
}
