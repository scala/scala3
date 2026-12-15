// `java.base` exports jdk.internal.misc only to named modules
import module java.base;

public class Qualified_SCALA_ONLY {
    public Unsafe u = null; // error
}
