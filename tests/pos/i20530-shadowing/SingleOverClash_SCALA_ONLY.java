// A single-type import resolves a clash between two module imports
import java.lang.reflect.Array;
import module java.base;
import module java.sql;

public class SingleOverClash_SCALA_ONLY {
    public Array a = null;
}
