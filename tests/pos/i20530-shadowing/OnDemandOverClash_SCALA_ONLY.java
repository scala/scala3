// On-demand import resolves a clash between two module imports
import java.lang.reflect.*;
import module java.base;
import module java.sql;

public class OnDemandOverClash_SCALA_ONLY {
    public Array a = null;
}
