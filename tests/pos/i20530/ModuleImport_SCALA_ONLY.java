import module java.base;
import module java.base; // importing a module more than once is allowed

public class ModuleImport_SCALA_ONLY {
    public List<String> xs = new ArrayList<String>();   // java.util
    public Path p = Paths.get("x");                     // java.nio.file
    public BigDecimal d = BigDecimal.ONE;               // java.math
    public Charset cs = StandardCharsets.UTF_8;         // java.nio.charset
}
