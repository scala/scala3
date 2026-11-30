import module java.base;

public class ModuleImport {
    public static List<String> list() { return List.of("a", "b"); }
    public static Path path() { return Path.of("a", "b"); }
    public static BigDecimal ten() { return BigDecimal.TEN; }
}
