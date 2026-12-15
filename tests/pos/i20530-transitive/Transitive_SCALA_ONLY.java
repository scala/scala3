// java.sql requires transitive java.logging and java.xml
import module java.sql;

public class Transitive_SCALA_ONLY {
    public Connection conn = null;   // java.sql
    public Logger log = null;        // java.util.logging via java.logging
    public Node node = null;         // org.w3c.dom via java.xml
}
