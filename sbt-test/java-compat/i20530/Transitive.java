import module java.sql;

public class Transitive {
    public static Logger logger() { return Logger.getLogger("i20530"); }

    public static Document document() throws ParserConfigurationException {
        return DocumentBuilderFactory.newInstance().newDocumentBuilder().newDocument();
    }
}
