import java.util.*; // shadows module-imported java.sql.Date
import module java.sql;

public class OnDemand {
    public static Date date() { return new Date(0L); }
}
