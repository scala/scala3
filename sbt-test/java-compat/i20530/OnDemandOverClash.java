import java.util.*; // resolves clash between java.util.Date (java.base) and java.sql.Date (java.sql)
import module java.base;
import module java.sql;

public class OnDemandOverClash {
    public static Date date() { return new Date(0L); }
}
