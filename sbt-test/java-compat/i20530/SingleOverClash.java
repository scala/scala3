import java.sql.Date; // resolves clash between java.util.Date (java.base) and java.sql.Date (java.sql)
import module java.base;
import module java.sql;

public class SingleOverClash {
    public static Date date() { return new Date(0L); }
}
