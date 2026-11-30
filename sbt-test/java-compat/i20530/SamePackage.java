package app;

import module java.sql;

public class SamePackage {
    // app.Date, not java.sql.Date
    public static Date date() { return new Date(); }
}
