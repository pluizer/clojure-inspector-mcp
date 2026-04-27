package clojure_inspector_mcp;

import clojure.lang.*;

public class DebugSupport {
    private static volatile IFn breakFn = null;

    public static Object doBreak(Object coor, Object val, Object locals, Object STATE__) {
        if (breakFn == null)
            breakFn = (IFn)RT.var("clojure-inspector-mcp.debugger", "break");
        return breakFn.invoke(coor, val, locals, STATE__);
    }

    public static long doBreak(Object coor, long val, Object locals, Object STATE__) {
        return (long)doBreak(coor, Numbers.num(val), locals, STATE__);
    }

    public static double doBreak(Object coor, double val, Object locals, Object STATE__) {
        return (double)doBreak(coor, Numbers.num(val), locals, STATE__);
    }

    public static IPersistentMap assoc(Object map, Object key, Object value) {
        return ((IPersistentMap)map).assoc(Symbol.intern(null, (String)key), value);
    }

    public static IPersistentMap assoc(Object map, Object key, long value) {
        return assoc(map, key, Numbers.num(value));
    }

    public static IPersistentMap assoc(Object map, Object key, double value) {
        return assoc(map, key, Numbers.num(value));
    }
}
