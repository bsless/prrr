package io.github.bsless.prrr;
import java.io.IOException;
import java.io.Writer;

public class StringWriter {

    static public void writeEscaped(String s, Writer w) throws IOException {
        w.append('"');
        for (int i = 0; i < s.length(); i++) {
            char c = s.charAt(i);
            switch (c) {
                case '\n': w.write("\\n"); break;
                case '\r': w.write("\\r"); break;
                case '\t': w.write("\\t"); break;
                case '\\': w.write("\\\\"); break;
                case '\"': w.write("\\\""); break;
                case '\f': w.write("\\f"); break;
                case '\b': w.write("\\b"); break;
            default: w.append(c);
            }
        }
        w.append('"');
    }
}
