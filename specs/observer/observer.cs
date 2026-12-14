using System;
using System.Diagnostics;
using System.Text;
using System.IO;
using System.Linq;
using System.Reflection;
static class Observer {
    static string Quote(string s) {
        var b=new StringBuilder("\""); int n=0;
        foreach (char c in s) {
            if (c=='\\') { n++; continue; }
            b.Append('\\',c=='"' ? 2*n+1 : n); b.Append(c); n=0;
        }
        b.Append('\\',2*n); b.Append('"'); return b.ToString();
    }
    static int Main(string[] args) {
        var script=Path.Combine(Path.GetDirectoryName(Assembly.GetExecutingAssembly().Location),"observe.py");
        var cmd=new ProcessStartInfo(Environment.GetEnvironmentVariable("SAPI_OBSERVER_PYTHON"),String.Join(" ", new[]{script}.Concat(args).Select(Quote)));
        cmd.UseShellExecute=false;
        using(var child=Process.Start(cmd)) {child.WaitForExit();return child.ExitCode;}
    }
}

