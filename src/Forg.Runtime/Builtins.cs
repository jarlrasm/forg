using System.Numerics;

namespace Forg.Runtime;

public static class Builtins
{
    private static object F(object o) => Thunk.Force(o);
    private static string Str(object o) => (string)F(o);
    private static BigInteger Int(object o) => Prims.Big(o);

    private static readonly Dictionary<string, object> Core = new()
    {
        ["Console.print"] = Fn.Of((s, w) => Effects.Do(w, "Console.print",
            () => Console.Out.WriteLine(Str(s)),
            sim => Simulation.Print(Str(s)))),
        ["Console.printError"] = Fn.Of((s, w) => Effects.Do(w, "Console.printError",
            () => Console.Error.WriteLine(Str(s)),
            sim => Simulation.PrintError(Str(s)))),
        ["Time.sleep"] = Fn.Of((ms, w) =>
        {
            var call = ((World)F(w)).Call;
            return Effects.Do(w, "Time.sleep", () =>
                {
                    if (call.Token.WaitHandle.WaitOne((int)Int(ms))) throw new CallCancelledException();
                },
                sim =>
                {
                    sim.Clock += (long)Int(ms);
                    return Simulation.Sleep(Int(ms));
                });
        }),
        ["Time.now"] = Fn.Of((k, w) => Effects.WithResult(w, "Time.now",
            () => Prims.IntOf(DateTimeOffset.UtcNow.ToUnixTimeMilliseconds()),
            sim => (null, Prims.IntOf(sim.Clock)),
            k)),
        ["Time.monotonic"] = Fn.Of((k, w) => Effects.WithResult(w, "Time.monotonic",
            () => Prims.IntOf(Environment.TickCount64),
            sim => (null, Prims.IntOf(sim.Clock)),
            k)),
        ["simulate"] = Fn.Of((input, effect) => Simulation.Run(input, effect)),
        ["simulateValue"] = Fn.Of((input, effect) => Simulation.RunValue(input, effect)),

        ["Ref.new"] = Fn.Of((value, k, w) => Effects.WithResult(w, "Ref.new",
            () => new Ref(value),
            sim => (null, new Ref(value)),
            k)),
        ["Ref.read"] = Fn.Of((r, k, w) =>
        {
            var re = (Ref)F(r);
            return Effects.WithResult(w, "Ref.read", () => re.Value, sim => (null, re.Value), k, re);
        }),
        ["Ref.write"] = Fn.Of((r, value, w) =>
        {
            var re = (Ref)F(r);
            return Effects.Do(w, "Ref.write", () => re.Value = value, sim =>
            {
                re.Value = value;
                return null;
            }, re);
        }),
        ["Ref.modify"] = Fn.Of((r, f, k, w) =>
        {
            var re = (Ref)F(r);
            object Modify()
            {
                var next = F(Fn.Call(f, re.Value));
                re.Value = next;
                return next;
            }
            return Effects.WithResult(w, "Ref.modify", Modify, sim => (null, Modify()), k, re);
        }),

        ["Call.current"] = Fn.Of((k, w) =>
        {
            var world = (World)F(w);
            return Fn.Call(Fn.Call(k, world.Call), world);
        }),
        ["Call.cancel"] = Fn.Of((c, w) =>
        {
            var call = (Call)F(c);
            return Effects.Do(w, "Call.cancel", call.Cancel, sim =>
            {
                sim.Record(Simulation.Cancel);
                call.Cancel();
                return null;
            });
        }),
        ["Call.timeout"] = Fn.Of((ms, w) =>
        {
            var call = ((World)F(w)).Call;
            return Effects.Do(w, "Call.timeout", () => call.CancelAfter((int)Int(ms)), sim => null);
        }),
        ["Call.onCancel"] = Fn.Of((cleanup, w) =>
        {
            var world = (World)F(w);
            world.Call.OnCancel(cleanup);
            return world;
        }),
        ["Call.label"] = Fn.Of((label, w) =>
        {
            var world = (World)F(w);
            world.Call.Label = Str(label);
            return world;
        }),

        ["show"] = Fn.Of(v => Prims.Show(v)),
        ["compare"] = Fn.Of((a, b) => Prims.IntOf(Prims.Compare(a, b))),
        ["String.length"] = Fn.Of(s => Prims.IntOf(CodePointCount(Str(s)))),
        ["String.trim"] = Fn.Of(s => Str(s).Trim()),
        ["String.toUpper"] = Fn.Of(s => Str(s).ToUpperInvariant()),
        ["String.toLower"] = Fn.Of(s => Str(s).ToLowerInvariant()),
        ["String.join"] = Fn.Of((sep, xs) => string.Join(Str(sep), Data.Enumerate(xs).Select(Str))),
        ["String.split"] = Fn.Of((sep, s) => Data.FromEnumerable(Str(s).Split(Str(sep)))),
        ["String.toInt"] = Fn.Of(s => BigInteger.TryParse(Str(s).Trim(), System.Globalization.NumberStyles.AllowLeadingSign,
            System.Globalization.CultureInfo.InvariantCulture, out var i) ? Data.Just(Prims.Int(i)) : Data.Nothing),
        ["String.fromInt"] = Fn.Of(i => Int(i).ToString(System.Globalization.CultureInfo.InvariantCulture)),
        ["String.codePoints"] = Fn.Of(s => CodePointList(Str(s))),
        ["String.fromCodePoints"] = Fn.Of(xs => FromCodePoints(Data.Enumerate(xs).Select(Int))),
        ["String.chars"] = Fn.Of(s => Data.FromEnumerable(Str(s).EnumerateRunes().Select(r => (object)r.ToString()))),
        ["String.slice"] = Fn.Of((start, end, s) =>
        {
            var cps = CodePoints(Str(s));
            var from = Clamp(Int(start), cps.Length);
            var to = Math.Max(from, Clamp(Int(end), cps.Length));
            return FromCodePoints(cps[from..to].Select(c => new BigInteger(c)));
        }),
        ["String.contains"] = Fn.Of((needle, s) => Str(s).Contains(Str(needle), StringComparison.Ordinal)),
        ["String.startsWith"] = Fn.Of((prefix, s) => Str(s).StartsWith(Str(prefix), StringComparison.Ordinal)),
        ["String.endsWith"] = Fn.Of((suffix, s) => Str(s).EndsWith(Str(suffix), StringComparison.Ordinal)),
        ["String.indexOf"] = Fn.Of((needle, s) =>
        {
            var text = Str(s);
            var i = text.IndexOf(Str(needle), StringComparison.Ordinal);
            return i < 0 ? Data.Nothing : Data.Just(Prims.IntOf(CodePoints(text[..i]).Length));
        }),
        ["String.replace"] = Fn.Of((old, replacement, s) =>
            Str(old).Length == 0 ? Str(s) : Str(s).Replace(Str(old), Str(replacement), StringComparison.Ordinal)),
        ["String.repeat"] = Fn.Of((n, s) => Int(n) <= 0 ? "" : string.Concat(Enumerable.Repeat(Str(s), (int)Int(n)))),
        ["String.toFloat"] = Fn.Of(s =>
        {
            var text = Str(s).Trim();
            return System.Text.RegularExpressions.Regex.IsMatch(text, @"^[+-]?[0-9]+(\.[0-9]+)?([eE][+-]?[0-9]+)?$")
                ? Data.Just(double.Parse(text, System.Globalization.NumberStyles.Float, System.Globalization.CultureInfo.InvariantCulture))
                : Data.Nothing;
        }),

        ["Bytes.length"] = Fn.Of(b => Prims.IntOf(((Bytes)F(b)).Data.Length)),
        ["Bytes.get"] = Fn.Of((i, b) =>
        {
            var data = ((Bytes)F(b)).Data;
            var index = Int(i);
            if (index < 0 || index >= data.Length)
                throw new ForgRuntimeException($"Bytes.get: the index {index} is outside the {data.Length} bytes.");
            return Prims.IntOf(data[(int)index]);
        }),
        ["Bytes.toList"] = Fn.Of(b => Data.FromEnumerable(((Bytes)F(b)).Data.Select(x => Prims.IntOf(x)))),
        ["Bytes.fromList"] = Fn.Of(xs => new Bytes(ByteArray(xs))),
        ["Bytes.slice"] = Fn.Of((start, end, b) =>
        {
            var data = ((Bytes)F(b)).Data;
            var from = Clamp(Int(start), data.Length);
            var to = Math.Max(from, Clamp(Int(end), data.Length));
            return new Bytes(data[from..to]);
        }),
        ["Bytes.concat"] = Fn.Of(xs => new Bytes(Data.Enumerate(xs).SelectMany(b => ((Bytes)F(b)).Data).ToArray())),
        ["Bytes.fromString"] = Fn.Of(s => new Bytes(System.Text.Encoding.UTF8.GetBytes(Str(s)))),
        ["Bytes.toString"] = Fn.Of(b =>
        {
            try
            {
                return Data.Just(StrictUtf8.GetString(((Bytes)F(b)).Data));
            }
            catch (System.Text.DecoderFallbackException)
            {
                return Data.Nothing;
            }
        }),
        ["Bytes.toStringLossy"] = Fn.Of(b => System.Text.Encoding.UTF8.GetString(((Bytes)F(b)).Data)),
        ["Float.toBytes"] = Fn.Of(f => Data.FromEnumerable(BitConverter.GetBytes((double)F(f)).Select(b => Prims.IntOf(b)))),
        ["Char.isDigit"] = Fn.Of(c => IsAscii(c, ch => ch is >= '0' and <= '9')),
        ["Char.isAlpha"] = Fn.Of(c => IsAscii(c, ch => ch is >= 'a' and <= 'z' or >= 'A' and <= 'Z')),
        ["Char.isAlphaNum"] = Fn.Of(c => IsAscii(c, ch => ch is >= 'a' and <= 'z' or >= 'A' and <= 'Z' or >= '0' and <= '9')),
        ["Char.isSpace"] = Fn.Of(c => IsAscii(c, ch => ch is ' ' or '\t' or '\n' or '\r' or '\v' or '\f')),
        ["Char.isUpper"] = Fn.Of(c => IsAscii(c, ch => ch is >= 'A' and <= 'Z')),
        ["Char.isLower"] = Fn.Of(c => IsAscii(c, ch => ch is >= 'a' and <= 'z')),

        ["Int.toFloat"] = Fn.Of(i =>
        {
            var b = Int(i);
            return b >= long.MinValue && b <= long.MaxValue
                ? (double)(long)b
                : double.Parse(b.ToString(System.Globalization.CultureInfo.InvariantCulture), System.Globalization.CultureInfo.InvariantCulture);
        }),
        ["Float.round"] = Fn.Of(d => Prims.Int(new BigInteger(Math.Round((double)F(d))))),
        ["negate"] = Fn.Of(x => F(x) switch
        {
            long l when l != long.MinValue => Prims.IntOf(-l),
            long l => Prims.Int(-(BigInteger)l),
            BigInteger i => Prims.Int(-i),
            double d => -d,
            var o => throw new ForgRuntimeException($"Internal error: cannot negate {o.GetType().Name}")
        }),

        ["List.length"] = Fn.Of(Length),
        ["List.head"] = Fn.Of(xs => F(xs) is Data { Tag: 1 } d ? Data.Just(d[0]) : Data.Nothing),
        ["List.map"] = Fn.Of((f, xs) => Map(f, xs)),
        ["List.filter"] = Fn.Of((p, xs) => Filter(p, xs)),
        ["List.foldl"] = Fn.Of(FoldLeft),
        ["List.range"] = Fn.Of((from, to) => Range(Int(from), Int(to))),
        ["List.repeat"] = Fn.Of((n, x) => Data.FromEnumerable(Enumerable.Repeat(x, (int)Int(n)))),
        ["List.reverse"] = Fn.Of(Data.Reversed),
        ["List.take"] = Fn.Of((n, xs) => Take(F(n), xs)),
        ["List.cons"] = Fn.Of((x, xs) => Data.Cons(x, xs)),
        ["List.sum"] = Fn.Of(Sum),
        ["List.scan"] = Fn.Of((f, acc, xs) => Scan(f, acc, xs)),
    };

    private static readonly Dictionary<string, object> TargetOnly = WithHtmlElements(new()
    {
        ["Console.readLine"] = Fn.Of((k, w) => Effects.WithResult(w, "Console.readLine",
            () => StandardInput.ReadLine() ?? "",
            sim => (Simulation.ReadLine, sim.Input.Count > 0 ? sim.Input.Dequeue() : ""),
            k)),
        ["Console.readBytes"] = Fn.Of((count, k, w) => Effects.WithResult(w, "Console.readBytes",
            () => new Bytes(StandardInput.Read((int)Int(count))),
            sim => (Simulation.ReadLine, new Bytes(SimulatedBytes(sim.Input, (int)Int(count)))),
            k)),
        ["Console.write"] = Fn.Of((s, w) => Effects.Do(w, "Console.write",
            () => { Console.Out.Write(Str(s)); Console.Out.Flush(); },
            sim => Simulation.Print(Str(s)))),
        ["Console.lines"] = Fn.Of((k, w) => Effects.WithResult(w, "Console.lines",
            () => StandardInput.Lines(),
            sim => (null, Data.FromEnumerable(sim.Input.ToList().Select(s => (object)s))),
            k)),

        ["File.readText"] = Fn.Of((path, k, w) => Effects.WithResult(w, "File.readText",
            () =>
            {
                try
                {
                    return Data.Ok(File.ReadAllText(Str(path)));
                }
                catch (Exception e) when (e is IOException or UnauthorizedAccessException)
                {
                    return Data.Err(e.Message);
                }
            },
            sim => (Simulation.ReadFile(Str(path)),
                sim.Files.TryGetValue(Str(path), out var text) ? Data.Ok(text) : Data.Err($"Could not find file '{Str(path)}'.")),
            k)),
        ["Compiled.call"] = Fn.Of((assembly, global, input, limit) => Fn.Of((k, w) => Effects.WithResult(w, "Compiled.call",
            () => Compiled.Call(
                Data.Enumerate(assembly).Select(b => (byte)(int)Prims.Big(b)).ToArray(), Str(global), Str(input), (long)Prims.Big(limit)),
            _ => (null, Data.Err("Compiled code cannot run in a simulation.")),
            k))),
        ["File.readBytes"] = Fn.Of((path, k, w) => Effects.WithResult(w, "File.readBytes",
            () =>
            {
                try
                {
                    return Data.Ok(new Bytes(File.ReadAllBytes(Str(path))));
                }
                catch (Exception e) when (e is IOException or UnauthorizedAccessException)
                {
                    return Data.Err(e.Message);
                }
            },
            sim => (Simulation.ReadFile(Str(path)),
                sim.Files.TryGetValue(Str(path), out var text)
                    ? Data.Ok(new Bytes(System.Text.Encoding.UTF8.GetBytes(text)))
                    : Data.Err($"Could not find file '{Str(path)}'.")),
            k)),
        ["File.writeText"] = Fn.Of((path, text, w) => Effects.Do(w, "File.writeText",
            () => File.WriteAllText(Str(path), Str(text)),
            sim =>
            {
                sim.Files[Str(path)] = Str(text);
                return Simulation.WriteFile(Str(path), Str(text));
            })),
        ["File.writeBytes"] = Fn.Of((path, bytes, w) => Effects.Do(w, "File.writeBytes",
            () => File.WriteAllBytes(Str(path), ByteArray(bytes)),
            sim => Simulation.WriteBytes(Str(path), ByteArray(bytes).Length))),
        ["File.write"] = Fn.Of((path, bytes, w) => Effects.Do(w, "File.write",
            () => File.WriteAllBytes(Str(path), ((Bytes)F(bytes)).Data),
            sim => Simulation.WriteBytes(Str(path), ((Bytes)F(bytes)).Data.Length))),
        ["File.createFolder"] = Fn.Of((path, w) => Effects.Do(w, "File.createFolder",
            () => Directory.CreateDirectory(Str(path)),
            sim => Simulation.CreateFolder(Str(path)))),

        ["File.list"] = Fn.Of((path, k, w) => Effects.WithResult(w, "File.list",
            () =>
            {
                try
                {
                    return Data.Ok(Data.FromEnumerable(Directory.GetFiles(Str(path)).Select(f => (object)Path.GetFileName(f))));
                }
                catch (Exception e) when (e is IOException or UnauthorizedAccessException or ArgumentException)
                {
                    return Data.Err(e.Message);
                }
            },
            sim => (Simulation.ListFiles(Str(path)),
                Data.Ok(Data.FromEnumerable(sim.Files.Keys.Where(f => (Path.GetDirectoryName(f) ?? "") == Str(path)).Select(f => (object)Path.GetFileName(f))))),
            k)),

        ["Process.args"] = Fn.Of((k, w) => Effects.WithResult(w, "Process.args",
            () => Data.FromEnumerable(Environment.GetCommandLineArgs().Skip(1).Select(a => (object)a)),
            sim => (null, Data.Nil),
            k)),
        ["Process.run"] = Fn.Of((program, args, k, w) => Effects.WithResult(w, "Process.run",
            () => RunProcess(Str(program), Data.Enumerate(args).Select(Str).ToList()),
            sim => (Simulation.RunProcess(Str(program), Data.Enumerate(args).Select(Str)), Data.Ok(Prims.IntOf(0))),
            k)),
        ["Process.exit"] = Fn.Of((code, w) => Effects.Do(w, "Process.exit",
            () =>
            {
                Console.Out.Flush();
                Console.Error.Flush();
                Environment.Exit((int)Int(code));
            },
            sim => Simulation.Exit(Int(code)))),

        ["Serve.requests"] = Fn.Of((handler, w) => Effects.Do(w, "Serve.requests",
            () => throw NotServed("Serve.requests"),
            _ => null)),
        ["Serve.body"] = Fn.Of((id, k, w) => Effects.WithResult(w, "Serve.body",
            () => throw NotServed("Serve.body"),
            _ => (null, Data.Err("There is no request in a simulation.")),
            k)),
        ["Serve.start"] = Fn.Of((id, status, headers, w) => Effects.Do(w, "Serve.start",
            () => throw NotServed("Serve.start"),
            _ => null)),
        ["Serve.write"] = Fn.Of((id, piece, w) => Effects.Do(w, "Serve.write",
            () => throw NotServed("Serve.write"),
            _ => null)),
        ["Serve.finish"] = Fn.Of((id, w) => Effects.Do(w, "Serve.finish",
            () => throw NotServed("Serve.finish"),
            _ => null)),

        ["Serve.token"] = Fn.Of((k, w) => Effects.WithResult(w, "Serve.token",
            () => throw NotServed("Serve.token"),
            _ => (null, "00000000000000000000000000000000"),
            k)),
        ["Serve.stat"] = Fn.Of((path, k, w) => Effects.WithResult(w, "Serve.stat",
            () => throw NotServed("Serve.stat"),
            _ => (null, Data.Nothing),
            k)),
        ["Serve.send"] = Fn.Of((request, body, k, w) => Effects.WithResult(w, "Serve.send",
            () => throw NotServed("Serve.send"),
            _ => (null, Data.Err("There is no network in a simulation.")),
            k)),

        ["Dom.app"] = Fn.Of((selector, app, w) => Effects.Do(w, "Dom.app",
            () => throw NotInBrowser("Dom.app"),
            sim =>
            {
                Dom.Simulate(sim, selector, app);
                return null;
            })),
        ["Dom.appWith"] = Fn.Of((selector, app, effects, w) =>
            throw new ForgRuntimeException("`Dom.appWith` is only in forgc (build the page with forgc --target browser).")),
        ["Dom.render"] = Fn.Of(views => Dom.App(views)),
        ["Dom.query"] = Fn.Of((selector, k, w) => Effects.WithResult(w, "Dom.query",
            () => throw NotInBrowser("Dom.query"),
            sim => (Simulation.Dom($"query {Str(selector)}"), Data.Nothing),
            k)),
        ["Node.setAttribute"] = Fn.Of((node, name, value, w) => Effects.Do(w, "Node.setAttribute",
            () => throw NotInBrowser("Node.setAttribute"),
            sim => Simulation.Dom($"setAttribute {Str(name)} {Str(value)}"), F(node))),
        ["Html.text"] = Fn.Of(s => Dom.Text(s)),
        ["Html.node"] = Fn.Of((tag, attrs, children) => Dom.Element(tag, attrs, children)),
        ["Html.attr"] = Fn.Of((name, value) => Dom.Attr(name, value)),
        ["Html.id"] = Fn.Of(value => Dom.Attr("id", value)),
        ["Html.class"] = Fn.Of(value => Dom.Attr("class", value)),
        ["Html.onClick"] = Fn.Of(msg => Dom.On("click", msg)),
        ["Html.onInput"] = Fn.Of(f => Dom.OnValue("input", f)),
        ["Html.onChange"] = Fn.Of(f => Dom.OnValue("change", f)),
        ["Html.onSubmit"] = Fn.Of(msg => Dom.On("submit", msg)),
        ["Html.onKeyDown"] = Fn.Of(f => Dom.OnValue("keydown", f)),
        ["Html.onFocus"] = Fn.Of(msg => Dom.On("focus", msg)),
        ["Html.onBlur"] = Fn.Of(msg => Dom.On("blur", msg)),
        ["Html.onCheck"] = Fn.Of(f => Dom.OnChecked(f)),
        ["Html.key"] = Fn.Of(k => Dom.Key(k)),
    });

    private static string[] HtmlElements =>
    [
        "div", "span", "p", "h1", "h2", "h3", "button", "input", "label", "ul", "ol", "li", "a", "section",
        "header", "footer", "form", "strong", "em"
    ];

    private static Dictionary<string, object> WithHtmlElements(Dictionary<string, object> table)
    {
        foreach (var e in HtmlElements)
            table["Html." + e] = Fn.Of((attrs, children) => Dom.Element(e, attrs, children));
        return table;
    }

    private static object RunProcess(string program, List<string> args)
    {
        var start = new System.Diagnostics.ProcessStartInfo(program) { UseShellExecute = false };
        foreach (var a in args) start.ArgumentList.Add(a);
        Console.Out.Flush();
        try
        {
            using var process = System.Diagnostics.Process.Start(start)!;
            process.WaitForExit();
            return Data.Ok(Prims.IntOf(process.ExitCode));
        }
        catch (System.ComponentModel.Win32Exception e)
        {
            return Data.Err($"Could not start {program}: {e.Message}");
        }
    }

    private static ForgRuntimeException NotServed(string name) =>
        new($"`{name}` only runs in a component served by a host (build with --target wasm --component --p3).");

    private static ForgRuntimeException NotInBrowser(string name) =>
        new($"`{name}` only runs in the browser (build with --target browser).");

    private static object Scan(object f, object acc, object xs) =>
        Data.Cons(acc, new Thunk3(ScanCode, f, acc, xs));

    private static readonly Func<Thunk, object> CallCode = t =>
        t is Thunk2 { E0: { } f, E1: { } a } ? Fn.Call(f, a) : throw Prims.Lost();

    private static readonly Func<Thunk, object> CallCode2 = t =>
        t is Thunk3 { E0: { } f, E1: { } a, E2: { } b } ? Fn.Call2(f, a, b) : throw Prims.Lost();

    private static readonly Func<Thunk, object> ScanCode = t =>
    {
        if (t is not Thunk3 { E0: { } f, E1: { } acc, E2: { } xs }) throw Prims.Lost();
        var d = (Data)F(xs);
        return d.Tag == 0 ? Data.Nil : Scan(f, new Thunk3(CallCode2, f, d[0], acc), d[1]);
    };

    private static byte[] SimulatedBytes(Queue<string> input, int count)
    {
        var taken = new List<byte>();
        while (taken.Count < count && input.Count > 0)
        {
            var line = System.Text.Encoding.UTF8.GetBytes(input.Peek() + "\n");
            var wanted = Math.Min(count - taken.Count, line.Length);
            taken.AddRange(line[..wanted]);
            var rest = line[wanted..];
            var others = input.Skip(1).ToList();
            input.Clear();
            if (rest.Length > 0) input.Enqueue(System.Text.Encoding.UTF8.GetString(rest[..^1]));
            foreach (var other in others) input.Enqueue(other);
        }
        return taken.ToArray();
    }

    private static readonly System.Text.UTF8Encoding StrictUtf8 = new(false, true);

    private static byte[] ByteArray(object list) => Data.Enumerate(list).Select(b => (byte)(int)(Int(b) & 0xFF)).ToArray();

    private static int[] CodePoints(string s)
    {
        var result = new int[CodePointCount(s)];
        var n = 0;
        foreach (var r in s.EnumerateRunes()) result[n++] = r.Value;
        return result;
    }

    private static int CodePointCount(string s)
    {
        var count = s.Length;
        for (var i = 1; i < s.Length; i++)
            if (char.IsSurrogatePair(s[i - 1], s[i]))
            {
                count--;
                i++;
            }
        return count;
    }

    private static object CodePointList(string s)
    {
        var cps = CodePoints(s);
        object list = Data.Nil;
        for (var i = cps.Length - 1; i >= 0; i--) list = Data.Cons(Prims.IntOf(cps[i]), list);
        return list;
    }

    private static string FromCodePoints(IEnumerable<BigInteger> cps)
    {
        var sb = new System.Text.StringBuilder();
        foreach (var c in cps)
            sb.Append(c >= 0 && c <= 0x10FFFF && System.Text.Rune.IsValid((int)c) ? new System.Text.Rune((int)c).ToString() : "\uFFFD");
        return sb.ToString();
    }

    private static int Clamp(BigInteger i, int length) => i < 0 ? 0 : i > length ? length : (int)i;

    private static object IsAscii(object c, Func<char, bool> test)
    {
        var i = Int(c);
        return i >= 0 && i < 128 && test((char)(int)i);
    }

    private static object FoldLeft(object f, object acc, object xs)
    {
        var d = (Data)F(xs);
        while (d.Tag == 1)
        {
            Budget.Tick?.Invoke();
            acc = F(Fn.Call2(f, d[0], acc));
            d = (Data)F(d[1]);
        }

        return acc;
    }

    private static object Length(object xs)
    {
        var count = 0;
        var d = (Data)F(xs);
        while (d.Tag == 1)
        {
            Budget.Tick?.Invoke();
            count++;
            d = (Data)F(d[1]);
        }

        return Prims.IntOf(count);
    }

    private static object Sum(object xs)
    {
        var sum = Prims.IntOf(0);
        var d = (Data)F(xs);
        while (d.Tag == 1)
        {
            Budget.Tick?.Invoke();
            sum = Prims.Add(sum, d[0]);
            d = (Data)F(d[1]);
        }

        return sum;
    }

    private static object Map(object f, object xs)
    {
        var d = (Data)F(xs);
        return d.Tag == 0 ? Data.Nil : Data.Cons(new Thunk2(CallCode, f, d[0]), new Thunk2(MapCode, f, d[1]));
    }

    private static readonly Func<Thunk, object> MapCode = t =>
        t is Thunk2 { E0: { } f, E1: { } xs } ? Map(f, xs) : throw Prims.Lost();

    private static object Filter(object p, object xs)
    {
        var d = (Data)F(xs);
        while (d.Tag == 1)
        {
            var head = d[0];
            if (Prims.IsTrue(Fn.Call(p, head))) return Data.Cons(head, new Thunk2(FilterCode, p, d[1]));
            d = (Data)F(d[1]);
        }

        return Data.Nil;
    }

    private static readonly Func<Thunk, object> FilterCode = t =>
        t is Thunk2 { E0: { } p, E1: { } xs } ? Filter(p, xs) : throw Prims.Lost();

    private static object Range(BigInteger from, BigInteger to)
    {
        if (from > to) return Data.Nil;
        return from >= long.MinValue && to <= long.MaxValue
            ? SmallRange(Prims.IntOf((long)from), (long)to)
            : Data.Cons(Prims.Int(from), new Thunk(_ => Range(from + 1, to)));
    }

    private static object SmallRange(object from, object to) => Data.Cons(from, new Thunk2(RangeCode, from, to));

    private static readonly Func<Thunk, object> RangeCode = t =>
    {
        if (t is not Thunk2 { E0: long previous, E1: long to }) throw Prims.Lost();
        return previous == to ? Data.Nil : SmallRange(Prims.IntOf(previous + 1), ((Thunk2)t).E1!);
    };

    private static object Take(object count, object xs)
    {
        if (!Prims.Greater(count, 0L)) return Data.Nil;
        var d = (Data)F(xs);
        return d.Tag == 0 ? Data.Nil : Data.Cons(d[0], new Thunk2(TakeCode, Prims.Sub(count, 1L), d[1]));
    }

    private static readonly Func<Thunk, object> TakeCode = t =>
        t is Thunk2 { E0: { } count, E1: { } xs } ? Take(count, xs) : throw Prims.Lost();

    public static object Get(string name)
    {
        if (name.StartsWith("interop:")) return Interop.Get(name["interop:".Length..]);
        return Core.TryGetValue(name, out var v) || TargetOnly.TryGetValue(name, out v) ? v : throw new ForgRuntimeException($"Internal error: unknown builtin {name}");
    }

    public static IEnumerable<string> CoreNames => Core.Keys;

    public static IEnumerable<string> TargetOnlyNames => TargetOnly.Keys;

    public static IEnumerable<string> Names => Core.Keys.Concat(TargetOnly.Keys);

    public static object ParseInt(string digits) => Prims.Int(BigInteger.Parse(digits, System.Globalization.CultureInfo.InvariantCulture));
}
