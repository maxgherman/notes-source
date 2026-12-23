using System;
using System.Collections.Generic;
using System.Linq;

namespace LimitsColimits;

// Demo
static class Program
{
    // 1. Terminal Object (limit of empty diagram)
    public record Terminal;
    public static readonly Terminal Unit = new();
    static Terminal ToTerminal<A>(A a) => Unit;

    // 2. Initial Object (colimit of empty diagram)
    // C# doesn't have a true bottom type, but we can approximate with an empty enum
    public enum Void { } // No named values
    static A Absurd<A>(Void v) => throw new InvalidOperationException("Void has no inhabitants");

    // 3. Product (limit of discrete 2-object diagram)
    public record Product<A, B>(A Fst, B Snd);
    static Product<A,B> FactorThroughProduct<C,A,B>(Func<C,A> f, Func<C,B> g, C c) => new(f(c), g(c));

    // 4. Equalizer (limit of parallel arrows)
    static IEnumerable<A> Equalizer<A,B>(Func<A,B> f, Func<A,B> g, IEnumerable<A> xs) where B:IEquatable<B>
    => xs.Where(x => f(x)!.Equals(g(x)));

    // 5. Pullback (limit of cospan)
    public record Pullback<A,B>(A AVal, B BVal);
    static IEnumerable<Pullback<A,B>> ComputePullback<A,B,C>(Func<A,C> f, Func<B,C> g, IEnumerable<A> as_, IEnumerable<B> bs) where C:IEquatable<C>
      => from a in as_ from b in bs where f(a)!.Equals(g(b)) select new Pullback<A,B>(a,b);

    // 6. Coproduct (Either) (colimit of discrete diagram)
    public abstract record Either<A,B>
    {
        public sealed record Left(A Value):Either<A,B>;
        public sealed record Right(B Value):Either<A,B>;
    }

    static Func<Either<A, B>, C> FactorFromCoproduct<A, B, C>(Func<A, C> f, Func<B, C> g)
      => e => e switch { Either<A, B>.Left l => f(l.Value), Either<A, B>.Right r => g(r.Value), _ => throw new() };

    // 7. Coequalizer (colimit of parallel arrows) naive saturation
    static List<List<B>> Coequalizer<A,B>(Func<A,B> f, Func<A,B> g, IEnumerable<A> as_, IEnumerable<B> codomain)
    where B: notnull, IEquatable<B>
    {
        var universe = codomain.Concat(as_.Select(f)).Concat(as_.Select(g)).Distinct().ToList();
        var classes = universe.Select(x => new List<B>{x}).ToList();
        var gens = as_.Select(a => (f(a), g(a))).ToList();
        return Saturate(classes, gens);
    }

    // 8. Pushout (colimit of span) naive saturation
    public abstract record Sum<A,B>
    {
        public sealed record InA(A Value):Sum<A,B>;
        public sealed record InB(B Value):Sum<A,B>;
    }

    static List<List<Sum<A, B>>> Pushout<A, B, C>(Func<C, A> f, Func<C, B> g, IEnumerable<C> cs, IEnumerable<A> as_, IEnumerable<B> bs)
      where A : notnull, IEquatable<A>
      where B : notnull, IEquatable<B>
    {
        var asFull = as_.Concat(cs.Select(f)).Distinct().ToList();
        var bsFull = bs.Concat(cs.Select(g)).Distinct().ToList();
        var baseClasses = asFull.Select(a => new List<Sum<A, B>> { new Sum<A, B>.InA(a) }).Concat(
                          bsFull.Select(b => new List<Sum<A, B>> { new Sum<A, B>.InB(b) })).ToList();
        var gens = cs.Select(c => ((Sum<A, B>)new Sum<A, B>.InA(f(c)), (Sum<A, B>)new Sum<A, B>.InB(g(c)))).ToList();
        return Saturate(baseClasses, gens);
    }

    // Generic saturation for both coequalizer / pushout
    static List<List<T>> Saturate<T>(List<List<T>> classes, IEnumerable<(T,T)> gens)
    where T: notnull
    {
        var pairs = gens.SelectMany(p => new[]{p,(p.Item2,p.Item1)}).ToList();
        while (true)
        {
            var changed = false;
            foreach (var (x, y) in pairs)
            {
                var hit = classes.Where(c => c.Contains(x) || c.Contains(y)).ToList();
                if (hit.Count > 1)
                {
                    var merged = hit.SelectMany(z => z).Distinct().ToList();
                    classes = new[] { merged }.Concat(classes.Except(hit)).ToList();
                    changed = true;
                }
            }

            if (!changed) return classes;
        }
    }


    public static void Main()
    {
        Console.WriteLine("== Terminal Object ==");
        Console.WriteLine(ToTerminal("anything"));
        Console.WriteLine(ToTerminal(42));
        Console.WriteLine(ToTerminal(new[] { 1, 2, 3 }));

        Console.WriteLine("== Initial Object ==");
        Console.WriteLine("Void enum has no values - cannot construct examples");
        Console.WriteLine("But Absurd method works for any target type");

        Console.WriteLine("== Product ==");
        var prod = FactorThroughProduct<string, int, char>(s => s.Length, s => s[0], "hello");
        Console.WriteLine(prod);

        Console.WriteLine("== Equalizer ==");
        Console.WriteLine(string.Join(",", Equalizer<int, int>(x => x * x, x => x * 2, new[] { 0, 1, 2, 3, 4 })));

        Console.WriteLine("== Pullback ==");
        var students = new[] { "Alice", "Bob", "Carol" };
        var courses = new[] { "Math", "Physics", "Art" };
        int LevelS(string s) => s switch { "Alice" => 3, "Bob" => 2, "Carol" => 3, _ => 0 };
        int LevelC(string c) => c switch { "Math" => 3, "Physics" => 2, "Art" => 1, _ => 0 };
        Console.WriteLine(string.Join(";", ComputePullback(LevelS, LevelC, students, courses).Select(p => $"{p.AVal}-{p.BVal}")));

        Console.WriteLine("== Coproduct ==");
        var toStr = FactorFromCoproduct<int, string, string>(n => $"N:{n}", s => $"S:{s}");
        Console.WriteLine(toStr(new Either<int, string>.Left(42)) + ", " + toStr(new Either<int, string>.Right("hi")));

        Console.WriteLine("== Coequalizer ==");
        var coeq = Coequalizer<int, int>(x => x, x => x + 2, new[] { 1, 2 }, new[] { 1, 2, 3, 4, 5 });
        Console.WriteLine(string.Join(" | ", coeq.Select(cls => "[" + string.Join(',', cls) + "]")));

        Console.WriteLine("== Pushout ==");
        var po = Pushout<int, int, int>(c => c, c => c + 1, new[] { 1, 2 }, new[] { 1, 2, 3, 4 }, new[] { 2, 3, 5 });
        Console.WriteLine(string.Join(" | ", po.Select(cls => "[" + string.Join(',', cls.Select(r => r switch { Sum<int, int>.InA a => $"A{a.Value}", Sum<int, int>.InB b => $"B{b.Value}", _ => "?" })) + "]")));
    }
}
