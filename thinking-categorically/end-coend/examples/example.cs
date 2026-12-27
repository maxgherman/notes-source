// Demonstrates "End" (universal generic methods) and "Coend" (existential-like wrappers).
using System;
using System.Collections.Generic;

namespace EndCoendDemo
{
    // 1. End Example: Natural Transformation analogue
    // A natural transformation F => G in C# (covariant position) can be simulated by a
    // generic method mapping F<A> -> G<A> for all A.
    sealed class BoxF<A>
    {
        public A Value { get; }
        public BoxF(A value) => Value = value;
    }

    sealed class BoxG<A>
    {
        public A Value { get; }
        public BoxG(A value) => Value = value;
    }

    static class Nat
    {
        // Universal over A (∀A). This is the "end" aspect.
        public static BoxG<A> Map<A>(BoxF<A> fa) => new BoxG<A>(fa.Value);
    }

    // 2. Coend Example: Existential Packaging  (∫^a (a, a -> string))
    // C# lacks direct existential types, we simulate via interface + generic factory.
    interface IShowPack
    {
        string Show();
    }

    sealed class ShowPack<A> : IShowPack
    {
        private readonly A _value;
        private readonly Func<A, string> _show;
        public ShowPack(A value, Func<A, string> show)
        { _value = value; _show = show; }
        public string Show() => _show(_value);
    }

    static class ShowPack
    {
        public static IShowPack Create<A>(A value, Func<A, string> show) => new ShowPack<A>(value, show);
    }

    // 3. End: Identity (∀A. A -> A)
    static class Poly
    {
        public static A Id<A>(A x) => x; // parametric universal function
    }

    // 4. Coend-Like Pack (value + eliminator)
    interface IPack
    {
        string Apply(Func<string, string> k);
    }

    sealed class Pack<A> : IPack
    {
        private readonly A _value;
        private readonly Func<A, string> _toString;
        public Pack(A value, Func<A, string> toString)
        { _value = value; _toString = toString; }
        public string Apply(Func<string, string> k) => k(_toString(_value));
    }

    static class Pack
    {
        public static IPack Create<A>(A value, Func<A, string> toString) => new Pack<A>(value, toString);
    }

    // 5. End Parametricity Analogue: consumer that ignores structure
    static class Consumer
    {
        public static void Consume<A>(A _) { /* cannot do anything structure-specific */ }
    }

    class Program
    {
        static void Main()
        {
            Section("End: Natural Transformation Nat.Map");
            var natResult = Nat.Map(new BoxF<int>(42)).Value;
            Console.WriteLine($"Nat.Map(BoxF 42) => {natResult}");

            Section("Coend: Existential ShowPack");
            var showPacks = new List<IShowPack>
            {
                ShowPack.Create(42, n => $"Int({n})"),
                ShowPack.Create(true, b => $"Bool({b})"),
                ShowPack.Create("hello", s => $"Str({s})"),
            };
            foreach (var p in showPacks)
                Console.WriteLine(p.Show());

            Section("End: Polymorphic Identity");
            Console.WriteLine(Poly.Id(10));
            Console.WriteLine(Poly.Id("cat"));

            Section("Coend-Like Pack (value + eliminator)");
            var packs = new List<IPack>
            {
                Pack.Create(5, x => x.ToString()),
                Pack.Create(true, b => b ? "true" : "false"),
                Pack.Create("abc", s => s.ToUpperInvariant()),
            };
            foreach (var p in packs)
                Console.WriteLine(p.Apply(x => x));

            Section("End Parametricity (Consume)");
            Consumer.Consume(true);
            Consumer.Consume('x');
            Console.WriteLine("consume called on values (no observable effect)");

            Section("Summary");
            Console.WriteLine("Ends -> universally quantified generic methods.");
            Console.WriteLine("Coends -> existential-like interface wrappers hiding concrete types.");
        }

        static void Section(string title)
        {
            Console.WriteLine();
            Console.WriteLine($"== {title} ==");
        }
    }
}
