namespace HeterogeneousCollection
{
    // We approximate: Some f  ≈  ∫^t f t
    // Hidden generic parameter via an interface + generic natural transformation

    // Functor-like shape
    public sealed class Box<T>
    {
      public T Value { get; }
      public Box(T value) => Value = value;
    }

    // A "natural transformation" interface: must work uniformly for all T
    public interface INat
    {
      Box<T> Apply<T>(Box<T> box); // parametric in T (end-like constraint)
    }

    // Existential wrapper interface (the coend packaging)
    public interface IHiddenBox
    {
      IHiddenBox Map(INat nat);   // natural transformation over hidden type
      string Show();
    }

    // Generic implementation capturing the hidden type parameter
    public sealed class HiddenBox<T> : IHiddenBox
    {
      private readonly Box<T> _box;
      public HiddenBox(Box<T> box) => _box = box;

      public IHiddenBox Map(INat nat) => new HiddenBox<T>(nat.Apply(_box));
      public string Show() => $"Box({_box.Value})";
    }

    // Helper constructor (type inference convenience)
    public static class SomeBox
    {
      public static IHiddenBox Create<T>(T value) => new HiddenBox<T>(new Box<T>(value));
    }

    // Identity natural transformation (end variable instantiated trivially)
    public sealed class IdNat : INat
    {
      public Box<T> Apply<T>(Box<T> box) => box; // preserves structure uniformly
    }

    // Demo
    public static class Program
    {
      public static void Main()
      {
        var hlist = new System.Collections.Generic.List<IHiddenBox>
        {
          SomeBox.Create(42),
          SomeBox.Create(true),
          SomeBox.Create("hi")
        };

        var nat = new IdNat();
        var mapped = hlist.ConvertAll(b => b.Map(nat));
        var rendered = mapped.ConvertAll(b => b.Show());

        // rendered: ["Box(42)", "Box(True)", "Box(hi)"]
        System.Console.WriteLine(string.Join(", ", rendered));
      }
    }
}
