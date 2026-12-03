using System;

// Van Laarhoven-style delegate for property access
public delegate Func<S, R> VLProperty<S, A, R>(Func<A, R> f);

// Usage
public class Person
{
    public required string Name { get; set; }
    public int Age { get; set; }
}

public class Example
{
    // Example: property accessor
    public static VLProperty<S, A, R> Property<S, A, R>(Func<S, A> getter)
    {
        return f => s => f(getter(s));
    }

    public static void Main()
    {
        var person = new Person { Name = "Bob", Age = 25 };

        var nameVL = Property<Person, string, string>(p => p.Name);
        var ageVL = Property<Person, int, int>(p => p.Age);

        // Extract values
        string name = nameVL(x => x)(person);
        int age = ageVL(x => x)(person);

        Console.WriteLine($"Name: {name}, Age: {age}");
    }
}
