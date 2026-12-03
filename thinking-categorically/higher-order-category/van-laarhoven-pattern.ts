// Van Laarhoven-style getter (simplified without higher-kinded types)
type VLEncoder<S, A> = <R>(f: (a: A) => R) => (s: S) => R;

// Focus on object property
function propertyVL<S, K extends keyof S>(key: K): VLEncoder<S, S[K]> {
  return f => s => f(s[key]);
}

// Example usage
interface Person { name: string; age: number; }

const nameVL = propertyVL<Person, 'name'>('name');
const ageVL = propertyVL<Person, 'age'>('age');

const person: Person = { name: "Alice", age: 30 };

// Extract name
const getName = (person: Person) => nameVL((name: string) => name)(person);
console.log(getName(person)); // "Alice"

// Full functor-polymorphic updates require higher-kinded types (or a separate setter encoding) in TypeScript
