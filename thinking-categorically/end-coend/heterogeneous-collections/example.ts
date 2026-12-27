// We model: Some f  ≈  ∫^t f t   by hiding the concrete type parameter.
// A functor-like shape
type Box<A> = { value: A };

// Existential wrapper: we erase A but keep a mapper that respects structure
interface SomeBox {
  // Apply a polymorphic function to the hidden value (end-like constraint on mapper)
  map: (fn: <T>(x: Box<T>) => Box<T>) => SomeBox;
  show: () => string;
}

function someBox<A>(x: Box<A>): SomeBox {
  return {
    map: fn => someBox(fn(x)),
    show: () => `Box(${String(x.value)})`
  };
}

// Heterogeneous list of existentially wrapped boxes
const hlist: SomeBox[] = [
  someBox({ value: 42 }),
  someBox({ value: true }),
  someBox({ value: "hi" })
];

// Functor-like natural action applied uniformly
const constMapper = <T>(b: Box<T>): Box<T> => b; // identity mapping
const mapped = hlist.map(sb => sb.map(constMapper));

const rendered = mapped.map(sb => sb.show());
console.log(rendered);
// rendered => ["Box(42)", "Box(true)", "Box(hi)"]
