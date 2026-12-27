// 1. End Example: Natural Transformation analogue
// In TS a natural transformation between two (covariant) type constructors F and G
// is a polymorphic function <A>(fa: F<A>) => G<A>. Here we simulate with identity-like wrappers.

interface BoxF<A> { readonly tag: 'F'; readonly value: A }
interface BoxG<A> { readonly tag: 'G'; readonly value: A }
const BoxF = <A>(value: A): BoxF<A> => ({ tag: 'F', value });
const BoxG = <A>(value: A): BoxG<A> => ({ tag: 'G', value });

// Natural transformation: BoxF ~> BoxG
function natFG<A>(fa: BoxF<A>): BoxG<A> {
  return BoxG(fa.value);
}

const useNat: number = natFG(BoxF(42)).value;

// 2. Coend Example: Existential Packaging  (∫^a (a, a -> string))
// Represent: exists A. { value: A; show: (a: A) => string }

interface ShowPack {
  show: () => string;
}
function mkShowPack<A>(value: A, showFn: (a: A) => string): ShowPack {
  return { show: () => showFn(value) };
}

const showPackValues: ShowPack[] = [
  mkShowPack(42, n => `Int(${n})`),
  mkShowPack(true, b => `Bool(${b})`),
  mkShowPack('hello', s => `Str(${s})`),
];
const renderedShowPackValues = showPackValues.map(p => p.show());

// 3. End: Polymorphic Identity (∀A. A -> A)
function endId<A>(x: A): A { return x; }
const useEndIdInt = endId(10);
const useEndIdString = endId('cat');

// 4. Coend-Like Pack (store value + eliminator)
// Similar to ShowPack but we generalize the eliminator idea.
interface Pack {
  apply: (k: (s: string) => string) => string;
}
function pack<A>(value: A, toStringA: (a: A) => string): Pack {
  return {
    apply: k => k(toStringA(value))
  };
}
const packValues: Pack[] = [
  pack(5, n => n.toString()),
  pack(true, b => b ? 'true' : 'false'),
  pack('abc', s => s.toUpperCase())
];
const renderPackValues = packValues.map(p => p.apply(x => x));

// 5. End Parametricity Analogue
// A function of shape <A>(x: A) => void cannot examine x's structure.
function consume<A>(_: A): void { /* do nothing (forced by parametricity style) */ }

// Pretty printing helpers
function section(title: string) {
  console.log(`\n== ${title} ==`);
}

export function mainTs(): void {
  section('End: Natural Transformation natFG');
  console.log('natFG(BoxF(42)) =>', useNat);

  section('Coend: Existential ShowPack');
  console.log('Rendered existential values:', renderedShowPackValues);

  section('End: Polymorphic Identity');
  console.log('endId 10 =>', useEndIdInt);
  console.log('endId "cat" =>', useEndIdString);

  section('Coend-Like Pack (value + eliminator)');
  console.log('Rendered packed values:', renderPackValues);

  section('End Parametricity (consume)');
  consume(true);
  consume('x');
  console.log('consume true / "x" executed (no observable effect)');

  section('Summary');
  console.log('Ends -> universally quantified polymorphic functions.');
  console.log('Coends -> existential packages hiding concrete types with retained ops.');
}

mainTs();
