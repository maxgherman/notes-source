// Utility helpers
type Pair<A,B> = { fst: A; snd: B };

// 1. Terminal Object (limit of empty diagram)
type Terminal = { tag: 'unit' };
const unit: Terminal = { tag: 'unit' };
function terminal<A>(a: A): Terminal { return unit; }

// 2. Initial Object (colimit of empty diagram)
type Void = never; // TypeScript's bottom type
function absurd<A>(v: Void): A {
  // This function can never be called since Void has no inhabitants
  return v; // TypeScript knows this is unreachable
}

// 3. Product (limit of discrete 2‑object diagram)
function product<A,B>(a: A, b: B): Pair<A,B> { return { fst: a, snd: b }; }
function factorThroughProduct<C,A,B>(f: (c:C)=>A, g:(c:C)=>B) {
  return (c:C) => product(f(c), g(c));
}

// 4. Equalizer (limit of parallel arrows)
function equalizer<A,B>(f:(a:A)=>B, g:(a:A)=>B, xs:A[]): A[] {
  return xs.filter(x => f(x) === g(x));
}

// 5. Pullback (limit of a cospan A->C<-B)
function pullback<A,B,C>(f:(a:A)=>C, g:(b:B)=>C, as:A[], bs:B[]): Array<{a:A;b:B}> {
  const res: Array<{a:A;b:B}> = [];
  for (const a of as) for (const b of bs) if (f(a) === g(b)) res.push({a,b});
  return res;
}

// 6. Coproduct (colimit of discrete 2‑object diagram)
type Either<A,B> = { tag:'Left'; value:A } | { tag:'Right'; value:B };
const Left = <A,B>(value:A):Either<A,B> => ({tag:'Left', value});
const Right = <A,B>(value:B):Either<A,B> => ({tag:'Right', value});
function factorFromCoproduct<A,B,C>(f:(a:A)=>C, g:(b:B)=>C) {
  return (e:Either<A,B>):C => e.tag === 'Left' ? f(e.value) : g(e.value);
}

// 7. Coequalizer (colimit of parallel arrows) with saturation over finite set
function coequalizer<A,B>(f:(a:A)=>B, g:(a:A)=>B, as:A[], bs:B[]): B[][] {
  const universe = uniq([...bs, ...as.map(f), ...as.map(g)]);
  const gens: Array<[B,B]> = as.map(a => [f(a), g(a)]);
  return saturate(universe.map(x=>[x]), gens);
}

// 8. Pushout (colimit of span A<-C->B) with naive saturation
type Inl<A> = { tag:'InA'; value:A };
type Inr<B> = { tag:'InB'; value:B };
type Sum<A,B> = Inl<A> | Inr<B>;
const InA = <A,B>(value:A):Sum<A,B> => ({tag:'InA', value});
const InB = <A,B>(value:B):Sum<A,B> => ({tag:'InB', value});
const eqSum = <A,B>(x: Sum<A,B>, y: Sum<A,B>): boolean =>
  x.tag === y.tag && x.value === y.value;

function pushout<A,B,C>(f:(c:C)=>A, g:(c:C)=>B, cs:C[], as:A[], bs:B[]): Sum<A,B>[][] {
  const asFull = uniq([...as, ...cs.map(f)]);
  const bsFull = uniq([...bs, ...cs.map(g)]);
  const gens: Array<[Sum<A,B>, Sum<A,B>]> = cs.map(c => [InA<A,B>(f(c)), InB<A,B>(g(c))]);
  const base: Sum<A,B>[][] = [
    ...asFull.map(a => [InA<A,B>(a)]),
    ...bsFull.map(b => [InB<A,B>(b)])
  ];
  return saturate(base, gens, eqSum);
}

// Generic saturation of equivalence classes induced by generating pairs
function saturate<T>(
  classes: T[][],
  gens: Array<[T,T]>,
  eq: (a: T, b: T) => boolean = (a, b) => a === b
): T[][] {
  const sym = gens.flatMap(([x,y]) => [[x,y],[y,x]] as Array<[T,T]>);
  const has = (cls: T[], x: T) => cls.some(item => eq(item, x));
  function step(cls:T[][]): T[][] {
    for (const [x,y] of sym) {
      const hit = cls.filter(c => has(c, x) || has(c, y));
      if (hit.length > 1) {
        const merged = uniq(hit.flat(), eq);
        cls = [merged, ...cls.filter(c => !hit.includes(c))];
      }
    }
    return cls;
  }
  while (true) {
    const next = step(classes.map(c => [...c]));
    if (partitionsEq(classes, next, eq)) return classes;
    classes = next;
  }
}

// Helpers
function uniq<T>(xs: T[], eq: (a: T, b: T) => boolean = (a, b) => a === b): T[] {
  const out: T[] = [];
  for (const x of xs) if (!out.some(y => eq(x, y))) out.push(x);
  return out;
}
function partitionsEq<T>(p: T[][], q: T[][], eq: (a: T, b: T) => boolean): boolean {
  return p.length === q.length && p.every(c => containsClass(q, c, eq));
}
function containsClass<T>(parts: T[][], target: T[], eq: (a: T, b: T) => boolean): boolean {
  return parts.some(c => c.length === target.length && target.every(x => c.some(y => eq(x, y))));
}

// Demo / basic usage
function demo() {
  console.log('== Terminal Object ==');
  console.log(terminal('anything'));
  console.log(terminal(42));
  console.log(terminal([1,2,3]));

  console.log('== Initial Object ==');
  console.log('never type has no inhabitants - cannot construct examples');
  console.log('But absurd function works for any target type');

  console.log('== Product ==');
  const pair = factorThroughProduct((s:string)=>s.length, (s:string)=>s[0])('hello');
  console.log(pair);

  console.log('== Equalizer ==');
  console.log(equalizer((x:number)=>x*x, (x:number)=>x*2, [0,1,2,3,4]));

  console.log('== Pullback ==');
  const students = ['Alice','Bob','Carol'];
  const courses = ['Math','Physics','Art'];
  const levelS = (s:string)=> ({Alice:3,Bob:2,Carol:3} as Record<string,number>)[s] ?? 0;
  const levelC = (c:string)=> ({Math:3,Physics:2,Art:1} as Record<string,number>)[c] ?? 0;
  console.log(pullback(levelS, levelC, students, courses));

  console.log('== Coproduct ==');
  const toStr = factorFromCoproduct<number,string,string>(n=>`N:${n}`, s=>`S:${s}`);
  console.log(toStr(Left<number,string>(42)), toStr(Right<number,string>('hi')));

  console.log('== Coequalizer ==');
  console.log(coequalizer((x:number)=>x, (x:number)=>x+2, [1,2], [1,2,3,4,5]));

  console.log('== Pushout ==');
  console.log(pushout((c:number)=>c, (c:number)=>c+1, [1,2], [1,2,3,4], [2,3,5]));
}

demo();
