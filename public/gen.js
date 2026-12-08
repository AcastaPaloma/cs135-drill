// Random question generators. Answers/steps are computed by Racket on the server,
// so every generated question is graded exactly.
(function () {
  const R = (a, b) => a + Math.floor(Math.random() * (b - a + 1));
  const pick = (xs) => xs[Math.floor(Math.random() * xs.length)];
  const shuffle = (xs) => { const a = xs.slice(); for (let i = a.length - 1; i > 0; i--) { const j = R(0, i); [a[i], a[j]] = [a[j], a[i]]; } return a; };
  const nums = (n, a = -3, b = 9) => Array.from({ length: n }, () => R(a, b));
  const L = (xs) => (xs.length ? `(list ${xs.join(' ')})` : 'empty');
  const Lb = (xs) => (xs.length ? `(cons ${xs[0]} ${Lb(xs.slice(1))})` : 'empty');
  const WORDS = ['cat', 'racket', 'lambda', 'stack', 'level', 'moon', 'tree', 'apple', 'noon', 'graph', 'cs', 'abc'];
  const SYMS = ["'red", "'blue", "'green", "'apple", "'pear"];

  let counter = 0;
  function Q(name, lecture, type, lang, title, setup, expr, diff = 2) {
    return {
      id: `gen-${name}-${++counter}`, genId: `gen:${name}`, generated: true, lecture, type, lang,
      title, src: 'generated', diff, setup, expr,
      prompt: type === 'step' ? 'Show every substitution step.' : 'What does this evaluate to?',
    };
  }

  // ---- arithmetic
  function arith(depth, ops = ['+', '-', '*', 'max', 'min', 'quotient', 'remainder', 'sqr']) {
    if (depth === 0) return String(R(1, 12));
    const op = pick(ops);
    if (op === 'sqr') return `(sqr ${arith(depth - 1, ops)})`;
    if (op === 'quotient' || op === 'remainder') return `(${op} ${arith(depth - 1, ops)} ${R(2, 5)})`;
    const k = op === '+' || op === '*' ? R(2, 3) : 2;
    const args = Array.from({ length: k }, () => (Math.random() < 0.55 ? arith(depth - 1, ops) : String(R(1, 9))));
    return `(${op} ${args.join(' ')})`;
  }

  const G = [];
  const add = (lecture, name, make) => G.push({ lecture, name, make });

  // L01
  add(1, 'arith-step', () => Q('arith-step', 1, 'step', 'bsl', 'arithmetic', '', arith(R(2, 3)), 1));
  add(1, 'arith-predict', () => {
    const a = R(2, 30), b = R(2, 9), w = pick(WORDS);
    const e = pick([
      `(/ ${a} ${b})`, `(quotient ${-a} ${b})`, `(remainder ${-a} ${b})`, `(modulo ${-a} ${b})`,
      `(- ${a})`, `(+ ${a})`, `(* (/ ${a} ${b}) ${b})`, `(sqrt ${b * b})`, `(expt ${R(2, 3)} ${R(2, 6)})`,
      `(substring "${w}" ${R(0, 1)} ${Math.min(w.length, R(2, 4))})`, `(string-length (string-append "${w}" "${pick(WORDS)}"))`,
      `(max ${a} (min ${b} ${R(1, 20)}))`, `(/ ${a} 0)`, `(exact->inexact (/ 1 ${b}))`,
    ]);
    return Q('arith-predict', 1, 'predict', 'bsl', 'value', '', e, 1);
  });

  // L02
  add(2, 'fn-step', () => {
    const op1 = pick(['+', '-', '*']), op2 = pick(['+', '*', '-']), k = R(1, 4);
    const setup = `(define (f x y) (${op1} x (${op2} y ${k})))\n(define (g z) ${pick(['(sqr z)', `(* ${R(2, 3)} z)`, `(+ z ${R(1, 5)})`])})`;
    const expr = pick([`(f (g ${R(1, 4)}) (- ${R(5, 9)} ${R(1, 4)}))`, `(g (f ${R(1, 5)} ${R(1, 5)}))`, `(f (+ ${R(1, 3)} ${R(1, 3)}) (g ${R(1, 3)}))`]);
    return Q('fn-step', 2, 'step', 'bsl', 'functions', setup, expr, 1);
  });
  add(2, 'const-step', () => {
    const a = R(2, 6), b = R(1, 5);
    const setup = `(define a ${a})\n(define b ${b})\n(define (h x) (- (* x a) b))`;
    const expr = pick([`(+ (h b) a)`, `(h (h 1))`, `(* a (h (+ b 1)))`]);
    return Q('const-step', 2, 'step', 'bsl', 'constants', setup, expr, 2);
  });

  // L03
  add(3, 'cond-step', () => {
    const t1 = R(-2, 3), t2 = t1 + R(2, 6);
    const setup = `(define (classify n)\n  (cond [(< n ${t1}) 'low]\n        [(< n ${t2}) 'mid]\n        [else 'high]))`;
    return Q('cond-step', 3, 'step', 'bsl', 'cond', setup, `(classify ${pick([`(- ${R(0, 9)} ${R(0, 9)})`, `(* 2 ${R(-2, 5)})`])})`, 1);
  });
  add(3, 'andor-step', () => {
    const cmp = () => `(${pick(['<', '>', '=', '<=', '>='])} ${R(0, 6)} ${R(0, 6)})`;
    const expr = pick([
      `(and ${cmp()} (or ${cmp()} ${cmp()}) (not ${cmp()}))`,
      `(or (and ${cmp()} ${cmp()}) ${cmp()} (not ${cmp()}))`,
      `(not (or ${cmp()} (and ${cmp()} ${cmp()})))`,
    ]);
    return Q('andor-step', 3, 'step', 'bsl', 'and / or', '', expr, 2);
  });
  add(3, 'cond-predict', () => {
    const k = R(1, 9);
    const setup = `(define (f x)\n  (cond [(and (even? x) (> x ${k})) 'big-even]\n        [(or (odd? x) (= x ${k})) 'odd-or-${k}]\n        [(< x 0) 'neg]))`;
    return Q('cond-predict', 3, 'predict', 'bsl', 'cond', setup, `(f ${pick([R(-6, 14), -2, k, 0])})`, 2);
  });

  // L04
  add(4, 'nat-predict', () => {
    const v = pick([
      [`(define (f n)\n  (cond [(zero? n) ${R(0, 2)}]\n        [else (${pick(['+', '*'])} n (f (sub1 n)))]))`, `(f ${R(1, 5)})`],
      [`(define (f n)\n  (cond [(< n 10) n]\n        [else (+ (remainder n 10) (f (quotient n 10)))]))`, `(f ${R(100, 99999)})`],
      [`(define (f n)\n  (cond [(zero? n) 0]\n        [(even? n) (f (sub1 n))]\n        [else (+ 1 (f (sub1 n)))]))`, `(f ${R(3, 15)})`],
      [`(define (f n k)\n  (cond [(< n k) 0]\n        [else (+ 1 (f (- n k) k))]))`, `(f ${R(10, 40)} ${R(2, 7)})`],
    ]);
    return Q('nat-predict', 4, 'predict', 'bsl', 'recursion', v[0], v[1], 2);
  });
  add(4, 'nat-step', () => {
    const setup = `(define (sum-to n)\n  (cond [(zero? n) 0]\n        [else (+ n (sum-to (sub1 n)))]))`;
    return Q('nat-step', 4, 'step', 'bsl', 'recursion steps', setup, `(sum-to ${R(1, 2)})`, 2);
  });

  // L05
  add(5, 'list-predict', () => {
    const a = nums(R(1, 3), 1, 9), b = nums(R(0, 3), 1, 9);
    const e = pick([
      `(cons ${L(a)} ${L(b)})`, `(list ${L(a)} ${L(b)})`, `(append ${L(a)} ${L(b)})`, `(cons ${a[0]} ${L(b)})`,
      `(append ${L(a)} ${a[0]})`, `(cons ${a[0]} ${b.length ? b[0] : 7})`, `(first (rest (list ${L(a)} ${L(b)})))`,
      `(length (list ${L(a)} ${L(b)} empty))`, `(length (append ${L(a)} ${L(b)}))`, `(rest ${L(a)})`,
      `(empty? (rest (list ${a[0]})))`, `(cons? (list empty))`, `(first ${L(b)})`, `(list empty)`,
      `(second (cons ${a[0]} ${L(b)}))`, `(list (cons ${a[0]} empty) (list ${a[0]}))`, `(rest (rest (list ${a.join(' ')})))`,
    ]);
    return Q('list-predict', 5, 'predict', 'bsl+', 'cons / list / append', '', e, 1);
  });

  // L06/L07
  const LISTFNS = [
    ['count-if-big', 'k', `(define (count-big lst k)\n  (cond [(empty? lst) 0]\n        [(> (first lst) k) (+ 1 (count-big (rest lst) k))]\n        [else (count-big (rest lst) k)]))`, (l) => `(count-big ${L(l)} ${R(0, 5)})`],
    ['keep-evens', '', `(define (keep-evens lst)\n  (cond [(empty? lst) empty]\n        [(even? (first lst)) (cons (first lst) (keep-evens (rest lst)))]\n        [else (keep-evens (rest lst))]))`, (l) => `(keep-evens ${L(l)})`],
    ['dup', '', `(define (dup lst)\n  (cond [(empty? lst) empty]\n        [else (cons (first lst) (cons (first lst) (dup (rest lst))))]))`, (l) => `(dup ${L(l.slice(0, 3))})`],
    ['remove-first', '', `(define (remove-first x lst)\n  (cond [(empty? lst) empty]\n        [(= x (first lst)) (rest lst)]\n        [else (cons (first lst) (remove-first x (rest lst)))]))`, (l) => `(remove-first ${pick(l)} ${L(l)})`],
    ['insert', '', `(define (insert n sorted)\n  (cond [(empty? sorted) (cons n empty)]\n        [(<= n (first sorted)) (cons n sorted)]\n        [else (cons (first sorted) (insert n (rest sorted)))]))`, (l) => `(insert ${R(-2, 10)} ${L(l.slice().sort((a, b) => a - b))})`],
    ['my-max', '', `(define (my-max lst)\n  (cond [(empty? (rest lst)) (first lst)]\n        [else (max (first lst) (my-max (rest lst)))]))`, (l) => `(my-max ${L(l)})`],
    ['pairs', '', `(define (pairs lst)\n  (cond [(or (empty? lst) (empty? (rest lst))) empty]\n        [else (cons (+ (first lst) (second lst)) (pairs (rest lst)))]))`, (l) => `(pairs ${L(l)})`],
    ['last-two', '', `(define (f lst)\n  (cond [(empty? (rest lst)) (list (first lst))]\n        [else (append (f (rest lst)) (list (first lst)))]))`, (l) => `(f ${L(l)})`],
  ];
  add(6, 'listrec-predict', () => {
    const [, , setup, mk] = pick(LISTFNS);
    return Q('listrec-predict', 6, 'predict', 'bsl+', 'list recursion', setup, mk(nums(R(1, 5))), 2);
  });
  add(6, 'listrec-step', () => {
    const setup = pick([
      `(define (total lst)\n  (cond [(empty? lst) 0]\n        [else (+ (first lst) (total (rest lst)))]))`,
      `(define (count-pos lst)\n  (cond [(empty? lst) 0]\n        [(> (first lst) 0) (+ 1 (count-pos (rest lst)))]\n        [else (count-pos (rest lst))]))`,
    ]);
    const fn = setup.match(/define \((\S+)/)[1];
    return Q('listrec-step', 6, 'step', 'bsl+', 'list recursion steps', setup, `(${fn} (list ${nums(R(1, 2), -2, 5).join(' ')}))`, 2);
  });
  add(7, 'produce-predict', () => {
    const v = pick([
      [`(define (sq-all lst)\n  (cond [(empty? lst) empty]\n        [else (cons (sqr (first lst)) (sq-all (rest lst)))]))`, (l) => `(sq-all ${L(l)})`],
      [`(define (f lst)\n  (cond [(empty? lst) empty]\n        [(odd? (first lst)) (f (rest lst))]\n        [else (cons (list (first lst)) (f (rest lst)))]))`, (l) => `(f ${L(l)})`],
      [`(define (countdown n)\n  (cond [(zero? n) (cons 0 empty)]\n        [else (cons n (countdown (sub1 n)))]))`, () => `(countdown ${R(1, 5)})`],
      [`(define (f lst)\n  (cond [(empty? lst) (list 'end)]\n        [else (cons (first lst) (cons '- (f (rest lst))))]))`, (l) => `(f ${L(l.slice(0, 3))})`],
    ]);
    return Q('produce-predict', 7, 'predict', 'bsl+', 'producing lists', v[0], v[1](nums(R(0, 5))), 2);
  });

  // L08
  // (mcq-ish efficiency is in the bank)

  // L09
  add(9, 'twolist-predict', () => {
    const a = nums(R(0, 4), 0, 9).sort((x, y) => x - y), b = nums(R(0, 4), 0, 9).sort((x, y) => x - y);
    const v = pick([
      [`(define (merge a b)\n  (cond [(empty? a) b]\n        [(empty? b) a]\n        [(<= (first a) (first b)) (cons (first a) (merge (rest a) b))]\n        [else (cons (first b) (merge a (rest b)))]))`, `(merge ${L(a)} ${L(b)})`],
      [`(define (zip-add a b)\n  (cond [(or (empty? a) (empty? b)) empty]\n        [else (cons (+ (first a) (first b)) (zip-add (rest a) (rest b)))]))`, `(zip-add ${L(a)} ${L(b)})`],
      [`(define (my-list-ref lst n)\n  (cond [(zero? n) (first lst)]\n        [else (my-list-ref (rest lst) (sub1 n))]))`, `(my-list-ref ${L(a.length ? a : [4])} ${R(0, 3)})`],
      [`(define (prefix? a b)\n  (cond [(empty? a) true]\n        [(empty? b) false]\n        [else (and (= (first a) (first b)) (prefix? (rest a) (rest b)))]))`, `(prefix? ${L(a.slice(0, 2))} ${L(a)})`],
      [`(define (take-n lst n)\n  (cond [(or (zero? n) (empty? lst)) empty]\n        [else (cons (first lst) (take-n (rest lst) (sub1 n)))]))`, `(take-n ${L(b)} ${R(0, 5)})`],
    ]);
    return Q('twolist-predict', 9, 'predict', 'bsl+', 'two lists', v[0], v[1], 2);
  });

  // L10
  add(10, 'acc-predict', () => {
    const l = nums(R(1, 5), -3, 9);
    const v = pick([
      [`(define (rev lst acc)\n  (cond [(empty? lst) acc]\n        [else (rev (rest lst) (cons (first lst) acc))]))`, `(rev ${L(l)} ${pick(['empty', '(list 0)'])})`],
      [`(define (f lst acc)\n  (cond [(empty? lst) empty]\n        [else (cons (+ acc (first lst)) (f (rest lst) (+ acc (first lst))))]))`, `(f ${L(l)} 0)`],
      [`(define (g lst best)\n  (cond [(empty? lst) best]\n        [(> (first lst) best) (g (rest lst) (first lst))]\n        [else (g (rest lst) best)]))`, `(g ${L(l)} ${R(0, 6)})`],
      [`(define (h lst acc)\n  (cond [(empty? lst) acc]\n        [else (h (rest lst) (- (first lst) acc))]))`, `(h ${L(l)} 0)`],
      [`(define (to-num digits acc)\n  (cond [(empty? digits) acc]\n        [else (to-num (rest digits) (+ (* 10 acc) (first digits)))]))`, `(to-num ${L(nums(R(1, 4), 0, 9))} 0)`],
    ]);
    return Q('acc-predict', 10, 'predict', 'bsl+', 'accumulators', v[0], v[1], 2);
  });

  // L11
  add(11, 'lol-predict', () => {
    const keys = shuffle(SYMS).slice(0, 3);
    const al = `(list ${keys.map((k) => `(list ${k} ${R(1, 9)})`).join(' ')})`;
    const tbl = `(list (list ${nums(3, 0, 9).join(' ')}) (list ${nums(3, 0, 9).join(' ')}))`;
    const v = pick([
      [`(define (lookup k al)\n  (cond [(empty? al) false]\n        [(symbol=? k (first (first al))) (second (first al))]\n        [else (lookup k (rest al))]))`, `(lookup ${pick(SYMS)} ${al})`],
      ['', `(second (first (rest ${al})))`],
      ['', `(first (rest (first ${tbl})))`],
      [`(define (row-sums t)\n  (cond [(empty? t) empty]\n        [else (cons (sum (first t)) (row-sums (rest t)))]))\n(define (sum r)\n  (cond [(empty? r) 0]\n        [else (+ (first r) (sum (rest r)))]))`, `(row-sums ${tbl})`],
      [`(define (firsts t)\n  (cond [(empty? t) empty]\n        [else (cons (first (first t)) (firsts (rest t)))]))`, `(firsts ${tbl})`],
      ['', `(length (first (list ${al})))`],
    ]);
    return Q('lol-predict', 11, 'predict', 'bsl+', 'lists of lists', v[0], v[1], 2);
  });

  // L12
  add(12, 'string-predict', () => {
    const w = pick(WORDS), u = pick(WORDS);
    const e = pick([
      `(list->string (reverse (string->list "${w}")))`, `(string->list "${w.slice(0, 3)}")`, `(string-length "${w} ${u}")`,
      `(substring "${w}" ${R(0, 2)})`, `(string-append "${w}" " " "${u}")`, `(string<? "${w}" "${u}")`,
      `(first (rest (string->list "${w}")))`, `(char-upcase (first (string->list "${w}")))`, `(string=? "${w}" "${w.toUpperCase()}")`,
      `(list->string (list #\\${w[0]} #\\${u[0]}))`, `(char->integer #\\${w[0]})`, `(string-upcase "${w}")`,
      `(substring "${w}" 1 ${w.length + 1})`, `(char-alphabetic? (first (string->list "${R(0, 9)}${w}")))`,
    ]);
    return Q('string-predict', 12, 'predict', 'bsl+', 'strings', '', e, 1);
  });

  // L13 — F26 binary trees are lists: (list label left right)
  const BT = `(define (mk-node label left right) (list label left right))\n(define (get-label bt) (first bt))\n(define (get-left bt) (second bt))\n(define (get-right bt) (third bt))`;
  add(13, 'bst-predict', () => {
    const keys = shuffle([1, 2, 3, 4, 5, 6, 7, 8, 9]).slice(0, R(3, 6));
    const setup = `${BT}\n(define (insert k t)\n  (cond [(empty? t) (mk-node k empty empty)]\n        [(< k (get-label t)) (mk-node (get-label t) (insert k (get-left t)) (get-right t))]\n        [else (mk-node (get-label t) (get-left t) (insert k (get-right t)))]))\n(define (height t)\n  (cond [(empty? t) 0]\n        [else (+ 1 (max (height (get-left t)) (height (get-right t))))]))\n(define (inorder t)\n  (cond [(empty? t) empty]\n        [else (append (inorder (get-left t)) (cons (get-label t) (inorder (get-right t))))]))`;
    const tree = keys.reduce((acc, k) => `(insert ${k} ${acc})`, 'empty');
    const e = pick([`(height ${tree})`, `(get-label (get-left ${tree}))`, `(inorder ${tree})`, `(get-label ${tree})`, `(insert ${keys[0]} empty)`]);
    return Q('bst-predict', 13, 'predict', 'bsl+', 'BST', setup, e, 2);
  });
  add(13, 'bt-step', () => {
    const a = R(1, 4), b = R(1, 4), c = R(5, 9);
    const e = pick([
      `(get-label (get-left (mk-node (+ ${a} ${b}) (mk-node ${c} empty empty) empty)))`,
      `(get-right (mk-node ${c} empty (mk-node (* ${a} ${b}) empty empty)))`,
    ]);
    return Q('bt-step', 13, 'step', 'bsl+', 'tree selectors', BT, e, 2);
  });

  // L14
  add(14, 'genrec-predict', () => {
    const v = pick([
      [`(define (euclid a b)\n  (cond [(zero? b) a]\n        [else (euclid b (remainder a b))]))`, `(euclid ${R(20, 120)} ${R(6, 60)})`],
      [`(define (collatz n)\n  (cond [(= n 1) 0]\n        [(even? n) (+ 1 (collatz (/ n 2)))]\n        [else (+ 1 (collatz (+ 1 (* 3 n))))]))`, `(collatz ${R(2, 12)})`],
      [`(define (halvings n)\n  (cond [(< n 2) empty]\n        [else (cons n (halvings (quotient n 2)))]))`, `(halvings ${R(5, 100)})`],
      [`(define (fast-expt b n)\n  (cond [(zero? n) 1]\n        [(even? n) (sqr (fast-expt b (/ n 2)))]\n        [else (* b (fast-expt b (sub1 n)))]))`, `(fast-expt ${R(2, 3)} ${R(3, 10)})`],
    ]);
    return Q('genrec-predict', 14, 'predict', 'bsl+', 'general recursion', v[0], v[1], 2);
  });

  // L16
  add(16, 'local-step', () => {
    const a = R(1, 4), b = R(1, 5);
    const setup = pick([
      `(define (f x)\n  (local [(define y (* x ${a}))]\n    (+ y ${b})))`,
      `(define (f x)\n  (local [(define y (+ x ${a}))\n          (define z (* y 2))]\n    (- z y)))`,
      `(define (f x)\n  (local [(define (g n) (* n ${a}))]\n    (g (+ x ${b}))))`,
      `(define y ${b})\n(define (f x)\n  (local [(define y (* x ${a}))]\n    (+ x y)))`,
    ]);
    return Q('local-step', 16, 'step', 'isl', 'local', setup, pick([`(f ${R(1, 5)})`, `(+ 1 (f ${R(0, 3)}))`]), 2);
  });
  add(16, 'local-predict', () => {
    const x = R(1, 6), k = R(2, 4);
    const v = pick([
      [`(define x ${x})\n(define (f x)\n  (local [(define x2 (* ${k} x))]\n    (+ x x2)))`, `(+ x (f ${R(1, 5)}))`],
      [`(define x ${x})\n(define (g y)\n  (local [(define x (+ y ${k}))\n          (define z (* x 2))]\n    (- z x)))`, `(list x (g ${R(0, 5)}) x)`],
      [`(define (h n)\n  (local [(define a (* n n))\n          (define (sq m) (* m a))]\n    (sq ${k})))`, `(h ${R(1, 4)})`],
    ]);
    return Q('local-predict', 16, 'predict', 'isl', 'scope', v[0], v[1], 2);
  });

  // L17
  add(17, 'lambda-step', () => {
    const a = R(1, 6), b = R(1, 6);
    const v = pick([
      ['', `((lambda (x y) (${pick(['+', '*', '-'])} (* 2 x) y)) ${a} ${b})`],
      [`(define (g x y) (+ (sqr x) y))`, `(g ${a} (- ${b} 1))`],
      ['', `((lambda (f) (f (f ${a}))) (lambda (x) (* x ${R(2, 3)})))`],
      [`(define (twice f x) (f (f x)))`, `(twice (lambda (n) (+ n ${b})) ${a})`],
    ]);
    return Q('lambda-step', 17, 'step', 'isl+', 'lambda', v[0], v[1], 2);
  });

  // L18
  add(18, 'fof-predict', () => {
    const a = R(1, 6), b = R(2, 5);
    const setup = `(define (make-adder n) (lambda (x) (+ x n)))\n(define (my-compose f g) (lambda (x) (f (g x))))\n(define (twice f) (my-compose f f))`;
    const e = pick([
      `((make-adder ${a}) ${b})`, `((my-compose sqr (make-adder ${a})) ${b})`, `((my-compose (make-adder ${a}) sqr) ${b})`,
      `((twice (twice (make-adder ${a}))) ${b})`, `((twice sqr) ${b})`, `(((lambda (x) (lambda (y) (- x y))) ${a}) ${b})`,
      `((first (list sqr add1 (make-adder ${a}))) ${b})`, `((third (list sqr add1 (make-adder ${a}))) ${b})`,
    ]);
    return Q('fof-predict', 18, 'predict', 'isl+', 'functions as values', setup, e, 2);
  });

  // L19 — the big one
  const UN = () => pick([`(lambda (x) (* x ${R(2, 3)}))`, `(lambda (x) (+ x ${R(1, 5)}))`, `(lambda (x) (- ${R(0, 5)} x))`, 'sqr', 'add1', `(lambda (x) (quotient x 2))`]);
  const PRED = () => pick(['even?', 'odd?', `(lambda (x) (> x ${R(0, 5)}))`, `(lambda (x) (< x ${R(1, 6)}))`, `(lambda (x) (zero? (remainder x ${R(2, 3)})))`]);
  const BIN = () => pick(['+', '*', 'max', '(lambda (x acc) (- x acc))', '(lambda (x acc) (+ (* 2 acc) x))', `(lambda (x acc) (cons (* x ${R(2, 3)}) acc))`,
    '(lambda (x acc) (cons x (cons x acc)))', '(lambda (x acc) (append acc (list x)))', `(lambda (x acc) (cond [(even? x) (+ acc 1)] [else acc]))`, 'cons']);
  add(19, 'alf-predict', () => {
    const l = L(nums(R(2, 5), -2, 9));
    let e;
    const k = R(0, 9);
    if (k === 0) e = `(map ${UN()} ${l})`;
    else if (k === 1) e = `(filter ${PRED()} ${l})`;
    else if (k === 2 || k === 3) {
      const f = BIN();
      const base = /cons|append/.test(f) ? 'empty' : f === '*' ? '1' : f === 'max' ? '0' : '0';
      e = `(${pick(['foldr', 'foldl'])} ${f} ${base} ${l})`;
    } else if (k === 4) e = `(build-list ${R(2, 6)} ${pick(['add1', 'sqr', `(lambda (i) (* i ${R(2, 3)}))`, `(lambda (i) (list i))`, `(lambda (i) (- ${R(3, 6)} i))`])})`;
    else if (k === 5) e = `(foldr + 0 (map ${UN()} (filter ${PRED()} ${l})))`;
    else if (k === 6) e = `(map ${UN()} (filter ${PRED()} ${l}))`;
    else if (k === 7) e = `(foldl cons empty (map ${UN()} ${l}))`;
    else if (k === 8) e = `(length (filter ${PRED()} (build-list ${R(4, 9)} ${pick(['sqr', 'add1', '(lambda (i) (* 3 i))'])})))`;
    else e = `(foldr (lambda (x acc) (cond [(${pick(['even?', 'odd?'])} x) (cons x acc)] [else acc])) empty ${l})`;
    return Q('alf-predict', 19, 'predict', 'isl+', 'abstract list functions', '', e, 2);
  });
  add(19, 'alf-strings', () => {
    const ws = shuffle(WORDS).slice(0, R(2, 4)).map((w) => `"${w}"`);
    const e = pick([
      `(foldr string-append "" (list ${ws.join(' ')}))`, `(foldl string-append "" (list ${ws.join(' ')}))`,
      `(map string-length (list ${ws.join(' ')}))`, `(filter (lambda (s) (> (string-length s) ${R(2, 5)})) (list ${ws.join(' ')}))`,
      `(foldr (lambda (s acc) (+ (string-length s) acc)) 0 (list ${ws.join(' ')}))`,
      `(list->string (map char-upcase (string->list ${ws[0]})))`, `(list->string (filter (lambda (c) (not (char=? c #\\a))) (string->list ${ws[0]})))`,
    ]);
    return Q('alf-strings', 19, 'predict', 'isl+', 'ALFs on strings', '', e, 2);
  });

  // L20
  add(20, 'graph-predict', () => {
    const nodes = ["'A", "'B", "'C", "'D", "'E"];
    const adj = nodes.map((n, i) => {
      const outs = nodes.slice(i + 1).filter(() => Math.random() < 0.45);
      return `(list ${n} (list ${outs.join(' ')}))`;
    });
    const setup = `(define g (list ${adj.join('\n              ')}))\n(define (neighbours v g)\n  (cond [(empty? g) empty]\n        [(symbol=? v (first (first g))) (second (first g))]\n        [else (neighbours v (rest g))]))\n(define (find-path orig dest g)\n  (cond [(symbol=? orig dest) (list dest)]\n        [else (local [(define nbrs (neighbours orig g))\n                      (define path (find-path/list nbrs dest g))]\n                (cond [(empty? path) empty]\n                      [else (cons orig path)]))]))\n(define (find-path/list nbrs dest g)\n  (cond [(empty? nbrs) empty]\n        [else (local [(define path (find-path (first nbrs) dest g))]\n                (cond [(empty? path) (find-path/list (rest nbrs) dest g)]\n                      [else path]))]))`;
    const e = pick([`(neighbours ${pick(nodes)} g)`, `(find-path 'A ${pick(nodes.slice(1))} g)`, `(find-path ${pick(nodes.slice(0, 3))} 'E g)`, `(length (neighbours 'A g))`]);
    return Q('graph-predict', 20, 'predict', 'isl+', 'graphs', setup, e, 2);
  });

  // L21
  add(21, 'lcg-predict', () => {
    const a = pick([5, 7, 11, 13]), c = pick([1, 3, 7]), m = pick([16, 32, 100]);
    const setup = `(define (next-seed s) (modulo (+ (* ${a} s) ${c}) ${m}))\n(define (seeds s n)\n  (cond [(zero? n) empty]\n        [else (cons s (seeds (next-seed s) (sub1 n)))]))`;
    const e = pick([`(next-seed ${R(0, m - 1)})`, `(seeds ${R(0, m - 1)} ${R(3, 5)})`, `(next-seed (next-seed ${R(0, 9)}))`]);
    return Q('lcg-predict', 21, 'predict', 'isl+', 'pseudo-random', setup, e, 2);
  });

  window.GEN = G;
})();
