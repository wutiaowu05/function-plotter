// ===== 数学表达式引擎 (可在 node 与浏览器中运行) =====
// 输出: 供 node 测试的 module.exports；浏览器中直接使用同一份代码。

const CONSTS = { pi: Math.PI, e: Math.E, tau: 2 * Math.PI, phi: (1 + Math.sqrt(5)) / 2 };

const FUNCS = {
  sin: Math.sin, cos: Math.cos, tan: Math.tan,
  asin: Math.asin, acos: Math.acos, atan: Math.atan, atan2: Math.atan2,
  sinh: Math.sinh, cosh: Math.cosh, tanh: Math.tanh,
  asinh: Math.asinh, acosh: Math.acosh, atanh: Math.atanh,
  ln: Math.log, log: Math.log10, log2: Math.log2, log10: Math.log10,
  exp: Math.exp, sqrt: Math.sqrt, cbrt: Math.cbrt,
  abs: Math.abs, sign: Math.sign,
  floor: Math.floor, ceil: Math.ceil, round: Math.round, trunc: Math.trunc,
  min: Math.min, max: Math.max, hypot: Math.hypot,
  pow: Math.pow,
  mod: (a, b) => ((a % b) + b) % b,
  step: (x) => (x < 0 ? 0 : 1),
  if: (c, a, b) => (c ? a : b),
};
const FUNC_NAMES = new Set(Object.keys(FUNCS));

function normalize(s) {
  // 全角 -> 半角
  s = s.replace(/[！-～]/g, ch => String.fromCharCode(ch.charCodeAt(0) - 0xFEE0))
       .replace(/　/g, ' ');
  return s
    .replace(/[−–—]/g, '-')
    .replace(/[×·∙]/g, '*')
    .replace(/÷/g, '/')
    .replace(/（/g, '(').replace(/）/g, ')')
    .replace(/，/g, ',')
    .replace(/π/g, 'pi')
    .replace(/[’′`]/g, '');
}

function stripLHS(s) {
  // 去掉形如 "y=" 或 "f(x)=" 的左边 (但不动 ==)
  const m = s.match(/^\s*[a-zA-Z]\w*\s*(\([^)]*\))?\s*=(?!=)/);
  return m ? s.slice(m[0].length) : s;
}

function tokenize(s) {
  const tokens = [];
  let i = 0;
  const isDigit = c => c >= '0' && c <= '9';
  const isAlpha = c => (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c === '_';
  const isAlnum = c => isAlpha(c) || isDigit(c);
  while (i < s.length) {
    const c = s[i];
    if (c === ' ' || c === '\t' || c === '\n' || c === '\r') { i++; continue; }
    if (isDigit(c) || (c === '.' && isDigit(s[i + 1]))) {
      let j = i + 1;
      while (j < s.length && isDigit(s[j])) j++;
      if (s[j] === '.') { j++; while (j < s.length && isDigit(s[j])) j++; }
      if ((s[j] === 'e' || s[j] === 'E') &&
          (isDigit(s[j + 1]) || ((s[j + 1] === '+' || s[j + 1] === '-') && isDigit(s[j + 2])))) {
        j++; if (s[j] === '+' || s[j] === '-') j++;
        while (j < s.length && isDigit(s[j])) j++;
      }
      tokens.push({ type: 'num', value: parseFloat(s.slice(i, j)) });
      i = j; continue;
    }
    if (isAlpha(c)) {
      let j = i + 1;
      while (j < s.length && isAlnum(s[j])) j++;
      tokens.push({ type: 'name', value: s.slice(i, j) });
      i = j; continue;
    }
    const two = s.slice(i, i + 2);
    if (two === '<=' || two === '>=' || two === '==') { tokens.push({ type: 'op', value: two }); i += 2; continue; }
    if ('+-*/^(),<>='.includes(c)) { tokens.push({ type: 'op', value: c }); i++; continue; }
    throw new Error('无法识别的字符 "' + c + '"');
  }
  tokens.push({ type: 'eof' });
  return tokens;
}

function parse(input) {
  const tokens = tokenize(input);
  let p = 0;
  const peek = () => tokens[p];
  const next = () => tokens[p++];
  const eat = v => { const t = tokens[p]; if (t.type === 'op' && t.value === v) { p++; return true; } return false; };
  const expect = v => { if (!eat(v)) throw new Error('缺少 "' + v + '"'); };
  const isCmpOp = t => t.type === 'op' && ['<', '>', '<=', '>=', '=='].includes(t.value);
  const isFactorStart = t => t.type === 'num' || t.type === 'name' || (t.type === 'op' && t.value === '(');

  function parseExpr() { return parseCompare(); }

  function parseCompare() {
    let left = parseAdd();
    if (!isCmpOp(peek())) return left;
    const parts = [left], ops = [];
    while (isCmpOp(peek())) { ops.push(next().value); parts.push(parseAdd()); }
    return { type: 'cmp', ops, parts };
  }

  function parseAdd() {
    let left = parseMul();
    while (peek().type === 'op' && (peek().value === '+' || peek().value === '-')) {
      const op = next().value;
      left = { type: 'bin', op, a: left, b: parseMul() };
    }
    return left;
  }

  function parseMul() {
    let left = parseUnary();
    while (true) {
      const t = peek();
      if (t.type === 'op' && (t.value === '*' || t.value === '/')) {
        const op = next().value;
        left = { type: 'bin', op, a: left, b: parseUnary() };
      } else if (isFactorStart(t)) {
        left = { type: 'bin', op: '*', a: left, b: parsePower() };
      } else break;
    }
    return left;
  }

  function parseUnary() {
    const t = peek();
    if (t.type === 'op' && (t.value === '+' || t.value === '-')) {
      next();
      const operand = parseUnary();
      return t.value === '-' ? { type: 'neg', a: operand } : operand;
    }
    return parsePower();
  }

  function parsePower() {
    const base = parsePrimary();
    if (peek().type === 'op' && peek().value === '^') {
      next();
      return { type: 'pow', a: base, b: parseUnary() };
    }
    return base;
  }

  function parsePrimary() {
    const t = peek();
    if (t.type === 'num') { next(); return { type: 'num', value: t.value }; }
    if (t.type === 'name') {
      next();
      const name = t.value;
      if (peek().type === 'op' && peek().value === '(' && FUNC_NAMES.has(name)) {
        next();
        const args = [];
        if (!(peek().type === 'op' && peek().value === ')')) {
          args.push(parseExpr());
          while (eat(',')) args.push(parseExpr());
        }
        expect(')');
        return { type: 'call', name, args };
      }
      if (name in CONSTS) return { type: 'const', value: CONSTS[name] };
      return { type: 'var', name };
    }
    if (t.type === 'op' && t.value === '(') {
      next();
      const e = parseExpr();
      expect(')');
      return e;
    }
    throw new Error('意外的符号 "' + (t.value !== undefined ? t.value : t.type) + '"');
  }

  const ast = parseExpr();
  if (peek().type !== 'eof') throw new Error('多余的符号 "' + peek().value + '"');
  return ast;
}

function collectVars(ast, set = new Set()) {
  if (!ast || typeof ast !== 'object') return set;
  if (ast.type === 'var' && ast.name !== 'x') set.add(ast.name);
  for (const k of ['a', 'b']) if (ast[k]) collectVars(ast[k], set);
  if (ast.parts) ast.parts.forEach(n => collectVars(n, set));
  if (ast.args) ast.args.forEach(n => collectVars(n, set));
  return set;
}

function numLit(v) { return v < 0 ? '(' + v + ')' : String(v); }

function compileAst(ast) {
  function gen(n) {
    switch (n.type) {
      case 'num':
      case 'const': return numLit(n.value);
      case 'var': return 'S[' + JSON.stringify(n.name) + ']';
      case 'neg': return '(-' + gen(n.a) + ')';
      case 'pow': return 'Math.pow(' + gen(n.a) + ',' + gen(n.b) + ')';
      case 'bin': return '(' + gen(n.a) + n.op + gen(n.b) + ')';
      case 'call': return 'F[' + JSON.stringify(n.name) + '](' + n.args.map(gen).join(',') + ')';
      case 'cmp': {
        const terms = [];
        for (let i = 0; i < n.ops.length; i++) {
          const op = n.ops[i] === '==' ? '===' : n.ops[i];
          terms.push('(' + gen(n.parts[i]) + op + gen(n.parts[i + 1]) + ')');
        }
        return '(' + terms.join('&&') + '?1:0)';
      }
    }
    throw new Error('未知节点 ' + n.type);
  }
  const body = gen(ast);
  const fn = new Function('S', 'F', '"use strict";return (' + body + ');');
  return fn;
}

function build(input) {
  const src = stripLHS(normalize(input)).trim();
  if (!src) throw new Error('空表达式');
  const ast = parse(src);
  const fn = compileAst(ast);
  const vars = [...collectVars(ast)];
  return {
    vars,
    eval: (x, params) => fn(Object.assign({ x }, params), FUNCS),
  };
}

if (typeof module !== 'undefined') {
  module.exports = { build, parse, normalize, stripLHS, collectVars, FUNC_NAMES, CONSTS };
}

// ===== 自测 =====
if (typeof require !== 'undefined' && require.main === module) {
  let pass = 0, fail = 0;
  const approx = (a, b) => Math.abs(a - b) < 1e-9;
  function t(expr, x, expected, params) {
    try {
      const c = build(expr);
      const got = c.eval(x, params || {});
      const ok = (typeof expected === 'number' && !isFinite(expected))
        ? (got === expected || (isNaN(expected) && isNaN(got)))
        : approx(got, expected);
      if (ok) { pass++; }
      else { fail++; console.log('FAIL', JSON.stringify(expr), 'x=' + x, 'got', got, 'want', expected); }
    } catch (e) {
      fail++; console.log('ERR ', JSON.stringify(expr), e.message);
    }
  }
  function tvars(expr, expected) {
    const c = build(expr);
    const ok = JSON.stringify(c.vars.sort()) === JSON.stringify(expected.sort());
    if (ok) pass++; else { fail++; console.log('VARS FAIL', expr, 'got', c.vars, 'want', expected); }
  }

  t('sin(x)', 0, 0);
  t('cos(x)', 0, 1);
  t('2x+1', 2, 5);
  t('2*x+1', 2, 5);
  t('x^2', 3, 9);
  t('-x^2', 3, -9);
  t('(x+1)(x-1)', 3, 8);
  t('2pi', 0, 2 * Math.PI);
  t('3e', 0, 3 * Math.E);
  t('1/x', 0, Infinity);
  t('log(100)', 0, 2);
  t('ln(e)', 0, 1);
  t('log2(8)', 0, 3);
  t('sqrt(2)^2', 0, 2);
  t('2^-1', 0, 0.5);
  t('2^3^2', 0, 512);        // 右结合 2^(3^2)
  t('abs(-5)', 0, 5);
  t('if(x<0,-x,x)', -3, 3);
  t('if(x<0,-x,x)', 3, 3);
  t('0<x<1', 0.5, 1);
  t('0<x<1', 2, 0);
  t('mod(7,3)', 0, 1);
  t('mod(-1,3)', 0, 2);
  t('a*sin(b*x)', Math.PI / 2, 2, { a: 2, b: 1 });
  t('3x^2y', 1, 6, { y: 2 });    // 3*(x^2)*y
  t('x y', 3, 12, { y: 4 });     // 隐式乘 x*y
  t('e^x', 1, Math.E);
  t('−x', 5, -5);                 // unicode 减号
  t('（x+1）×2', 3, 8);           // 全角括号与乘号
  t('y = sin(x)', 0, 0);          // 去掉 y=
  t('f(x)=x^2', 4, 16);           // 去掉 f(x)=
  t('tan(x)', 0, 0);
  t('floor(2.7)', 0, 2);
  t('max(3,x)', 5, 5);
  t('step(x)', -1, 0);
  t('step(x)', 1, 1);

  tvars('a*sin(b*x)+c', ['a', 'b', 'c']);
  tvars('sin(x)', []);
  tvars('x^2', []);
  tvars('k x + m', ['k', 'm']);

  // 错误处理
  function terr(expr) {
    try { build(expr); fail++; console.log('SHOULD-ERR', expr); }
    catch (e) { pass++; }
  }
  terr('sin(');
  terr('2+*3');
  terr('@');

  console.log('\n通过 ' + pass + ' / 失败 ' + fail);
  if (fail > 0) process.exit(1);
}
