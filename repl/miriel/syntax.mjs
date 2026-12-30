// Immediate highlighting and Enter indentation while the worker is
// starting. The LSP supplies semantic queries and document formatting.
const forms = /^(?:def\w+|cl-def\w+|let\*?|lambda|cond|if|when|unless|dolist|dotimes|while|catch|unwind-protect|condition-case|progn|prog[12]|ignore-errors|and|or)$/u;
const number = /^(?:[+-]?(?:\d+\.?|\d*\.\d+)(?:[eE][+-]?\d+)?|#(?:[xX][+-]?[\da-fA-F]+|[bB][+-]?[01]+|[oO][+-]?[0-7]+))$/u;
const symbol = /^(?:\\.|[^\s;#"'(),\x60[\]\\])+/u;

function string(stream, state) {
  state.quoted = true;
  while (!stream.eol()) {
    const c = stream.next();
    if (c === '"') {state.quoted = false; break;}
    if (c === '\\') stream.next();
  }
  return 'string';
}

export const elisp = {
  name: 'elisp',
  languageData: {commentTokens: {line: ';;'}, closeBrackets: {brackets: ['(', '[', '"']}},
  startState: () => ({context: null, quoted: false}),
  token(stream, state) {
    if (state.quoted) return string(stream, state);
    if (stream.eatSpace()) return null;
    if (stream.eat(';')) {stream.skipToEnd(); return 'comment';}
    if (stream.match(/^(?:#?['\x60]|,@?)/u)) return 'meta';
    const column = stream.column();
    const parent = state.context;
    if (stream.eat(/[)\]]/u)) {
      state.context = parent?.outer ?? null;
      return 'bracket';
    }
    const head = parent?.head;
    if (head) state.context = {...parent, head: false};
    if (stream.eat(/[([]/u)) {
      state.context = {outer: state.context, head: stream.current() === '(', indent: column + 1};
      return 'bracket';
    }
    if (stream.eat('"')) return string(stream, state);
    if (stream.eat('?')) {
      stream.match(/^(?:\\(?:[ACMHSs]-|\^))*(?:\\(?:N\{[^}]*\}|[uxU][a-fA-F\d]+|[0-7]{1,3}|.)|.)/u);
      return 'number';
    }
    stream.eat('#');
    if (!stream.match(symbol) && !stream.current()) stream.next();
    const name = stream.current();
    if (number.test(name)) return 'number';
    if (name === 't' || name === 'nil' || name.startsWith(':')) return 'atom';
    if (name.startsWith('&')) return 'variableName.special';
    if (head && forms.test(name)) {
      state.context.indent = parent.indent - 1 + stream.indentUnit;
      return 'keyword';
    }
    return head ? 'variableName.function' : 'variableName';
  },
  indent: state => state.quoted ? null : state.context?.indent ?? 0,
};
