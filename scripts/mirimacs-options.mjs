// Startup chooses a host before loading an image. Export the two literal
// string lists from command-line.el so aliases and operands stay in sync.
export function desktopOptions(source) {
  function list(name) {
    const start = source.indexOf('(defconst mirimacs--' + name + '\n');
    if (start < 0) throw Error('Missing mirimacs--' + name);
    const input = source.slice(source.indexOf('\n', start) + 1);
    let at = 0;
    function next() {
      const match = /^\s*("[a-zA-Z0-9-]+"|[()'])/.exec(input.slice(at));
      if (!match) throw Error('Invalid option list mirimacs--' + name);
      at += match[0].length;
      return match[1];
    }
    function strings() {
      const result = [];
      for (let token = next(); token !== ')'; token = next()) {
        if (token === '(') result.push(strings());
        else if (token.startsWith('"')) result.push(JSON.parse(token));
        else throw Error('Unexpected token in mirimacs--' + name);
      }
      return result;
    }
    if (next() !== "'" || next() !== '(') throw Error('Expected quoted list for mirimacs--' + name);
    const values = strings();
    if (next() !== ')') throw Error('Unexpected expression in mirimacs--' + name);
    return values;
  }
  return {options: list('options'), operands: list('operands')};
}
