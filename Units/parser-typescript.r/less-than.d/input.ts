// "<" as the less-than or shift operator. See #4000.
const foo = () => {
  return 1 < 2 ? 'foo' : 'bar'
}

const bar = () => {}

function inBrackets(x: number, y: number) {
  const list = [x < y]
  const obj = { less: x < y }
  let i = (x < y) ? 1 : 2
  for (let j = 0, n = 1; j < n; j++) {}
}

// ">" in the brackets opened after "<" doesn't close "<".
const small = x < 10
const inc = (v: number) => v + 1
function check(n: number) {
  if (n > 3) { return 1 }
}

function inDefault(a = x < y, cb = () => {}, c = 1) {
  const local = 1
}

enum Flags {
  A = 1 << 0,
  B = 1 << 1
}

class Range {
  from = 0
  to = 1
  empty = (this.from < this.to)
}

// "<" and ">" enclosing types. ">" of "=>" doesn't close "<".
const callbacks = new Map<string, () => void>()
const nested = new Map<string, { f: (a: Array<[number, string]>) => void; n: number }>()
let handler: Array<(a: number[]) => { ok: boolean }> = []
type Getter = Promise<() => string>
class Choice<T='a', U extends () =>'b' = () =>'b'> {
  chosen = 1
}

interface Last {
  value: Map<string, (n: number) => void>
  end: number
}
