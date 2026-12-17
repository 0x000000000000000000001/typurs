declare const source: { size?: number; text?: string; enabled: boolean }
let size: number = 1, label: string, rest: { enabled: boolean }
({ size = 1, text: label = size.toFixed(), ...rest } = source)
size.toFixed()
label.toLowerCase()
rest.enabled.valueOf()

let x: number = 0, y: number, tail: number[]
;[x = 5, y = x, ...tail] = []
x.toFixed()
y.toFixed()
tail.push(3)

class Meter {
  set #count(n: number) {}
  reset() {
    ({ count: this.#count = 0 } = {})
  }
}

function pick(pair: { left?: string; center?: number }) {
  let left: string, count: number
  return ({ left = 'fallback', center: count = 2 } = pair)
}

let status: 'ready' | 'pending'
;({ status } = { status: 'ready' })
const first: 'ready' = status
;[status] = ['pending']
const second: 'pending' = status
;({ status = 'pending' } = { status: 'ready' })
