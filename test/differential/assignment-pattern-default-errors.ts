let attempts: number, text: string
;({ attempts = 'fallback' } = {})
;({ text = 'fallback' } = { text: false })
;({ path: text = 1 } = { path: 'text' })
;({ attempts = attempts } = {} as {})
const fixed = 3
;({ fixed = 2 } = {})
;({ missing = 1 } = {})
const invalid = { attempts = 0 }
let left: number, right: number
;({ left = right, right = 0 } = {})
let values: number[]
;[...values = []] = []
class Channel {
  set #port(port: number) {}
  read() { return this.#port }
}
let prefix: number, suffix: number
;[prefix = 1, suffix = prefix] = []
