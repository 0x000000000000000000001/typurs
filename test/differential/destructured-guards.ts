type Job = { status: "done"; result: number } | { status: "waiting"; result: string }
declare const job: Job
const { status: state, result } = job
if (state === "done") result.toFixed()
else result.toUpperCase()

function display({status, result: value}: Job) {
  if (status !== "waiting") return value.toFixed()
  return value.trim()
}

declare const pair: readonly ["done", number] | readonly ["waiting", string]
const [key, output] = pair
if (key === "done") output.toFixed()
else if (key === "waiting") output.trim()
else { const impossible: never = output }
