type Job = { status: "done"; result: number } | { status: "waiting"; result: string }
declare const job: Job
const { status: state, result } = job
if (state === "done") result.toUpperCase()
{ const state = "done"; if (state === "done") result.toFixed() }
{ const result = true; if (state === "done") result.toFixed() }

let { status: edited, result: output } = job
if (edited === "done") output.toFixed()
const { status: key, result: fallback = "none" } = job
if (key === "done") fallback.toFixed()

function mutated({status, result: value}: Job) {
  if (status === "done") value.toFixed()
  value = "later"
}
function capture({status, result: value}: Job) {
  if (status === "done") value.toFixed()
  return () => { status = "waiting" }
}
