interface Pending { state:"pending" }
interface Ready { state:"ready" }
interface Working extends Pending { id?:string }
interface Done extends Ready { id:string }
type Status = Done | Working;
function check(s:Status):string {
  if(s.state !== "ready") throw new Error();
  return s.id;
}
function wrong(s:Status):string {
  if(s.state === "ready") throw new Error();
  return s.id;
}
