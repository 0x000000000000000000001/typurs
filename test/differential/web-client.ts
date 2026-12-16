async function get(url:string, params: Record<string,string>) {
  const res = await fetch(url, {method: "POST", body: new URLSearchParams(params), headers: { "content-type": "application/json" }, redirect: "follow" });
  const str: string = await res.text();
  const status: number = res.status;
  const h: string | null = res.headers.get("location");
  const invalid: string = res.status;
  const key: boolean = await res.text();
  const bad: string = res.headers.get("test");
  const bad2 = fetch(url, {redirect:"unsupported"});
  const bad3 = fetch(123);
  const x = JSON.stringify({ status });
  const y: number = JSON.parse(x).status;
  return { str, status, h, x, y };
}
