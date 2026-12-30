import { type Proc, bind } from "./process.js"
import { type Client } from "./types.js"
import * as T from "./types.js"
import * as DB from "./db.js"

export async function
readLine(): Promise<string>
{
	return "123";
}

export type Cmd =
	| { tag: "GetAllClientsByPriority"; }			// => Client[]
	| { tag: "GetAccount"; pubKey: Uint8Array }		// => Account
	| { tag: "GetAllSymmetricKeys"; }			// => Map<string, Uint8Array>
	| { tag: "GetInt" }
	| { tag: "PutInt"; value: number }
	| { tag: "PutString"; value: string };

export const getAllClientsByPriority = lift({ tag: "GetAllClientsByPriority" });

export const getAccount = (pubKey: Uint8Array) =>
	lift({ tag: "GetAccount", pubKey: pubKey });

export const getAllSymmetricKeys = lift({ tag: "GetAllSymmetricKeys" });

export function
lift(cmd: Cmd): Proc<Cmd, any> {
	return {
		tag: "Req",
		cmd,
		next: (s: any) => ({
			tag: "Done",
			result: s
		})
	};
}

export const example: Proc<Cmd, any> = bind(
	lift({ tag: "PutString", value: "Hello, " }), () => bind(
	lift({ tag: "PutString", value: "world!\n" }), () => bind(
	lift({ tag: "GetInt" }), n =>
	lift({ tag: "PutInt", value: n + 321 })
	)));

export async function
runCmd<R>(p: Proc<Cmd, R>): Promise<R>
{
	switch (p.tag) {
		case "Req":
			switch (p.cmd.tag) {
				case "GetAllClientsByPriority": {
					const cs: Client[] = await getAllClientsByPriority0();
					return runCmd(p.next(cs));
				}
				case "GetAccount": {
					const acc2: T.Account = await DB.getAccount(p.cmd.pubKey);
					return runCmd(p.next(acc2));
				}
				case "GetAllSymmetricKeys": {
					return runCmd(p.next(undefined));
				}
				case "GetInt": {
					const n = Number(await readLine());
					return runCmd(p.next(n));
				}
				case "PutInt":
					console.log(p.cmd.value);
					return runCmd(p.next(undefined));
				case "PutString":
					console.log(p.cmd.value);
					return runCmd(p.next(undefined));
			}
		case "Done":
			return p.result;
	}
}

async function
getAllClientsByPriority0(): Promise<Client[]>
{
	const cs: Client[] = await DB.getClients();
	cs.sort((a, b) => (b.priority ?? 100) - (a.priority ?? 100));
	return cs;
}
