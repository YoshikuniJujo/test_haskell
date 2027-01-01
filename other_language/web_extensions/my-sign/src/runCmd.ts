import { type Proc, bind } from "./process.js"
import { type Client } from "./types.js"
import * as T from "./types.js"
import * as DB from "./db.js"

import { type Cmd, type Result, isError } from "./cmd.js"

export async function
run<R>(p: Proc<Cmd, Result<R>>): Promise<R>
{
	console.log("runCmd.ts: BEGIN", p);
	switch (p.tag) {
		case "Req":
			switch (p.cmd.tag) {
				case "GetAllClientsByPriority": {
					const cs: Client[] = await getAllClientsByPriority0();
					return run(p.next(cs));
				}
				case "GetAccount": {
					const acc2: T.Account = await DB.getAccount(p.cmd.pubKey);
					return run(p.next(acc2));
				}
				case "GetAccountName": {
					const anm: string = await DB.getAccountName(p.cmd.pubKey);
					return run(p.next(anm));
				}
				case "GetAllSymmetricKeys": {
					console.log("runCmd.ts: GET ALL SYMMETRIC KEYS");
					const sks: object =
						(await browser.storage.session.get("pswds")).pswds ?? {};
					console.log("runCmd.ts: GET ALL SYMMETRIC KEYS:", sks);
					return run(p.next(sks));
				}
				case "GetInt": {
					const n = Number(await readLine());
					return run(p.next(n));
				}
				case "PutInt":
					console.log(p.cmd.value);
					return run(p.next(undefined));
				case "PutString":
					console.log(p.cmd.value);
					return run(p.next(undefined));
			}
		case "Done":
			console.log("runCmd.ts: DONE:", p.result);
			if (isError(p.result))	throw new Error(p.result.message);
			else 			return (p.result.value);
	}
}

async function
getAllClientsByPriority0(): Promise<Client[]>
{
	const cs: Client[] = await DB.getClients();
	cs.sort((a, b) => (b.priority ?? 100) - (a.priority ?? 100));
	return cs;
}

export async function
readLine(): Promise<string>
{
	return "123";
}
