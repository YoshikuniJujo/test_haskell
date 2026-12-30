import { type Proc } from "./process.js"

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
lift(cmd: Cmd): Proc<Cmd, any>
{
	return {
		tag: "Req", cmd, next: (s: any) => ({ tag: "Done", result: s })
	};
}
