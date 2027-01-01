import { type Proc } from "./process.js"

export type Cmd =
	| { tag: "GetAllClientsByPriority"; }			// => Client[]
	| { tag: "GetAccount"; pubKey: Uint8Array }		// => Account
	| { tag: "GetAccountName"; pubKey: Uint8Array }		// => string
	| { tag: "GetAllSymmetricKeys"; }			// => Map<string, Uint8Array>
	| { tag: "GetInt" }
	| { tag: "PutInt"; value: number }
	| { tag: "PutString"; value: string };

export const lift = (cmd: Cmd): Proc<Cmd, any> =>
	({ tag: "Req", cmd, next: (s: any) => ({ tag: "Done", result: s }) });

export const getAllClientsByPriority = lift({ tag: "GetAllClientsByPriority" });

export const getAccount = (pubKey: Uint8Array) =>
	lift({ tag: "GetAccount", pubKey: pubKey });

export const getAccountName = (pubKey: Uint8Array) =>
	lift({ tag: "GetAccountName", pubKey: pubKey });

export const getAllSymmetricKeys = lift({ tag: "GetAllSymmetricKeys" });

// TYPE RESULT

export type Result<R> = | Error | { success: true; value: R; }
export type Error = { success: false; message: string }

export const isError = <R>(r: Result<R>): r is Error => r.success === false

export const error =
	<R>(msg: string): Result<R> => ({ success: false, message: msg });

export const success = <R>(v: R): Result<R> => ({ success: true, value: v });
