import { type Proc, pure, bind } from "./process.js"
import { type Cmd, runCmd, getAllSymmetricKeys } from "./cmd.js"

export function
get(pk: string): Proc<Cmd, Uint8Array | undefined>
{
	return bind(
		getAllSymmetricKeys, sks =>
		pure(sks[pk])
		);
}
