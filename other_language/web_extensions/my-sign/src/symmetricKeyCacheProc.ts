import { type Proc, pure, bind } from "./process.js"
import { type Cmd, getAllSymmetricKeys } from "./cmd.js"

export function
get(pk: string): Proc<Cmd, Uint8Array | undefined>
{
	return bind(
		getAllSymmetricKeys, sks => pure(sks[pk]));


		/* {
		console.log("symmetricKeyCacheProc.ts: GET", sks);
		return pure(sks[pk])
		}
		);
		*/
}
