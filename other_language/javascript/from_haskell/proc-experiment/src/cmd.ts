import { createInterface } from "node:readline/promises";
import { stdin, stdout } from "node:process";
import { type Proc, bind } from "./process.js"

export const rl = createInterface({ input: stdin, output: stdout });

export async function
readLine(): Promise<string>
{
	return rl.question("> ");
}

export type Cmd =
	| { tag: "GetInt" }
	| { tag: "PutInt"; value: number }
	| { tag: "PutString"; value: string };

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

export const example: Proc<Cmd, any> =
	bind(lift({ tag: "PutString", value: "Hello, " }), () =>
	bind(lift({ tag: "PutString", value: "world!\n" }), () =>
	bind(lift({ tag: "GetInt" }), n =>
		lift({ tag: "PutInt", value: n + 321 })
	    )));

export async function
runCmd<R>(p: Proc<Cmd, R>): Promise<R>
{
	switch (p.tag) {
		case "Req":
			switch (p.cmd.tag) {
				case "GetInt": {
					const n = Number(await readLine());
					return runCmd(p.next(n));
				}
				case "PutInt":
					console.log(p.cmd.value);
					return runCmd(p.next(undefined));
				case "PutString":
					process.stdout.write(p.cmd.value);
					return runCmd(p.next(undefined));
			}
		case "Done":
			return p.result;
	}
}
