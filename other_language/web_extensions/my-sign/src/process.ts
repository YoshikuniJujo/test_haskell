export type Proc<M, R> =
	| {	tag: "Req";
		cmd: M;
		next: (s: any) => Proc<M, R>; }
	| {	tag: "Done";
		result: R };

export function
map<M, A, B>(f: (a: A) => B, p: Proc<M, A> ): Proc<M, B>
{
	switch (p.tag) {
		case "Req":
			return {
				tag: "Req",
				cmd: p.cmd,
				next: (s: any) => map(f, p.next(s))
			};
		case "Done":
			return {
				tag: "Done",
				result: f(p.result)
			};
	}
}

export function
pure<M, A>(x: A): Proc<M, A>
{
	return { tag: "Done", result: x };
}

export function
bind<M, A, B>(p: Proc<M, A>, f: (a: A) => Proc<M, B>): Proc<M, B>
{
	switch (p.tag) {
		case "Req":
			return {
				tag: "Req",
				cmd: p.cmd,
				next: (s: any) => bind(p.next(s), f) };
		case "Done":
			return f(p.result);
	}
}
