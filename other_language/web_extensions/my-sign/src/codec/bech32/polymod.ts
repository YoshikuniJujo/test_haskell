export function
gen(ws: number[]): number
{
	return (1 ^ polymod([...ws, 0, 0, 0, 0, 0, 0])) >>> 0;
}

export function
vrf(ws: number[]): boolean
{
	return polymod(ws) === 1;
}

const gen5 = [0x3b6a57b2, 0x26508e6d, 0x1ea119fa, 0x3d4233dd, 0x2a1462b3];
const mask = 0x3fffffff;

function
polymod(ws: number[])
{
	let r = 1;
	for (const w of ws) {
		const h = r >>> 25; r = ((r << 5) | w) >>> 0; r = appG(h, r); }
	return (r & mask) >>> 0;
}

function
appG(w: number, cs: number)
{
	for (let i = 0; i < 5; i++) if ((w & (1 << i)) !== 0) cs ^= gen5[i]!;
	return (cs & mask);
}
