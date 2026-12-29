import { gen, vrf } from './bech32/polymod.js';
import * as W from './bech32/word.js';

export type Bech32 = { hrp: string, dp: Uint8Array };

export function
encode(hrp: string, dp: Iterable<number>): string
{
	const { ini: ci, lst: cl, lstN: cn } = chunks(5, Array.from(dp));
	const w5i = ci.map(W.p8sTo40).map(W.unp40To5s);
	const w5l = W.unp40To5s(W.p8sTo40(cl)).slice(0, Math.ceil(cn * 8 / 5));
	const w5s = w5i.flat().concat(w5l);
	const chksm = W.unp30To5s(gen([...hrpEx([...hrp]), ...w5s]));
	return hrp + '1' + [...w5s, ...chksm].map(w => charset[w]).join('');
}

export function
decode(enc: string): Bech32
{
	const cs = [...enc];
	const i = cs.lastIndexOf('1'); const hrp = cs.slice(0, i);
	const dp = cs.slice(i + 1).map(c => charset.indexOf(c));
	if (!vrf([...hrpEx(hrp), ...dp])) throw new Error("invalid checksum");
	const { ini: ci, lst: cl, lstN: cn } = chunks(8, dp.slice(0, -6));
	const w8i = ci.map(W.p5sTo40).map(W.unp40To8s);
	const w8l = unpad(W.unp40To8s(W.p5sTo40(cl)), cn * 5 / 8);
	return { hrp: hrp.join(''), dp: new Uint8Array(w8i.flat().concat(w8l)) }
}

const charset = 'qpzry9x8gf2tvdw0s3jn54khce6mua7l';

function
hrpEx(hrp: string[])
{
	const ns: number[] = hrp.map(c => c.charCodeAt(0));
	return [...ns.map(n => n >>> 5), 0, ...ns.map(n => n & 0x1f)];
}

function
unpad(xs: number[], n: number)
{
	if (xs.slice(n).some(x => x !== 0)) throw new Error("invalid padding");
	return xs.slice(0, n);
}

function
chunks(z: number, a: number[]): { ini: number[][], lst: number[], lstN: number }
{
	const ln = a.length;
	if (ln < z) return { ini: [], lst: a, lstN: ln };
	const { ini: i, lst: l, lstN: n } = chunks(z, a.slice(z));
	return { ini: [a.slice(0, z), ...i], lst: l, lstN: n };
}
