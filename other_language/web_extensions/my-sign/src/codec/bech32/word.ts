export const p5sTo40 = (ws: number[]): bigint =>
	ws.reduce((w, x, i) => w | BigInt(x) << BigInt(35 - 5 * i), 0n);

export const p8sTo40 = (ws: number[]): bigint =>
	ws.reduce((w, x, i) => w | BigInt(x) << BigInt(32 - 8 * i), 0n);

export const unp30To5s = (w: number): number[] =>
	[25, 20, 15, 10, 5, 0].map(i => (w >>> i) & 31);

export const unp40To5s = (w: bigint): number[] =>
	[35, 30, 25, 20, 15, 10, 5, 0].map(i => Number(w >> BigInt(i) & 31n));

export const unp40To8s = (w: bigint): number[] =>
	[32, 24, 16, 8, 0].map(i => Number(w >> BigInt(i) & 255n));
