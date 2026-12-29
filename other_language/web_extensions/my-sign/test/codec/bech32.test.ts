import { describe, it, expect } from "vitest";
import * as bech32 from "../../src/codec/bech32.ts"
import samples from "../fixtures/nip19.json";

describe("Bech32", () => {
	testCodec("npub", samples.npub);
	testCodec("nsec", samples.nsec);
});

function
testCodec(h: string, ed: Sample)
{
	it(`encodes ${h} correctly`, () => {
		expect(encode(h, ed.decoded)).toBe(ed.encoded);
	});
	it(`decodes ${h} correctly`, () => {
		expect(decode(ed.encoded)).toBe(ed.decoded)
	});
}

function
encode(h: string, d: string)
{
	return bech32.encode(h, fromHex(d));
}

function
decode(e: string)
{
	return toHex(bech32.decode(e).dp);
}

function
toHex(a: Uint8Array): string
{
	return Array.from(a).map(b => b.toString(16).padStart(2, "0")).join("");
}

function
fromHex(h: string): Uint8Array
{
	return new Uint8Array(
		h.match(/.{1,2}/gu)!.map(byte => parseInt(byte, 16)) );
}

type Sample = {
	encoded: string;
	decoded: string; };
