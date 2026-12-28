import { describe, it, expect } from "vitest";
import * as bech32 from "../../src/codec/bech32.ts"
import samples from "../fixtures/nip19.json";

console.log("TEST BECH 32");

console.log(samples);

console.log(bech32.decode(samples.npub.encoded));

describe("dummy", () => {
	it("works", () => {
		expect(1 + 1).toBe(2);
	});
});
