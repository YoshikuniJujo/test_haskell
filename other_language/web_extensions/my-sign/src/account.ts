import { scryptAsync } from '@noble/hashes/scrypt.js';
import { randomBytes } from "@noble/hashes/utils.js";
import { xchacha20poly1305 } from '@noble/ciphers/chacha.js'
import { schnorr } from "@noble/secp256k1";
import * as Schnorr from "./crypto/schnorr.js"
import * as Bech32 from "./codec/bech32.js";

type Encrypted = {
	version: number,
	logN: number,
	salt: Uint8Array,
	nonce: Uint8Array,
	keySecurityByte: number,
	ciphertext: Uint8Array
}

export type Event = {
	created_at: number,
	kind: number,
	tags: string[][],
	content: string
}

export type AccountObj = {
	publicKey: Uint8Array;
	logN: number;
	name: string;
	salt: Uint8Array;
	nonce: Uint8Array;
	keySecurityByte: number;
	ciphertext: Uint8Array;
	saltForCheckPassword: Uint8Array;
	hashForCheckPassword: Uint8Array; }

export class
Account
{
	#accountObj: AccountObj;

	constructor(
		pk: Uint8Array, name: string,
		ln: number, slt: Uint8Array, nnc: Uint8Array,
		ksb: number, ct: Uint8Array, sfcp: Uint8Array, hfcp: Uint8Array)
	{
		if (ksb > 2) throw new Error(
			`Invalid key security byte: expected 0, 1, or 2, actual ${ksb}` );
		if (ln < 16 || 22 < ln) throw new Error(
			`Unsupported scrypt log_n: expected 16..22, actual ${ln}` );

		this.#accountObj = {
			publicKey: pk,
			name: name,
			logN: ln,
			salt: slt,
			nonce: nnc,
			keySecurityByte: ksb,
			ciphertext: ct,
			saltForCheckPassword: sfcp,
			hashForCheckPassword: hfcp }
	}

	static async generate(nm: string, pswd: Uint8Array)
	{
		const { secretKey: sk } = schnorr.keygen();
		return this.fromSec(nm, sk, pswd, 1);
	}

	static async fromCryptsec(
		nm: string, csk: Uint8Array, pswd: Uint8Array )
	{
		const e = decodeBytes(csk);
		return this.fromEncrypted(nm, e, pswd);
	}

	static async fromSec(
		nm: string,
		sk: Uint8Array, pswd: Uint8Array, ksb: number)
	{
		const lgn = 16
		const sfcp = randomBytes(16);
//		const sfcp = new Uint8Array(16);
//		webcrypto.getRandomValues(sfcp);
		const hfcp = scryptAsync(
			pswd, sfcp, { N: 2 ** lgn, r: 8, p: 1, dkLen: 32 } );
		const pk = schnorr.getPublicKey(sk);
		let foo;
		try { foo = await encrypt(
				sk, { password: pswd, logN: lgn, keySecurityByte: ksb } ); }
		finally { sk.fill(0); }
		return new Account(
			pk, nm, foo.logN, foo.salt, foo.nonce,
			foo.keySecurityByte, foo.ciphertext, sfcp, await hfcp );

	}

	static fromEncrypted(nm: string, encrypted: Encrypted, pswd: Uint8Array)
	{
		if (encrypted.version !== 2) throw new Error(
			`Invalid ncryptsec version: expected 2, actual ${encrypted.version}` );
		return this.#fromEncrypted(
			nm,
			encrypted.logN,
			encrypted.salt,
			encrypted.nonce,
			encrypted.keySecurityByte,
			encrypted.ciphertext,
			pswd );
	}

	toEncrypted(): Encrypted
	{
		return {
			version: 2,
			logN: this.#accountObj.logN,
			salt: this.#accountObj.salt,
			nonce: this.#accountObj.nonce,
			keySecurityByte: this.#accountObj.keySecurityByte,
			ciphertext: this.#accountObj.ciphertext };
	}

	static async #fromEncrypted(
		nm: string, lgn: number,
		slt: Uint8Array, nnc: Uint8Array, ksb: number,
		ct: Uint8Array, pswd: Uint8Array ): Promise<Account>
	{
		if (ksb > 2) throw new Error(
			"Invalid key security byte: expected 0, 1, or 2, " +
			"actual " + ksb );
		if (lgn < 16 || 22 < lgn) throw new Error(
			"Unsupported scrypt log_n: expected 16..22, " +
			"actual " + lgn );

		const smkey = await scryptAsync(
			pswd, slt, { N: 2 ** lgn, r: 8, p: 1, dkLen: 32 } );

		const cc = xchacha20poly1305(await smkey, nnc, new Uint8Array([ksb]));
		let sk;
		try { sk = await cc.decrypt(ct); }
		catch (e) {
			throw new Error(e?.toString() ?? "bad");
		}
		if (sk === undefined) throw new Error("bad");

		let pk;
		try { pk = schnorr.getPublicKey(sk); }
		finally { sk.fill(0); }

		const sfcp = randomBytes(16);
//		const sfcp = new Uint8Array(16);
//		webcrypto.getRandomValues(sfcp);
		const hfcp = await scryptAsync(
			pswd, sfcp, { N: 2 ** lgn, r: 8, p: 1, dkLen: 32 } );
		return new Account(
			pk, nm, lgn, slt, nnc, ksb, ct, sfcp, hfcp );
	}

	get publicKey() { return this.#accountObj.publicKey; }
	get name() { return this.#accountObj.name; }

	toObject_563e7e39d4()
	{
		return {
			publicKey: this.#accountObj.publicKey,
			name: this.#accountObj.name,
			version: 2,
			logN: this.#accountObj.logN,
			salt: this.#accountObj.salt,
			nonce: this.#accountObj.nonce,
			keySecurityByte: this.#accountObj.keySecurityByte,
			ciphertext: this.#accountObj.ciphertext,
			saltForCheckPassword: this.#accountObj.saltForCheckPassword,
			hashForCheckPassword: this.#accountObj.hashForCheckPassword }
	}

	async checkPassword(pswd: Uint8Array)
	{
		const hfcp = await scryptAsync(
			pswd, this.#accountObj.saltForCheckPassword,
			{ N: 2 ** this.#accountObj.logN, r: 8, p: 1, dkLen: 32 } );
		return equalBytes(hfcp, this.#accountObj.hashForCheckPassword);
	}

	async getSymmetricKey(pswd: Uint8Array)
	{
		return scryptAsync(
			pswd, this.#accountObj.salt,
			{ N: 2 ** this.#accountObj.logN, r: 8, p: 1, dkLen: 32 } );
	}

	async signEvent(ev: Event, smky: Uint8Array): Promise<Schnorr.SignedEvent>
	{
		const cc = xchacha20poly1305(smky, this.#accountObj.nonce, new Uint8Array([this.#accountObj.keySecurityByte]));
		const sk = cc.decrypt(this.#accountObj.ciphertext);
		try {
			return await Schnorr.signEvent(ev, sk, this.#accountObj.publicKey);
		}
		finally { sk.fill(0); }
	}
}

export function
encodeSecretKey(e: Account)
{
	return encode(e.toEncrypted());
}

function
encode(foo: Encrypted): string
{

	return Bech32.encode('ncryptsec',
		new Uint8Array([
			foo.version, foo.logN, ...foo.salt, ...foo.nonce,
			foo.keySecurityByte, ...foo.ciphertext ])) + "\n";
}

function
decode(text: string): Encrypted
{
	const text2 = text.trim();
	const { dp: decoded } = Bech32.decode(text2);
	return decodeBytes(decoded);
}

function
decodeBytes(decoded: Uint8Array): Encrypted
{
	if (decoded.length !== 91) throw new Error(
		`Invalid ncryptsec length: expected 91, actual ${decoded.length}` );

	const [vsn, lgn, slt, nnc, aad, ct] =
		split(decoded, [1, 1, 16, 24, 1, 48]);

	if (!vsn || !lgn || !aad || !slt || !nnc || !ct) throw new Error("bad");

	if (vsn[0] === undefined) throw new Error("bad");
	if (lgn[0] === undefined) throw new Error("bad");
	if (aad[0] === undefined) throw new Error("bad");

	const encrypted = {
		version: vsn[0], logN: lgn[0], salt: slt, nonce: nnc,
		keySecurityByte: aad[0], ciphertext: ct };

	return encrypted;
}

type EncryptArguments = {
	password: Uint8Array, logN: number, keySecurityByte: number
}

async function
encrypt(secKey: Uint8Array,
	{ password: pswd, logN: lgn, keySecurityByte: ksb }: EncryptArguments)
{

	const salt = randomBytes(16);
	const nonce = randomBytes(24);

	/*
	const salt = new Uint8Array(16);
	const nonce = new Uint8Array(24);

	webcrypto.getRandomValues(salt);
	webcrypto.getRandomValues(nonce);
	*/

	const smkey = await scryptAsync(
		pswd, salt, { N: 2 ** lgn, r: 8, p: 1, dkLen: 32 } );

	const chacha = xchacha20poly1305(smkey, nonce, new Uint8Array([ksb]));

	return {
		version: 2,
		logN: lgn,
		salt: salt,
		nonce: nonce,
		keySecurityByte: ksb,
		ciphertext: chacha.encrypt(secKey) }

}

function
split(bs: Uint8Array, ns: number[]): Uint8Array[]
{
	if (ns.length === 0) { return []; }
	const [n, ...rest] = ns;
	return [bs.slice(0, n), ...split(bs.slice(n), rest)]; }

function
equalBytes(a: Uint8Array, b: Uint8Array)
{
	if (a.length !== b.length) return false;

	let d = 0;
	for (let i = 0; i < a.length; ++ i) {
		const ai = a[i];
		const bi = b[i];
		if (ai == undefined || bi == undefined) throw new Error("bad");
		d |= ai ^ bi;
	}

	return d === 0;
}
