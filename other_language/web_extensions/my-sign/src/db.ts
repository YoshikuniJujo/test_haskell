import type {
	ClientSet, Client, ClientSummary, ClientSummaryRaw, EditingClient,
	Account, PublicKeyOption, UUID, Profile, Permission, KeyWithName } from "./types.js";
import { fromUuid, noPermission, setPermissionSign, defaultClient } from "./types.js";
import { unit } from "./data/unit.js";
import { toHex, camelToSnake } from "./tools.js";

import { PermissionNew } from "./permission.js";

declare const __DEV__: boolean;

const DB_NAME = "my-sign";
const DB_VERSION = 22;

const SECRET_KEYS = "secret-keys";
const OLD_SET_CLIENTS = "setClients";
const TMP_SET_CLIENTS = "setClientsTmp";
const NEW_SET_CLIENTS = "set-clients";
const OLD_CLIENTS = "clients";
const NEW_CLIENTS = "clients";
const USE_CLIENT_SET = "use-client-set";
const CURRENT_SET = "current-set";

let dbPromise: Promise<IDBDatabase> | undefined;

function
open()
{
	if (dbPromise) return dbPromise;

	dbPromise = new Promise((rs, rj) => {
		const req = indexedDB.open(DB_NAME, DB_VERSION);

		req.onupgradeneeded = ev => {
			const db = req.result;
			const tx = req.transaction!;
			if (ev.oldVersion < 1) updatev0v1(db, tx);
			else if (ev.oldVersion < 2) updatev1v2(db, tx);
			else if (ev.oldVersion < 3) updatev2v3(db, tx);
			else if (ev.oldVersion < 4) updatev3v4(db, tx);
			else if (ev.oldVersion < 5) updatev4v5(db, tx);
			else if (ev.oldVersion < 6) updatev5v6(db, tx);
			else if (ev.oldVersion < 7) updatev6v7(db, tx);
			else if (ev.oldVersion < 8) updatev7v8(db, tx);
			else if (ev.oldVersion < 9) updatev8v9(db, tx);
			else if (ev.oldVersion < 10) updatev9v10(db, tx);
			else if (ev.oldVersion < 11) updatev10v11(db, tx);
			else if (ev.oldVersion < 12) updatev11v12(db, tx);
			else if (ev.oldVersion < 13) updatev12v13(db, tx);
			else if (ev.oldVersion < 14) updatev13v14(db, tx);
			else if (ev.oldVersion < 15) updatev14v15(db, tx);
			else if (ev.oldVersion < 16) updatev15v16(db, tx);
			else if (ev.oldVersion < 17) updatev16v17(db, tx);
			else if (ev.oldVersion < 18) updatev17v18(db, tx);
			else if (ev.oldVersion < 19) updatev18v19(db, tx);
			else if (ev.oldVersion < 20) updatev19v20(db, tx);
			else if (ev.oldVersion < 21) updatev20v21(db, tx);
			else if (ev.oldVersion < 22) updatev21v22(db, tx);

			const store = tx.objectStore("secret-keys");
			const req2 = store.openCursor();
			req2.onsuccess = () => {
				const cursor = req2.result;
				if (cursor == null) return;
				console.log("db.ts: SECRET KEYS: KEYS", Object.keys(cursor.value));
				// *** DANGEROUS!!! DELETE IT!!!
				console.log(cursor.value); };

			tx.oncomplete = () => {
				console.log("migration transaction complete");
				const names = Array.from(db.objectStoreNames);
				console.log("db.ts: ALL OBJECT STORES:", names);

				const tx2 = db.transaction(
					"account-name", "readonly" );
				const nmst = tx2.objectStore("account-name");
				const req3 = nmst.openCursor();
				req3.onsuccess = () => {
					const cursor2 = req3.result;
					if (cursor2 == null) return;

					console.log("db.ts: ACCOUNT NAME: KEYS",
						    cursor2.value,
						    Object.keys(cursor2.value));
					cursor2.continue();
				};
			}
		};
		req.onsuccess = () => rs(req.result);
		req.onerror = () => rj(req.error);
	});

	return dbPromise;
}

function
updatev0v1(db: IDBDatabase, tx: IDBTransaction)
{
	db.createObjectStore(SECRET_KEYS, { keyPath: "publicKey" });
	db.createObjectStore(OLD_CLIENTS, { keyPath: "uuid" });
	updatev1v2(db, tx);
}

function
updatev1v2(db: IDBDatabase, tx: IDBTransaction)
{
	db.createObjectStore(USE_CLIENT_SET);
	updatev2v3(db, tx);
}

function
updatev2v3(db: IDBDatabase, tx: IDBTransaction)
{
	const oldCls = tx.objectStore(OLD_CLIENTS);
	const newCls = db.createObjectStore(OLD_SET_CLIENTS, { keyPath: "uuid" });

	oldCls.getAll().onsuccess = ev => {
		const rs = (ev.target as IDBRequest).result;
		for (const r of rs) newCls.add(r);
		db.deleteObjectStore(OLD_CLIENTS);
		updatev3v4(db, tx); };
}

function
updatev3v4(db: IDBDatabase, tx: IDBTransaction)
{
	const setClients = tx.objectStore(OLD_SET_CLIENTS);
	const newSt = db.createObjectStore(NEW_CLIENTS, { keyPath: "uuid" });

	setClients.getAll().onsuccess = ev => {
		const rs = (ev.target as IDBRequest).result;
		for (const r of rs) {
			newSt.add({
				uuid: r.uuid, name: r.name,
				urlPattern: r.urlPattern }); }
		updatev4v5(db, tx); };
}

function
updatev4v5(db: IDBDatabase, tx: IDBTransaction)
{
	const setClients = tx.objectStore(OLD_SET_CLIENTS);
	setClients.getAll().onsuccess = ev => {
		const rs = (ev.target as IDBRequest).result;
		for (const r of rs) {
			delete r.name;
			delete r.urlPattern;
			setClients.put(r);
		}
		updatev5v6(db, tx);
	}
}

function
updatev5v6(db: IDBDatabase, tx: IDBTransaction)
{
	const oldStore = tx.objectStore(OLD_SET_CLIENTS);
	const newStore = db.createObjectStore(TMP_SET_CLIENTS, {
		keyPath: "uuid"
	});

	const req = oldStore.getAll();

	req.onsuccess = () => {
		for (const r of req.result) {
			console.log("db.ts: updatev5v6:", r);
			newStore.add(r);
		}
		db.deleteObjectStore(OLD_SET_CLIENTS);
		updatev6v7(db, tx);
	};

}

function
updatev6v7(db: IDBDatabase, tx: IDBTransaction)
{
	db.createObjectStore("sets", { keyPath: "uuid" });
	updatev7v8(db, tx);
}

function
updatev7v8(db: IDBDatabase, tx: IDBTransaction)
{
	db.createObjectStore(CURRENT_SET);
	updatev8v9(db, tx);
}

function
updatev8v9(db: IDBDatabase, tx: IDBTransaction)
{
	initializeSet(tx);
	updatev9v10(db, tx);
}

function
updatev9v10(db: IDBDatabase, tx: IDBTransaction)
{
	db.createObjectStore(NEW_SET_CLIENTS, {
		keyPath: ["setUuid", "clientUuid"]
	});
	updatev10v11(db, tx);
}

function
updatev10v11(db: IDBDatabase, tx: IDBTransaction)
{
	getAllSetClientsOldRaw(tx).onsuccess = ev => {
		const old = (ev.target as IDBRequest).result
		console.log("old set-clients:", old);

		const req = getCurrentSetRaw(tx);
		req.onsuccess = () => {
			const cs = req.result;
			console.log("db.ts: updatev10v11:", cs);
			if (cs === undefined) { tx.abort(); return; }
			const rs = (ev.target as IDBRequest).result;
			console.log("db.ts:", rs);
			for (const r of rs) {
				const sc = mkSetClientBefore(cs, r);
				console.log("migrating:", sc);
				putSetClientRaw(tx, sc);
			}
			updatev11v12(db, tx);
		};
	}
}

function
updatev11v12(db: IDBDatabase, tx: IDBTransaction)
{
	tx.objectStore(NEW_SET_CLIENTS).createIndex("setUuid", "setUuid");
	updatev12v13(db, tx);
}

function
updatev12v13(db: IDBDatabase, tx: IDBTransaction)
{
	db.deleteObjectStore(TMP_SET_CLIENTS);
	updatev13v14(db, tx);
}

function
updatev13v14(db: IDBDatabase, tx: IDBTransaction)
{
	console.log("updatev13v14");
	const req = tx.objectStore("set-clients").getAll();
	req.onsuccess = () => {
		for (const sc of req.result) {
			const clReq = tx.objectStore("clients").get(sc.clientUuid);
			clReq.onsuccess = () => {
				const cl = clReq.result;
				if (cl === undefined) return;

				console.log(cl, sc.priority);
				cl.priority = sc.priority;
				console.log("db.ts: UPDATE V13 V14:", cl);
				const putReq = tx.objectStore("clients").put(cl);
				putReq.onsuccess = () => {
					console.log("put success", cl.uuid, cl.priority);
				};
				putReq.onerror = () => {
					console.error("put error", putReq.error);
				};
			};
		}
		updatev14v15(db, tx);
	};
}

function
updatev14v15(db: IDBDatabase, tx: IDBTransaction)
{
	const req = tx.objectStore("set-clients").getAll();
	req.onsuccess = () => {
		for (const sc of req.result) {
			delete sc.priority;
			tx.objectStore("set-clients").put(sc); }
		updatev15v16(db, tx);
	};
}

function
updatev15v16(db: IDBDatabase, tx: IDBTransaction)
{
	console.log("db.ts: UPDATE V15 V16");
	db.createObjectStore("permissions", {
		keyPath: ["clientUuid", "publicKey"]
	});

	const clientsReq = tx.objectStore("clients").getAll();
	const accountsReq = tx.objectStore("secret-keys").getAll();
	let clients: ClientSummaryRaw[] = [];
	let accounts: Account[] = [];
	let doneClients = false;
	let doneAccounts = false;

	clientsReq.onsuccess = () => {
		clients = clientsReq.result;
		console.log("clients:", clients);
		doneClients = true;
		checkDone();
	};

	accountsReq.onsuccess = () => {
		accounts = accountsReq.result;
		console.log("accounts:", accounts);
		doneAccounts = true;
		checkDone();
	};

	function
	checkDone()
	{
		if (!doneClients || !doneAccounts) return;

		console.log("db.ts: UPDATE V15 V16: CHECK DONE:", clients, accounts);

		for (const client of clients) {
			for (const account of accounts) {
				const np: Permission =
					noPermission(client.uuid, account.publicKey);
				putPermissionRaw(tx, setPermissionSign(np));
			}
		}
		updatev16v17(db, tx);
	}
}

function
updatev16v17(db: IDBDatabase, tx: IDBTransaction)
{
	tx.objectStore("permissions").createIndex("clientUuid", "clientUuid");
	updatev17v18(db, tx);
}

function
updatev17v18(db: IDBDatabase, tx: IDBTransaction)
{
	tx.objectStore("set-clients").createIndex("clientUuid", "clientUuid");
	updatev18v19(db, tx);
}

function
updatev18v19(db: IDBDatabase, tx: IDBTransaction)
{
	tx.objectStore("set-clients").createIndex("publicKey", "publicKey");
	tx.objectStore("permissions").createIndex("publicKey", "publicKey");
	updatev19v20(db, tx);
}

function
updatev19v20(db: IDBDatabase, tx: IDBTransaction)
{
	tx.objectStore("sets").createIndex("name", "name", { unique: true });
	updatev20v21(db, tx);
}

function
updatev20v21(db: IDBDatabase, tx: IDBTransaction)
{
	const scst = tx.objectStore("secret-keys");
	const nmst =
		db.createObjectStore("account-name", { keyPath: "publicKey" });
	scst.openCursor().onsuccess = ev => {
		const cursor = (ev.target as IDBRequest).result as
			IDBCursorWithValue | null;
		if (cursor == null) {
			updatev21v22(db, tx);
			return;
		}

		const { publicKey, name } = cursor.value;
		nmst.put( { publicKey, name });
		cursor.continue();
	};
}

function
updatev21v22(db: IDBDatabase, tx: IDBTransaction)
{
	const skst = tx.objectStore("secret-keys");
	const req = skst.openCursor();

	req.onsuccess = () => {
		const cursor = req.result;
		if (cursor === null) return;

		const { name, ...rest } = cursor.value;
		cursor.update(rest);

		cursor.continue();
	};
}

export async function
putPermission(p: Permission): Promise<void>
{
	const db = await open();
	return new Promise((rs, rj) => {
		const tx = db.transaction("permissions", "readwrite");
		putPermissionRaw(tx, p);
		tx.oncomplete = () => rs();
		tx.onabort = () => rj(
			tx.error ?? new Error("Transaction aborted"));
		tx.onerror = () => rj(
			tx.error ?? new Error("Transaction failed"));
	});
}

function
putPermissionRaw(tx: IDBTransaction, p: Permission): Promise<void>
{
	return new Promise((rs, rj) => {
		const store = tx.objectStore("permissions");
		const req = store.put(p);
		req.onsuccess = () => rs();
		req.onerror = () => rj(req.error);
	});
}

export async function
getAllPermissions(): Promise<Permission[]>
{
	const db = await open();
	const tx = db.transaction("permissions", "readonly");
	return getAllPermissionsRaw(tx);
}

function
getAllPermissionsRaw(tx: IDBTransaction): Promise<Permission[]>
{
	return new Promise((rs, rj) => {
		const store = tx.objectStore("permissions");
		const req = store.getAll();
		req.onsuccess = () => rs(req.result);
		req.onerror = () => rj(req.error);
	});
}

export async function
getPermission(cu: string, pk: Uint8Array): Promise<Permission | undefined>
{
	const db = await open();
	const tx = db.transaction("permissions", "readonly");
	return getPermissionRaw(tx, cu, pk);
}

export async function
getPermissionsByClientUuid(clientUuid: string): Promise<Permission[]>
{
	const db = await open();
	return new Promise((rs, rj) => {
		const tx = db.transaction("permissions", "readonly");
		const store = tx.objectStore("permissions");
		const req = store.index("clientUuid").getAll(clientUuid);
		req.onsuccess = () => rs(req.result);
		req.onerror = () => rj(req.error);
	});
}

export async function
getPermissionsByClientUuid2(clientUuid: string): Promise<Permission[]>
{
	const accs: Account[]  = await getAccounts();
	const pks: Uint8Array[]  = accs.map(acc => { return acc.publicKey; });

	return Promise.all(pks.map(async pk => {
		const permission =
			await getPermission(clientUuid, pk);
		return permission ?? noPermission(clientUuid, pk);
	}));
}

export async function
getPermissionsByClientUuid3(clientUuid: string): Promise<PermissionNew[]>
// getPermissionsByClientUuid3(clientUuid: string): Promise<Permission[]>
{
	const accs: Account[]  = await getAccounts();

	return Promise.all(accs.map(async acc => {
		const pk = acc.publicKey;
		const permission =
			await getPermission(clientUuid, pk);
		return new PermissionNew(permission ?? noPermission(clientUuid, pk), acc);
//		return permission ?? noPermission(clientUuid, pk);
	}));
}

function
getPermissionRaw(tx: IDBTransaction, cu: string, pk: Uint8Array):
	Promise<Permission | undefined>
{
	return new Promise((rs, rj) => {
		const store = tx.objectStore("permissions");
		const req = store.get([cu, pk] as IDBValidKey);
		req.onsuccess = () => rs(req.result);
		req.onerror = () => rj(req.error);
	});
}

export class KeyAlreadyExistsError extends Error
{
	constructor(message = "Key already exists.")
	{
		super(message);
		this.name = "KeyAlreadyExistsError";
	}
}

export async function
addKeyPair(key: Account): Promise<void>
{
	try {
		await addKeyPair0(key);
	}
	catch (e) {
		console.log("db.ts: ADD KEY PAIR: ERROR:", e);
		if (	e instanceof DOMException &&
			e.name === "ConstraintError" ) {
			throw new KeyAlreadyExistsError();
		}
		throw e;
	}	
}

export async function
addKeyPair0(key: Account)
{
	console.log("db.ts: addKeyPiar: BEGIN");

	const db = await open();

	return new Promise((rs, rj) => {
		const tx = db.transaction([SECRET_KEYS, "account-name"], "readwrite");
		const store = tx.objectStore(SECRET_KEYS);
		const stnm = tx.objectStore("account-name");
		const { name, ...key2 } = key;
		const req = store.add(key2);
		const reqnm = stnm.add({ publicKey: key.publicKey, name: key.name });
		tx.oncomplete = rs;
		tx.onerror = () => rj(req.error);
		tx.onabort = () => rj(req.error);
	});
}

export async function
getPublicKeys(): Promise<Uint8Array[]>
{
	const db = await open();

	return new Promise((rs, rj) => {
		const tx = db.transaction(SECRET_KEYS, "readonly");
		const store = tx.objectStore(SECRET_KEYS);
		const req = store.getAllKeys();

		req.onsuccess = () => rs(req.result as Uint8Array[]);
		req.onerror = () => rj(req.error);
	});
}

export async function
putClient(client: Client)
{
	const db = await open();

	return new Promise((rs, rj) => {
		const tx = db.transaction(
			[CURRENT_SET, NEW_SET_CLIENTS, NEW_CLIENTS], "readwrite");
		const { name, urlPattern, priority, ...setClient } = client;
		const req = getCurrentSetRaw(tx);
		
		req.onsuccess = () => {
			if (req.result === undefined) { tx.abort(); return; }
			tx.objectStore(NEW_SET_CLIENTS)
				.put(mkSetClient(req.result, setClient));
			tx.objectStore(NEW_CLIENTS).put({
				uuid: client.uuid,
				name: client.name,
				urlPattern: client.urlPattern,
				priority: client.priority }); }

		tx.oncomplete = rs;
		tx.onerror = () => rj(tx.error);
	});
}

export async function
putProfile(p: Profile)
{
	const db = await open();
	return new Promise((rs, rj) => {
		const tx = db.transaction(
			[CURRENT_SET, NEW_SET_CLIENTS], "readwrite");
		const req = getCurrentSetRaw(tx);
		req.onsuccess = () => {
			if (req.result === undefined) { tx.abort(); return; }
			tx.objectStore(NEW_SET_CLIENTS)
				.put(mkSetClient(req.result, p)); }
		tx.oncomplete = rs;
		tx.onerror = () => rj(tx.error); });
}

export async function
deleteClient(uuid: UUID)
{
	const db = await open();

	return new Promise((rs, rj) => {
		const tx = db.transaction(
			[CURRENT_SET, NEW_SET_CLIENTS, NEW_CLIENTS, "permissions"], "readwrite" );
		const req = getCurrentSetRaw(tx);
		const reqsc = tx.objectStore(NEW_SET_CLIENTS)
			.index("clientUuid").openCursor(fromUuid(uuid));
		const reqpmss = tx.objectStore("permissions")
			.index("clientUuid").openCursor(fromUuid(uuid));

		req.onsuccess = () => {
			const cs = req.result;
			if (cs === undefined) { tx.abort(); return; }
			tx.objectStore(NEW_CLIENTS).delete(fromUuid(uuid)); }

		reqsc.onsuccess = () => {
			const cursor = reqsc.result;
			if (cursor) cursor.delete(); }

		reqpmss.onsuccess = () => {
			const cursor = reqpmss.result;
			if (cursor) cursor.delete(); }

		tx.oncomplete = rs;
		tx.onerror = () => rj(tx.error);
	});
}

export async function
getPublicKeysWithNames(): Promise<KeyWithName[]>
{
	const db = await open();

	return new Promise((rs, rj) => {
		const tx = db.transaction("account-name", "readonly");
		const store = tx.objectStore("account-name");
		const req = store.getAll();

		req.onsuccess = () => rs(req.result.map(key => ({
			publicKey: key.publicKey,
			name: key.name,
			logoutDisabled: true
		})));
		req.onerror = () => rj(req.error);
	});
}

/*
export async function
getPublicKeyOptions(cluuid: UUID): Promise<PublicKeyOption[]>
{
	const db = await open();

	return new Promise((rs, rj) => {
		const tx = db.transaction(SECRET_KEYS, "readonly");
		const store = tx.objectStore(SECRET_KEYS);
		const req = store.getAll();

		req.onsuccess = () => {
			const rslt = req.result;
			const srslt = [...rslt].sort(
				(a, b) => a.name.localeCompare(b.name)
			);
			rs(srslt.map(k => ({
				type: "PublicKeyOption",
				publicKey: toHex(k.publicKey),
				name: k.name })));
		}
		req.onerror = () => rj(req.error);
	});
}
*/

export async function
getPublicKeyOptions2(cluuid: UUID): Promise<PublicKeyOption[]>
{
	const db = await open();
	const tx = db.transaction(["permissions", "secret-keys"], "readonly");
	const store = tx.objectStore("permissions");
	const skstore = tx.objectStore("secret-keys");

	return new Promise((rs, rj) => {
		const result: PublicKeyOption[] = [];
		const req = store.index("clientUuid").openCursor(fromUuid(cluuid));
		req.onsuccess = () => {
			const cursor = req.result;
			if (!cursor) { rs(result); return; }

			const skreq = skstore.get(cursor.value.publicKey);

			skreq.onsuccess = () => {
				console.log("db.ts: getPublicKeyOptions2: getPublicKey =", cursor.value.getPublicKey);
				console.log("db.ts: getPublicKeyOptions2: name =", skreq.result.name);
				if (cursor.value.getPublicKey) {
					result.push({
						type: "PublicKeyOption",
						publicKey: toHex(cursor.value.publicKey),
						name: skreq.result.name
					});
				}
				cursor.continue();
			}
		};
	});
}

export async function
getClients(): Promise<Client[]>
{
	const db = await open();
	return new Promise((rs, rj) => {
		const tx = db.transaction(
			[CURRENT_SET, NEW_SET_CLIENTS, NEW_CLIENTS], "readonly");
		const req0 = getCurrentSetRaw(tx);
		const rslts: Client[] = [];

		req0.onsuccess = () => {
			const cs = req0.result
			console.log("db.ts: cs:", cs);
			if (cs == undefined) { tx.abort(); return; }
			const req = getAllSetClientsBySetUuidRaw(tx, cs);
			req.onsuccess = () => {
				const scs = req.result;
				console.log("db.ts: scs:", scs);
				for (const sc of scs) {
					const req2 = tx.objectStore(NEW_CLIENTS).get(sc.clientUuid);
					req2.onsuccess = () => {
						const c = req2.result;
						console.log("db.ts: req2.result:", c);
						if (c == undefined) { tx.abort(); return; }
						rslts.push({
							uuid: c.uuid,
							name: c.name,
							urlPattern: c.urlPattern,
							priority: c.priority,
							publicKey: sc.publicKey,
							openSettingsByClick: sc.openSettingsByClick,
							backgroundColor: sc.backgroundColor,
							backgroundOpacity: sc.backgroundOpacity,
							positionX: sc.positionX,
							positionY: sc.positionY,
							displayAccount: sc.displayAccount
						});
					};
					req2.onerror = () => rj(req2.error);
				}
			};
			req.onerror = () => rj(req.error);
		};
		tx.oncomplete = () => {
			console.log("db.ts: getClients:", rslts);
			rs(rslts); }
		tx.onabort = () => rj(
			tx.error ?? new Error("Transaction aborted"));
		tx.onerror = () => rj(
			tx.error ?? new Error("Transaction failed"));
		req0.onerror = () => rj(req0.error);
	});
}

export async function
getAllClients(): Promise<ClientSummaryRaw[]>
{
	const db = await open();
	return new Promise((rs, rj) => {
		const tx = db.transaction([NEW_CLIENTS], "readonly");
		const req = tx.objectStore(NEW_CLIENTS).getAll();
		tx.oncomplete = () => {
			console.log("db.ts: getAllClients:", req.result);
			rs(req.result); }
		tx.onerror = () => rj(tx.error); });
}

export async function
getClientSummaryRaw(uuid: UUID): Promise<ClientSummaryRaw>
{
	const db = await open();
	return new Promise((rs, rj) => {
		const tx = db.transaction(NEW_CLIENTS, "readonly");
		const req = tx.objectStore(NEW_CLIENTS).get(fromUuid(uuid));
		req.onsuccess = () => {
			rs(req.result);
		}
		req.onerror = () => rj(req.error);
	});
}

export async function
getClientSummaries(): Promise<ClientSummary[]>
{
	const db = await open();

	return new Promise((rs, rj) => {
		const tx = db.transaction(NEW_CLIENTS, "readonly");
		const req = tx.objectStore(NEW_CLIENTS).getAll();

		req.onsuccess = () => {
			const rslts : Client[] = req.result;
			console.log(rslts);
			const srslts = [...rslts].sort(
				(a, b) => a.name?.localeCompare(b.name)
			);
			rs(srslts.map(r => {
				return {
					type: "ClientSummary",
					uuid: { type: "UUID", value: r.uuid },
					name: r.name, urlPattern: r.urlPattern } })) };
		req.onerror = () => rj(req.error);
	});
}

export async function
getClientSummary(uuid: string): Promise<ClientSummary>
{
	const db = await open();

	return new Promise((rs, rj) => {
		const tx = db.transaction(NEW_CLIENTS, "readonly");
		const req = tx.objectStore(NEW_CLIENTS).get(uuid);
		req.onsuccess = () => { rs(req.result); };
		req.onerror = () => rj(req.error);
	});
}

export async function
putClientNoProfile(clnt: ClientSummaryRaw)
{
	const db = await open();
	return new Promise((rs, rj) => {
		const tx = db.transaction([NEW_CLIENTS], "readwrite");
		tx.objectStore(NEW_CLIENTS).put(clnt);
		tx.oncomplete = rs;
		tx.onerror = () => rj(tx.error); });
}

export async function
getClient(uuid: string): Promise<EditingClient>
{
	const db = await open()

	return new Promise((rs, rj) => {
		const tx = db.transaction(
			[CURRENT_SET, NEW_SET_CLIENTS, NEW_CLIENTS], "readonly");
		const req0 = getCurrentSetRaw(tx);
		const req2 = tx.objectStore(NEW_CLIENTS).get(uuid);
		let r: Client | undefined;
		let r2: ClientSummaryRaw | undefined;
		let done1 = false;
		let done2 = false;

		req0.onsuccess = () => {
			const cs = req0.result;
			if (cs === undefined) { tx.abort(); return; }
			const req = tx.objectStore(NEW_SET_CLIENTS).get([cs, uuid]);
			req.onsuccess = () => {
				r = req.result;
				done1 = true;
				finish();
			}
		}

		req2.onsuccess = () => {
			r2 = req2.result;
			console.log("db.ts: REQ 2: RESULT:", r2);
			done2 = true;
			finish();
		}

		function finish() {
			if (!done1 || !done2) return;
//			if (r === undefined || r2 === undefined) {
			if (r2 === undefined) {
				rj(new Error(`no such client: ${uuid}, ${r}, ${r2}`));
				return;
			}
			if (r === undefined)
				rs(defaultClient(r2.uuid, r2.name, r2.urlPattern, r2.priority));
			else	rs({
					uuid: r2.uuid,
					name: r2.name,
					urlPattern: r2.urlPattern,
					priority: r2.priority,
					publicKey: r.publicKey,
					openSettingsByClick:
						r.openSettingsByClick,
					backgroundColor: r.backgroundColor,
					backgroundOpacity:
						r.backgroundOpacity,
					positionX: r.positionX,
					positionY: r.positionY,
					displayAccount: r.displayAccount
				});
		}
		req0.onerror = () => rj(req0.error);
		req2.onerror = () => rj(req2.error);
		tx.onabort = () => rj(
			tx.error ?? new Error("Transaction aborted"));
		tx.onerror = () => rj(
			tx.error ?? new Error("Transaction failed"));
	});
}

export async function
getAccount(pk: Uint8Array): Promise<Account>
{
	const db = await open();

	return new Promise((rs, rj) => {
		const tx = db.transaction(
			[SECRET_KEYS, "account-name"], "readonly" );
		const store = tx.objectStore(SECRET_KEYS);
		const stnm = tx.objectStore("account-name");
		const req = store.get(pk as IDBValidKey);
		const reqnm = stnm.get(pk as IDBValidKey);
		tx.oncomplete = () => {
			const sk = req.result;
			rs({
				publicKey: sk.publicKey,
				logN: sk.logN,
				name: reqnm.result.name,
				salt: sk.salt,
				nonce: sk.nonce,
				keySecurityByte: sk.keySecurityByte,
				ciphertext: sk.ciphertext,
				saltForCheckPassword: sk.saltForCheckPassword,
				hashForCheckPassword: sk.hashForCheckPassword
			});
		};
		req.onerror = () => rj(req.error);
	});
}

export async function
getAccountName(pk: Uint8Array): Promise<string>
{
	const db = await open();
	return new Promise((rs, rj) => {
		const tx = db.transaction("account-name", "readonly");
		const store = tx.objectStore("account-name");
		const req = store.get(pk as IDBValidKey);
		tx.oncomplete = () => {
			const anm = req.result;
			rs(anm.name);
		};
		req.onerror = () => rj(req.error);
	});
}

export async function
deleteAccount(pk: Uint8Array): Promise<void>
{
	const db = await open();
	const tx = db.transaction(
		[SECRET_KEYS, "permissions", "set-clients", "account-name"], "readwrite" );
	const store = tx.objectStore(SECRET_KEYS);
	const pm = tx.objectStore("permissions");
	const sc = tx.objectStore("set-clients");
	const an = tx.objectStore("account-name");

	store.delete(pk as IDBValidKey);
	an.delete(pk as IDBValidKey);

	const pmIndex = pm.index("publicKey");
	const pmReq = pmIndex.openCursor(IDBKeyRange.only(pk));
	pmReq.onsuccess = () => {
		const cursor = pmReq.result;
		if (cursor === null) return;
		cursor.delete();
		cursor.continue(); };

	const scIndex = sc.index("publicKey");
	const scReq = scIndex.openCursor(IDBKeyRange.only(pk));
	scReq.onsuccess = () => {
		const cursor = scReq.result;
		if (cursor === null) return;
		cursor.delete();
		cursor.continue(); };

	await new Promise<void>((rs, rj) => {
		tx.oncomplete = () => rs();
		tx.onerror = () => rj(tx.error);
		tx.onabort = () => rj(tx.error);
	});
}

export async function
getExportedAt(pk: Uint8Array): Promise<Date | undefined>
{
	const db = await open();
	const tx = db.transaction(["account-name"], "readonly");
	const store = tx.objectStore("account-name");
	const req = store.get(pk as IDBValidKey);
	return new Promise<Date | undefined>((rs, rj) => {
		req.onsuccess = () => {
			const record = req.result;
			rs(record?.exportedAt); };
		tx.onerror = () => rj(tx.error);
		tx.onabort = () => rj(tx.error);
	});
}

export async function
setExportedAt(pk: Uint8Array): Promise<void>
{
	const db = await open();
	const tx = db.transaction("account-name", "readwrite");
	const store = tx.objectStore("account-name");

	const req = store.get(pk as IDBValidKey);

	req.onsuccess = () => {
		const record = req.result;
		if (record !== undefined) {
			record.exportedAt = new Date();
			store.put(record);
		}
	};

	await new Promise<void>((rs, rj) => {
		tx.oncomplete = () => rs();
		tx.onerror = () => rj(tx.error);
		tx.onabort = () => rj(tx.error);
	});
}

export async function
getAccounts(): Promise<Account[]>
{
	const db = await open();
	return new Promise((rs, rj) => {
		const tx = db.transaction([SECRET_KEYS, "account-name"], "readonly");
		const store = tx.objectStore(SECRET_KEYS);
		const stnm = tx.objectStore("account-name");
		const req = store.getAll();
		const reqnm = stnm.getAll();
//		req.onsuccess = () => rs(req.result);
		req.onerror = () => rj(req.error);
		tx.oncomplete = () => {
			const rslts = [];
			const sks = req.result;
			const ans = reqnm.result;
			for (const sk of sks) {
				const an = ans.find(
					s => equalBytes(s.publicKey, sk.publicKey));
				if (an == null) {
					console.log("secret-key not found", sk);
					continue;
				}

				console.log({ ...sk, ...an });
				rslts.push({ ...sk, ...an });
			}
			rs(rslts);
		};
	});
}

function
equalBytes(a: Uint8Array, b:Uint8Array): boolean
{
	if (a.length !== b.length) return false;
	for (let i = 0; i < a.length; i++)
		if (a [i] !== b[i]) return false;
	return true;
}

export async function
getUseClientSet(): Promise<boolean>
{
	const db = await open();

	return new Promise((rs, rj) => {
		const tx = db.transaction(USE_CLIENT_SET, "readonly");
		const store = tx.objectStore(USE_CLIENT_SET);
		const req = store.get(unit);
		req.onsuccess = () => rs(req.result);
		req.onerror = () => rj(req.error);
	});
}

export async function
putUseClientSet(b: boolean)
{
	const db = await open();

	return new Promise((rs, rj) => {
		const tx = db.transaction(USE_CLIENT_SET, "readwrite");
		tx.objectStore(USE_CLIENT_SET).put(b, unit);
		tx.oncomplete = rs;
		tx.onerror = () => rj(tx.error);
	});
}

export async function
resetDatabase()
{
	if (!__DEV__) throw new Error("Development build only");

	const db = await open();
	db.close();
	dbPromise = undefined

	await new Promise<void>((rs, rj) => {

		const request = indexedDB.deleteDatabase("my-sign");
		console.log("db.ts: resetDatabase run");

		request.onsuccess = () => {
			console.log("Database deleted");
			rs();
		};

		request.onerror = () => {
			console.error("Database deletion failed", request.error);
			rj(request.error);
		};

		request.onblocked = () => {
			console.warn("Database deletion is blocked");
		};

	});
}

export async function
getSet(uuid: string)
{
	const db = await open();

	return new Promise((rs, rj) => {
		const tx = db.transaction("sets", "readonly");
		const req = tx.objectStore("sets").get(uuid);
		tx.oncomplete = () => rs(req.result);
		tx.onerror = () => rj(tx.error); });
}

export async function
getSetList(): Promise<ClientSet[]>
{
	const db = await open();
	return new Promise((rs, rj) => {
		const tx = db.transaction("sets", "readonly");
		const req = tx.objectStore("sets").getAll();
		tx.oncomplete = () => rs(req.result);
		tx.onerror = () => rj(tx.error); });
}

export type PutSetResult =
	| { type: "success", name: string }
	| { type: "error", message: string }

export async function
putSet(set: ClientSet): Promise<PutSetResult>
{
	const db = await open();

	const name = set.name.replace(/\s/gu, "").normalize("NFC");

	if (!/[\p{L}\p{Emoji}]/u.test(name)) {
		return {
			type: "error",
			message: "The name must contain at least one letter or emoji."
		};
	}

	return new Promise((rs, rj) => {
		const tx = db.transaction("sets", "readwrite");

		const req0 = tx.objectStore("sets").index("name").get(name);
		req0.onsuccess = () => {
			const found = req0.result !== undefined;

			if (found) {
				rs({
					type: "error",
					message: "A set with the same name already exists."
				});
			}
			else {
				const req = putSetRaw(tx, { uuid: set.uuid, name: name });
				req.onerror = () =>rj(req.error);
			}

		}
		tx.oncomplete = () => rs( {
			type: "success",
			name: name } );
		tx.onerror = () => rj(tx.error); });
}

export async function
getCurrentSet(): Promise<string>
{
	const db = await open();

	return new Promise((rs, rj) => {
		const tx = db.transaction("current-set", "readonly");
		const req = tx.objectStore("current-set").get(unit);
		tx.oncomplete = () => {
			if (req.result === undefined)
				rj(new Error("No current set"));
			else	rs(req.result)
			};
		tx.onerror = () => rj(tx.error); });
}

function
getCurrentSetRaw(tx: IDBTransaction): IDBRequest<string | undefined>
{
	return tx.objectStore("current-set").get(unit);
}

export async function
putCurrentSet(uuid: string)
{
	const db = await open();

	return new Promise((rs, rj) => {
		const tx = db.transaction("current-set", "readwrite");
		putCurrentSetRaw(tx, uuid);
		tx.oncomplete = rs;
		tx.onerror = () => rj(tx.error); });
}

function
initializeSet(tx: IDBTransaction)
{
	const uuid = crypto.randomUUID();
	putSetRaw(tx, { uuid: uuid, name: "default" });
	putCurrentSetRaw(tx, uuid);
}

function
putSetRaw(tx: IDBTransaction, set: ClientSet)
{
	return tx.objectStore("sets").put(set);
}

function
putCurrentSetRaw(tx: IDBTransaction, uuid: string)
{
	tx.objectStore("current-set").put(uuid, unit);
}

type SetClientBefore = {
	setUuid: string,
	clientUuid: string,
	publicKey: Uint8Array,
	priority: number,
	openSettingsByClick: boolean,
	backgroundColor: string, backgroundOpacity: number,
	positionX: number, positionY: number,
	displayAccount: boolean }

type SetClient = {
	setUuid: string,
	clientUuid: string,
	publicKey: Uint8Array,
	openSettingsByClick: boolean,
	backgroundColor: string, backgroundOpacity: number,
	positionX: number, positionY: number,
	displayAccount: boolean }

type SetClientOldBefore = {
	uuid: string,
	publicKey: Uint8Array,
	priority: number,
	openSettingsByClick: boolean,
	backgroundColor: string, backgroundOpacity: number,
	positionX: number, positionY: number,
	displayAccount: boolean }

type SetClientOld = {
	uuid: string,
	publicKey: Uint8Array,
	openSettingsByClick: boolean,
	backgroundColor: string, backgroundOpacity: number,
	positionX: number, positionY: number,
	displayAccount: boolean }

function
mkSetClientBefore(setUuid: string, old: SetClientOldBefore): SetClientBefore
{
	return {
		setUuid: setUuid,
		clientUuid: old.uuid,
		publicKey: old.publicKey,
		priority: old.priority,
		openSettingsByClick: old.openSettingsByClick,
		backgroundColor: old.backgroundColor,
		backgroundOpacity: old.backgroundOpacity,
		positionX: old.positionX, positionY: old.positionY,
		displayAccount: old.displayAccount };
}

function
mkSetClient(setUuid: string, old: SetClientOld): SetClient
{
	return {
		setUuid: setUuid,
		clientUuid: old.uuid,
		publicKey: old.publicKey,
		openSettingsByClick: old.openSettingsByClick,
		backgroundColor: old.backgroundColor,
		backgroundOpacity: old.backgroundOpacity,
		positionX: old.positionX, positionY: old.positionY,
		displayAccount: old.displayAccount };
}

export async function
putSetClient(setClient: SetClient)
{
	const db = await open();
	return new Promise((rs, rj) => {
		const tx = db.transaction(NEW_SET_CLIENTS, "readwrite");
		putSetClientRaw(tx, setClient);
		tx.oncomplete = rs;
		tx.onerror = () => rj(tx.error); });
}

function
putSetClientRaw(tx: IDBTransaction, setClient: SetClient)
{
	tx.objectStore(NEW_SET_CLIENTS).put(setClient);
}

function
getAllSetClientsOldRaw(tx: IDBTransaction): IDBRequest<SetClientOld[]>
{
	return tx.objectStore(TMP_SET_CLIENTS).getAll();
}

function
getAllSetClientsBySetUuidRaw(
	tx: IDBTransaction,
	setUuid: string ): IDBRequest<SetClient[]>
{
	return tx.objectStore(NEW_SET_CLIENTS)
		.index("setUuid").getAll(IDBKeyRange.only(setUuid));
}

export async function
renameAccount(
	publicKey: Uint8Array,
	newName: string
)
{
	const db = await open();
	return new Promise((rs, rj) => {
		const tx = db.transaction("account-name", "readwrite");
		tx.oncomplete = rs;
		tx.onerror = () => rj(tx.error);
		const store = tx.objectStore("account-name");
		const req1 = store.get(publicKey as IDBValidKey);
		req1.onsuccess = () => {
			const r = req1.result;
			if (!r) {
				tx.abort();
				return; }
			r.name = newName;
			const req2 = store.put(r); } });
}
