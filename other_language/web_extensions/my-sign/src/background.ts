import { InputTabs } from "./inputTabs.js";
import { EncryptedSecretKey, encodeSecretKey } from "./crypto/encryptedSec.js";
import * as DB from "./db.js";
import * as Log from "./log.js";

import * as Bech32 from "./codec/bech32.js";

import { addToArrayMap, forEachValues } from "./mapArray.js";

import type {
	Client, ClientSummary, ClientSummaryRaw, ClientResult, OptionsTabTag,
	UUID, Err, AccountSettingsRadio, KeyWithName } from "./types.js";

import { isUrl, findKey, camelToSnake } from "./tools.js";
import {
	optionsTabTag, uuid, fromUuid, isError, error, success,
	ClientSuccess, InvalidUrlPattern, UrlPatternMismatch, isClientError,
	EditClientMode, EditPermissionMode, EditProfileMode, orErr, err
} from "./types.js";
import { OptionsState } from "./optionsState.js";
import { selectOrToString } from "./optionsObject.js";

import { Mutex } from "./mutex.js";

import type { OptionsObject } from "./optionsObject.js";

import * as SymmetricKeyCache from "./symmetricKeyCache.js";

type Event = {
	created_at: number,
	kind: number,
	tags: string[][],
	content: string
}

console.log("background.js");
Log.write("BACKGROUND BEGIN");

const contentTabsMutex = new Mutex;
const contentTabs = new Set<number>();

const itbs = new InputTabs("input");
const otbs = new InputTabs("options");
const stbs = new InputTabs("ncryptsec");

const optionsStates: Map<string, OptionsState> = new Map();

const clientUrls: Map<string, Set<{ url: string, tabId: number}>> = new Map();

const ncryptsecs: Map<string, Uint8Array> = new Map();

const initializeReady = (async () => {

	const cst = await DB.getCurrentSet();
	console.log("background.ts: CURRENT SET:", cst);
	if (cst === undefined) throw new Error("background.ts: no current set");
	console.log("background.ts: CURRENT SET:", await DB.getSet(cst));

	console.log("background.ts: ALL PERMISSIONS:", await DB.getAllPermissions());

	const ots = [...(await otbs.keyInputTabs())]
		.filter(([key]) => key !== "browser")
		.map(([, value]) => value);
	Log.write(`Options tabs: ${ots}`);

	Log.write(`Options Tabs:, ${await otbs.keys()}`);

	for (const k of await otbs.keys()) {
		const os = new OptionsState(optionsTabTag(k));
		await os.restore();
		await optionsStates.set(k, os);
	};
	Log.write(`BACKGROUND: optionsStates: ${optionsStates}`);

})();

browser.runtime.onMessage.addListener( (m, s) => {
	if (typeof m.class === "undefined") return globalMethod(m, s);
//	else if (typeof m.instance === "undefined")
//		throw Error("It need a instance if a class is defined.");
	else switch (m.class) {
		case "Options":
			console.log("background.ts: Options:", m);
			return optionsMethod(m, s);
		default:
			console.log("no such class: ", m, s);
	}
});

type OptionsMethod =
	| { class: "Options"; method: "documentInput"; }
	| { class: "Options"; method: "optionsObject" }
	| { class: "Options"; method: "optionsBegin" }
	| { class: "Options"; method: "openClientDetail"; value: UUID }
	| { class: "Options"; method: "newClient" }
	| { class: "Options"; method: "clientNameInput"; value: string }
	| { class: "Options"; method: "clientUrlPatternInput"; value: string }
	| { class: "Options"; method: "usePriorityChanged"; checked: boolean }
	| { class: "Options"; method: "priorityInput"; value: number }
	| { class: "Options"; method: "displayAccountChanged"; checked: boolean }
	| { class: "Options"; method: "horizontalPositionInput"; value: number }
	| { class: "Options"; method: "verticalPositionInput"; value: number }
	| { class: "Options"; method: "backgroundColorInput"; value: string }
	| { class: "Options"; method: "opacityInput"; value: number }
	| { class: "Options"; method: "openSettingsByClickChanged"; checked: boolean }
	| { class: "Options"; method: "currentKeyInput"; value: string }
	| { class: "Options"; method: "clientOk"; kind: "apply" | "ok"; }
	| { class: "Options"; method: "deleteClient"; }
	| { class: "Options"; method: "deleteClientConfirmed"; }
	| { class: "Options"; method: "checkUrlPattern"; }
	| { class: "Options"; method: "applyClient"; boolean: boolean }
	| { class: "Options"; method: "isClientMatched"; }
	| { class: "Options"; method: "clientSubmited"; }
	| { class: "Options"; method: "clientListMode"; }
	| { class: "Options"; method: "profileSettingsMode"; }
	| { class: "Options"; method: "permissionSettingsNext"; }
	| { class: "Options"; method: "revert";  value: UUID; }
	| { class: "Options"; method: "accountNameInput"; value: string; }
	| { class: "Options"; method: "currentKeyOptions"; }
	| { class: "Options"; method: "useClientSetChanged"; checked: boolean; }
	| { class: "Options"; method: "selectSetMode"; }
	| { class: "Options"; method: "select"; }
	| { class: "Options"; method: "select-and-edit"; }
	| { class: "Options"; method: "rename-set"; }
	| { class: "Options"; method: "selectSet"; value: string; }
	| { class: "Options"; method: "newSet"; }
	| { class: "Options"; method: "newSetNameInput"; value: string; }
	| { class: "Options"; method: "renameSetNameInput"; value: string; }
	| { class: "Options"; method: "loadCommonState"; }
	| { class: "Options"; method: "editModeChanged", value: string; }
	| { class: "Options"; method: "permissionChanged",
		publicKey: Uint8Array, value: "none" | "publicKey" | "sign" }
	| { class: "Options"; method: "deleteClientCancel"; }
	| { class: "Options"; method: "clientSettingsRevert"; }
	| { class: "Options"; method: "generateFormMode"; }
	| { class: "Options"; method: "accountListMode"; }
	| { class: "Options"; method: "accountClicked",
		name: string, publicKey: Uint8Array }
	| { class: "Options"; method: "accountSettingsRadio",
		value: AccountSettingsRadio }
	| { class: "Options"; method: "accountRenameNameInput", value: string }
	| { class: "Options"; method: "accountRenameOk" }
	| { class: "Options"; method: "accountExportCancelClicked"; }
	| { class: "Options"; method: "accountExportOkClicked"; }
	| { class: "Options"; method: "importButtonClicked"; }
	| { class: "Options"; method: "accountNameImportInput"; value: string }
	| { class: "Options"; method: "showSecretKeyChanged"; boolean: boolean }
	| { class: "Options"; method: "deleteCancelClicked"; }
	| { class: "Options"; method: "deleteOkClicked"; }
	| { class: "Options"; method: "importPasswordOkClicked"; }
	| { class: "Options"; method: "logClear"; }
	| { class: "Options"; method: "showLogsChanged"; boolean: boolean; }
	| { class: "Options"; method: "importPasswordNsecShowChanged";
		boolean: boolean; }
	| { class: "Options"; method: "importPasswordShowChanged";
		boolean: boolean; }
	| { class: "Options"; method: "close"; }
	| { class: "Options"; method: "toSettings"; }
	| { class: "Options"; method: "logoutButtonClicked";
		publicKey: Uint8Array }

async function
loadCommonState(ostt: OptionsState): Promise<void>
{
	console.log("background.ts: LOAD COMMON STATE: begin");
	ostt.setClientSummaries(await DB.getClientSummaries());
	if (ostt.doesClientUuidExist()) {
		console.log("background.ts: run getPublicKeyOptions2");
		ostt.setCurrentKeyOptions(await DB.getPublicKeyOptions2(ostt.clientUuid()));
	}
	ostt.setUseClientSet(await DB.getUseClientSet());
	ostt.setClientSetList(await DB.getSetList());
	const cs = await DB.getCurrentSet();
	if (cs === undefined) throw new Error("warui1");
	ostt.setCurrentSetUuid(cs);

//	setPermissions(ostt);
}

async function
loadClient(ostt: OptionsState): Promise<void>
{
	if (ostt.doesClientUuidExist()) {
		const clnt = await DB.getClientSummaryRaw(ostt.clientUuid());
		ostt.setClientName(clnt.name);
		ostt.setUrlPattern(clnt.urlPattern);
		ostt.priorityInput(clnt.priority);
	}
}

let profileSetErrorMessageExist: boolean = false

async function
optionsMethod(m: OptionsMethod, s: browser.runtime.MessageSender)
{
	console.log("background.ts: OPTIONS METHOD:", m);
	switch(m.method) {
		case "documentInput": {
			console.trace();
			console.log("background.ts: optionsMethod: DOCUMENT INPUT");
			const ostt = await optionsStateFromSender(s);
			if (profileSetErrorMessageExist) {
				ostt.setProfileSetErrorMessage("");
				profileSetErrorMessageExist = false;
			}
			else if (ostt.getProfileSetErrorMessage() !== "")
				profileSetErrorMessageExist = true;
			ostt.setDetailErrorHidden(true);
			ostt.setUrlPatternNotMatchErrorHidden(true);
			ostt.setAtLeastOnePermissionHidden(true);
			ostt.setDeleteErrorHidden(true);
			ostt.setImportPasswordError(false);
			ostt.setImportPasswordKeyExistError(false);
			ostt.setImportPasswordNsecKeyExistError(false);
			ostt.setCopyMessageHidden(true);
			ostt.setCopyErrorMessageHidden(true);
			ostt.save();
			return ostt.optionsObject();
		}
		case "optionsObject": {
			console.log("background.ts: optionsMethod: optionsObject: HERE");
			const ostt = await optionsStateFromSender(s);
			return ostt.optionsObject(); }
		case "optionsBegin": {
			console.log("background.ts: OPTIONS BEGIN!!!");
			console.log("background.ts: optionsMethod:", m, s);
			const sts = await DB.getSetList();
			console.log("background.ts: optionsBegin:", sts);
			if (s.tab?.id === undefined) throw new Error("bad1");
			const id = await otbs.key(s.tab.id);
			let tg;
			if (id === null) {
				const use = await otbs.assign(
					"browser", null, s.tab.id);
				if (use !== s.tab.id)
					await browser.tabs.remove(s.tab.id);
				await browser.tabs.update(use, { active: true });
				tg = optionsTabTag("browser"); }
			else tg = optionsTabTag(id);
			let ostt;
			console.log(
				"background.ts: OPTIONS BEGIN: tg.id =", tg.id,
				"id =", id
			);
			ostt = optionsStates.get(tg.id);
			console.log("background.ts: OPTIONS BEGIN: ostt =", ostt);
			if (ostt) {
				ostt.setClientSetList(sts);
				const cs = await DB.getCurrentSet();
				if (cs === undefined) throw new Error("warui2");
				ostt.setCurrentSetUuid(cs);

			if (tg.openType === "url") {
				console.log(
					"background.ts: OPTIONS BEGIN: URL:",
					await getClientNoProfile(tg.id) );
				const c = await getClientNoProfile(tg.id);
				if (c !== null) {
					await newClient(s, uuid(c.uuid), c.urlPattern, c.name);
					// ostt.setEditMode(EditProfileMode);
					ostt.setClientUuid(uuid(c.uuid));
					const clnt = await DB.getClientSummaryRaw(ostt.clientUuid());
					ostt.setProfileClientName(clnt.name, clnt.urlPattern);
					ostt.permissionSettingsMode();
				} else {
					const cu = uuid(crypto.randomUUID());
					await newClient(s, cu, tg.id, undefined);
					// ostt.setEditMode(EditClientMode);
					ostt.setClientUuid(cu);
					ostt.clientSettingsMode();
				}
				ostt.onlyClientOk();
				ostt.onlyNextButton();
				ostt.onlyOkButton();
			}

				return ostt.optionsObject();
			}

			ostt = new OptionsState(tg);
			if (await ostt.restore()) return ostt.optionsObject();

			ostt.setOpenInTabButtonHidden(tg.openType !== "browser");

			console.log("background.ts: OPTIONS BEGIN: HERE HERE HERE HERE");

			await loadCommonState(ostt);

			await setAccountList(ostt);

			console.log("background.ts: BEFORE SET TO OPTIONS STATES:", id, ostt);
			optionsStates.set(id ?? "browser", ostt);
			ostt.clientSettingsMode();
			if (tg.openType === "url") {
				console.log(
					"background.ts: OPTIONS BEGIN: URL:",
					await getClientNoProfile(tg.id) );
				const c = await getClientNoProfile(tg.id);
				if (c !== null) {
					await newClient(s, uuid(c.uuid), c.urlPattern, c.name);
					// ostt.setEditMode(EditProfileMode);
					ostt.setClientUuid(uuid(c.uuid));
					const clnt = await DB.getClientSummaryRaw(ostt.clientUuid());
					ostt.setProfileClientName(clnt.name, clnt.urlPattern);
					ostt.permissionSettingsMode();
				} else {
					const cu = uuid(crypto.randomUUID());
					await newClient(s, cu, tg.id, undefined);
					// ostt.setEditMode(EditClientMode);
					ostt.setClientUuid(cu);
					ostt.clientSettingsMode();
				}
				ostt.onlyClientOk();
				ostt.onlyNextButton();
				ostt.onlyOkButton();
			}

			if (tg.openType === "uuid" && id !== null) {
				console.log("backgound.ts: OPEN TYPE IS UUID");
				const clnt = await DB.getClient(id);
				const pks = await DB.getPublicKeyOptions2(uuid(id));
				const pmss = await DB.getPermissionsByClientUuid3(id);
				console.log("background.ts: PERMISSIONS:", pmss);
				ostt.openClientDetail(clnt, pks, pmss);
			}

			if (tg.openType == "set") {
				ostt.selectSetMode(true);
			}

			ostt.setClientSetList(sts);
			const cs = await DB.getCurrentSet();
			if (cs === undefined) throw new Error("warui2");
			ostt.setCurrentSetUuid(cs);

			console.log("background.ts: BEFORE SHOW CLOSE BUTTON:", tg.openType);
			if (["tab", "uuid", "set"].includes(tg.openType))
				ostt.setOptionsCloseButtonHidden(false);

			ostt.save();
			return ostt.optionsObject(); }
		case "openClientDetail": {
			console.log("background.ts: openClientDetail:", m.value);
			await initializeReady;
			const ex = findKey(optionsStates, st => st.doesClientDetailOpen(m.value));
			if (ex) {
				console.log("background.ts: openClientDetail:", ex);
				const tid = await otbs.tab(ex);
				console.log("background.ts: openClientDetail:", tid);
				if (tid !== null) {
					browser.tabs.update(tid, { active: true });
					return null; }
				else {
					if (ex === "browser") await browser.runtime.openOptionsPage();
					if (ex === "tab") await openOptionsInTab();
					if (isUrl(ex)) await openOptionsByUrl(ex, null);
					const tg = optionsTabTag(ex);
					if (tg.openType === "uuid") await openOptionsByUuid(ex, null);
					if (ex === "set") await openOptionsSet(null);
					return null; }
			}

			try {
				const clnt = await DB.getClient(fromUuid(m.value));
				const pks = await DB.getPublicKeyOptions2(m.value);
				const pmss = await DB.getPermissionsByClientUuid3(fromUuid(m.value));
				console.log("background.ts: PERMISSIONS:", pmss);
				const obj = (await optionsStateFromSender(s))
					.openClientDetail(clnt, pks, pmss);
				return obj;
			}
			catch (e) {
				console.log(e);
				const clnt = await DB.getClientSummary(fromUuid(m.value));
				const obj = await newClient(s, m.value, clnt.urlPattern, clnt.name)
				return obj; }
		}
		case "newClient":
			return newClient(s, uuid(crypto.randomUUID()), undefined, undefined);
		case "clientNameInput": {
			console.log("background.ts: clientNameInput:", m.value);
			(await optionsStateFromSender(s)).setClientName(m.value);
			return; }
		case "clientUrlPatternInput": {
			(await optionsStateFromSender(s))
				.setClientUrlPattern(m.value);
			return; }
		case "usePriorityChanged": {
			console.log("background.ts: usePriorityChanged:", m.checked);
			const os = await optionsStateFromSender(s);
			os.usePriorityChanged(m.checked);
			return os.optionsObject(); }
		case "priorityInput": {
			console.log("background.ts: priorityInput:", m.value);
			(await optionsStateFromSender(s)).priorityInput(m.value);
			return; }
		case "displayAccountChanged": {
			const os = await optionsStateFromSender(s);
			os.displayAccountChanged(m.checked);
			return os.optionsObject(); }
		case "horizontalPositionInput": {
			(await optionsStateFromSender(s))
				.horizontalPositionInput(m.value);
			return; }
		case "verticalPositionInput": {
			(await optionsStateFromSender(s))
				.verticalPositionInput(m.value);
			return; }
		case "backgroundColorInput": {
			const os = await optionsStateFromSender(s);
			os.backgroundColorInput(m.value);
			return os.optionsObject(); }
		case "opacityInput": {
			(await optionsStateFromSender(s)).opacityInput(m.value);
			return; }
		case "openSettingsByClickChanged": {
			const ostt = await optionsStateFromSender(s);
			ostt.openSettingsByClickChanged(m.checked);
			return ostt.optionsObject(); }
		case "currentKeyInput": {
			console.log("background.ts: currentKeyInput:", m);
			(await optionsStateFromSender(s)).currentKeyInput(m.value);
			return; }
		case "clientOk": {
			console.log("background.ts: clientOk", m);
			if (s.tab?.id === undefined) throw new Error("bad30");
			const mid = await otbs.key(s.tab.id);
			if (mid === null) throw new Error("bad31");
			const tag = optionsTabTag(mid);
			console.log("background.ts: CLIENT OK: tag =", tag);
			const ostt = await optionsStateFromSender(s);

			const r = ostt.checkUrlPattern();
			console.log("background.ts: CLIENT OK: CHECK URL PATTERN:", r, isError(r));

			if (isError(r)) {
				ostt.setDetailErrorHidden(false);
				return ostt.optionsObject();
			}

			if (isClientError(await isClientMatched(s))) {
				ostt.setUrlPatternNotMatchErrorHidden(false);
				return ostt.optionsObject();
			}

			DB.putClientNoProfile(await ostt.getClient());

			await loadCommonState(ostt);
			if (m.kind === "ok") {
				const clnt = await DB.getClientSummaryRaw(ostt.clientUuid());
				ostt.setPermissionClientName(clnt.name, clnt.urlPattern);
				ostt.permissionSettingsMode();
			}
			return ostt.optionsObject();
		}
		case "deleteClient": {
			console.log("background.ts: deleteClient:", m);
			const ostt = await optionsStateFromSender(s);

			const clnt = await DB.getClientSummaryRaw(ostt.clientUuid());
			ostt.setNameForDelete(clnt.name, clnt.urlPattern);

			ostt.deleteClientConfirmationMode();

			return ostt.optionsObject(); }
		case "deleteClientConfirmed": {
			console.log("background.ts: deleteClientConfirmed");

			const ostt = await optionsStateFromSender(s);

			await DB.deleteClient(ostt.clientUuid());
//			await ostt.setClientSummaries(await DB.getClientSummaries());
			ostt.clientListMode();
			browser.runtime.sendMessage({
				class: "Options",
				direction: "signal",
				method: "update" });
			await broadcast({ method: "clientChanged" });

			return ostt.optionsObject(); }
		case "checkUrlPattern": {
			const rslt = await checkUrlPattern(s);
			if (isClientError(rslt)) return rslt;
			else return isClientMatched(s); }
		case "applyClient": {
			console.log("background.ts: case applyClient");
			const ostt = await optionsStateFromSender(s);
			if (isClientError(await checkUrlPattern(s))) {
				ostt.setDetailErrorHidden(false);
				return ostt.optionsObject();
			}
			if (isClientError(await isClientMatched(s))) {
				ostt.setUrlPatternNotMatchErrorHidden(false);
				return ostt.optionsObject();
			}
			console.log("background.ts: BEFORE APPLY CLIENT");
			applyClient(s);
			if (m.boolean) {
				ostt.clientListMode();
				clientSubmitted(s);
			}
			return ostt;
		}
		case "clientSubmited": clientSubmitted(s);
		case "clientListMode": {
			const ostt = await optionsStateFromSender(s);
			ostt.clientListMode();
			return ostt.optionsObject(); }
		case "profileSettingsMode": {
			const ostt = await optionsStateFromSender(s);
			ostt.profileSettingsMode();
			return ostt.optionsObject(); }
		case "permissionSettingsNext": {
			const ostt = await optionsStateFromSender(s);
			if (ostt.atLeastOnePermission()) {
				await loadCommonState(ostt);
				const clnt = await DB.getClientSummaryRaw(ostt.clientUuid());
				ostt.setProfileClientName(clnt.name, clnt.urlPattern);
				ostt.profileSettingsMode();
			}
			else ostt.setAtLeastOnePermissionHidden(false);
			return ostt.optionsObject(); }
		case "revert": {
			const ostt = await optionsStateFromSender(s);
			const clnt = await DB.getClient(fromUuid(ostt.clientUuid()));
			const pks = await DB.getPublicKeyOptions2(ostt.clientUuid());
			const pmss = await DB.getPermissionsByClientUuid3(fromUuid(ostt.clientUuid()));
			console.log("background.ts: PERMISSIONS:", pmss);
			ostt.openClientDetail(clnt, pks, pmss);
			ostt.save();
			return ostt.optionsObject();
		}
		case "accountNameInput": {
			console.log("background.ts: accountNameInput");
			const ostt = await optionsStateFromSender(s);
			ostt.setAccountName(m.value);
			return; }
		case "currentKeyOptions": {
			const ostt = await optionsStateFromSender(s);
			if (ostt.doesClientUuidExist())
				ostt.setCurrentKeyOptions(await DB.getPublicKeyOptions2(ostt.clientUuid()));
			setPermissions(ostt, null);
			await loadCommonState(ostt);

			await setAccountList(ostt);

			browser.runtime.sendMessage({
				class: "Options",
				direction: "signal",
				method: "update" });
			ostt.accountListMode();
			return ostt.optionsObject(); }
		case "useClientSetChanged": {
			await DB.putUseClientSet(m.checked);
			const ostt = await optionsStateFromSender(s);
			ostt.useClientSetChanged(m.checked);
			browser.runtime.sendMessage({
				class: "Options",
				direction: "signal",
				method: "update" });
			return ostt.optionsObject(); }
		case "selectSetMode": {
			console.log("background.ts: SELECT SET MODE");
			const ostt = await optionsStateFromSender(s);
			ostt.selectSetMode(true);
			return ostt.optionsObject(); }
		case "select": {
			console.log("background.ts: SELECT MODE");
			const ostt = await optionsStateFromSender(s);
			ostt.setSelectAndEdit("Select");
			return ostt.optionsObject(); }
		case "select-and-edit": {
			console.log("background.ts: SELECT AND EDIT MODE");
			const ostt = await optionsStateFromSender(s);
			ostt.setSelectAndEdit("SelectAndEdit");
			return ostt.optionsObject(); }
		case "rename-set": {
			console.log("background.set: RENAME SET");
			const ostt = await optionsStateFromSender(s);
			ostt.setSelectAndEdit("RenameSet");
			return ostt.optionsObject();
			}	
		case "selectSet": {
			console.log("background.ts: SELECT SET:", m.value);
			if (s.tab?.id === undefined) throw new Error("warui3");
			const id = await otbs.key(s.tab.id);
			if (id === null) throw new Error("warui4");
			const tag = optionsTabTag(id);
			const ostt = await optionsStateFromSender(s);
			const sso = ostt.getSelectOr();
			console.log("background.ts: SELECT SET:", sso);
			console.log("background.ts: SELECT SET:", selectOrToString(sso));

			switch (selectOrToString(sso)) {
				case "select-and-edit": {
					ostt.selectSetMode(false);
				}
				case "select": {
					console.log("12/27 SELECT");
					DB.putCurrentSet(m.value);
					break;
				}
				case "rename-set": {
					console.log("12/27 RENAME SET");
					console.log(
						"background.ts: SELECT SET: " +
							"RENAME SET:",
						m.value, ostt.getRenameSetName() );
					const rslt = await DB.putSet({
						uuid: m.value,
						name: ostt.getRenameSetName()
						});
					if (rslt.type === "error") {
						profileSetErrorMessageExist = false;
						ostt.setProfileSetErrorMessage(rslt.message);
					}
					break;
				}
			}

			browser.runtime.sendMessage({
				class: "Options",
				direction: "signal",
				method: "update" });
			await broadcast({ method: "clientChanged" });

			if (
				tag.openType == "set" &&
				selectOrToString(sso) === "select"
			) {
				console.log("background.ts: SELECT SET: OPEN TYPE: set");
				const sts = await otbs.complete(tag.id, s.tab.id);
				const st0 = sts[0];
				if (st0 !== undefined)
					await browser.tabs.update(st0, { active: true });
				await browser.tabs.remove(s.tab.id);
				await loadCommonState(ostt);
			}

			return ostt.optionsObject(); }
		case "newSet": {
			console.log("background.ts: NEW SET");
			const uuid = crypto.randomUUID();
			const ostt = await optionsStateFromSender(s);
			const name = ostt.getNewSetName();
			const rslt = await DB.putSet({ uuid: uuid, name: name });
			console.log("background.ts: case newSet:", rslt);
			browser.runtime.sendMessage({
				class: "Options",
				direction: "signal",
				method: "update" });
			if (rslt.type === "error") {
				profileSetErrorMessageExist = false;
				ostt.setProfileSetErrorMessage(rslt.message);
			}
			return ostt.optionsObject(); }
		case "newSetNameInput": {
			console.log("background.ts: NEW SET NAME INPUT");
			const ostt = await optionsStateFromSender(s);
			ostt.newSetNameInput(m.value);
			return ostt.optionsObject(); }
		case "renameSetNameInput": {
			console.log("background.ts: RENAME SET NAME INPUT");
			const ostt = await optionsStateFromSender(s);
			ostt.renameSetNameInput(m.value);
			return ostt.optionsObject(); }
		case "loadCommonState": {
			console.log("background.ts: LOAD COMMON STATE");
			const ostt = await optionsStateFromSender(s);
			await loadCommonState(ostt);
			await setPermissions(ostt, null);

			await setAccountList(ostt);

			return ostt.optionsObject(); }
		case "editModeChanged": {
			const ostt = await optionsStateFromSender(s);
			console.log("background.ts: EDIT MODE CHANGED:", m.value);
			if (m.value === "client")
				ostt.setEditMode(EditClientMode);
			else if (m.value === "permission")
				ostt.setEditMode(EditPermissionMode);
			else	ostt.setEditMode(EditProfileMode);
			return ostt.optionsObject();
		}
		case "permissionChanged": {
			console.log(
				"background.ts: PERMISSION CHANGED",
				m.publicKey, m.value);
			const ostt = await optionsStateFromSender(s);
			ostt.modifyPermission(m.publicKey, m.value);
			await DB.putPermission(ostt.getPermission(m.publicKey));
			return ostt.optionsObject();
		}
		case "deleteClientCancel": {
			const ostt = await optionsStateFromSender(s);
			ostt.clientSettingsMode();
			return ostt.optionsObject();
		}
		case "clientSettingsRevert": {
			const ostt = await optionsStateFromSender(s);
			await loadClient(ostt);
			return ostt.optionsObject();
		}
		case "generateFormMode": {
			const ostt = await optionsStateFromSender(s);
			ostt.generateAccountMode();
			return ostt.optionsObject();
		}
		case "accountListMode": {
			const ostt = await optionsStateFromSender(s);
			ostt.accountListMode();
			return ostt.optionsObject();
		}
		case "accountClicked": {
			console.log("background.ts: ACCOUNT CLICKED: BEGIN:", m.name, m.publicKey);

			const t0 = findOptionsStateByAccountPublicKey(m.publicKey);
			console.log("background.ts: ACCOUNT CLICKED: t0 =", t0);
			const ostt = await optionsStateFromSender(s);
			if (t0) {
				const tid0 = await otbs.tab(t0);
				if (tid0 === null) {
					if (t0 === "browser") await browser.runtime.openOptionsPage();
					if (t0 === "tab") await openOptionsInTab();
					if (isUrl(t0)) await openOptionsByUrl(t0, null);
					const tg = optionsTabTag(t0);
					if (tg.openType === "uuid") await openOptionsByUuid(t0, null);
					if (t0 === "set") await openOptionsSet(null);
					return ostt.optionsObject();
				}
				if (tid0 === null) throw new Error("bad: " + t0);
				console.log("background.ts: ACCOUNT CLICKED: tid0 =", tid0);
				browser.tabs.update(tid0, { active: true });
				return ostt.optionsObject();
			}

			ostt.setAccountPublicKey(m.publicKey);
			const acc = await DB.getAccount(m.publicKey);
			switch (ostt.accountSettingsRadio()) {
				case "rename":
					console.log("background.ts: rename:", acc);
					ostt.accountRenameMode();
					ostt.setAccountRenameName(m.name);
					console.log("background.ts: RENAME:", acc);
					break;
				case "export":
					ostt.setAccountExportName(m.name);
					ostt.setAccountExportPublicKey(m.publicKey);
					ostt.accountExportMode()
					break;
				case "delete":
					console.log("background.ts: DELETE:", acc);
					const exat = await DB.getExportedAt(m.publicKey);
					console.log("background.ts: DELETE:", exat);
					if (exat !== undefined)
						console.log("background.ts: DELETE:",
							Date.now() - exat.getTime());
					if (exat !== undefined &&
						Date.now() - exat.getTime() < 10 * 60 * 1000) {
						ostt.accountDeleteNamePublicKey(m.name, m.publicKey);
						ostt.deleteMode(); }
					else {
						ostt.setDeleteErrorHidden(false);
						ostt.accountListMode();
					}
					break;
			}

			return ostt.optionsObject();
		}
		case "accountSettingsRadio": {
			const ostt = await optionsStateFromSender(s);
			console.log("background.ts: ACCOUNT SETTINGS RADIO", m.value);
			ostt.setAccountSettingsRadio(m.value);
			return ostt.optionsObject();
		}

		case "accountRenameNameInput": {
			const ostt = await optionsStateFromSender(s);
			ostt.setAccountRenameName(m.value);
			return ostt.optionsObject();
		}

		case "accountRenameOk": {
			const ostt = await optionsStateFromSender(s);
			console.log("background.ts: ACCOUNT RENAME OK:",
				ostt.accountRenameName(), ostt.accountPublicKey());
			const pk = ostt.accountPublicKey();
			if (pk === null) throw new Error("bad");
			DB.renameAccount(
				pk,
				ostt.accountRenameName()
			);
			browser.runtime.sendMessage({
				class: "Options",
				direction: "signal",
				method: "update" });
			await broadcast({ method: "clientChanged" });
			ostt.accountListMode();
			return ostt.optionsObject();
		}

		case "accountExportCancelClicked": {
			const ostt = await optionsStateFromSender(s);
			ostt.accountListMode();
			return ostt.optionsObject();
		}

		case "accountExportOkClicked": {
			const ostt = await optionsStateFromSender(s);
			const acc = await getAccount(ostt.accountExportPublicKey());
			console.log(
				"background.ts: accountExportOkClicked",
				encodeSecretKey(acc)
			);
			console.log("ACCOUnT EXPORT OK CLICKED", navigator.clipboard);
			console.log(
				await browser.permissions.contains({
					permissions: ["clipboardWrite"]
				}));
			console.log(await browser.permissions.getAll());
			console.log(await browser.runtime.getManifest().permissions);
			console.log(await browser.runtime.getManifest().optional_permissions);
			try {
				await navigator.clipboard.writeText(encodeSecretKey(acc));
				// FOR DEBUG
				// throw new Error();
				DB.setExportedAt(ostt.accountExportPublicKey());
				ostt.setCopyMessageHidden(false);
				ostt.accountListMode(); }
			catch (e) {
				ostt.setCopyErrorMessageHidden(false); }
			return ostt.optionsObject();
		}

		case "importButtonClicked": {
			const ostt = await optionsStateFromSender(s);
			console.log("background.ts: IMPORT BUTTON CLICKED");
			ostt.importMode();
			return ostt.optionsObject();
		}
		case "accountNameImportInput": {
			const ostt = await optionsStateFromSender(s);
			ostt.accountNameImportInput(m.value);
			return ostt.optionsObject();
		}
		case "showSecretKeyChanged": {
			const ostt = await optionsStateFromSender(s);
			ostt.showSecretKey(m.boolean);
			return ostt.optionsObject();
		}
		case "deleteCancelClicked": {
			const ostt = await optionsStateFromSender(s);
			ostt.accountListMode();
			return ostt.optionsObject();
		}
		case "deleteOkClicked": {
			const ostt = await optionsStateFromSender(s);
			console.log(
				"backgoround.ts: DELETE OK CLICKED",
				ostt.accountDeletePublicKey() );
			DB.deleteAccount(ostt.accountDeletePublicKey());
			ostt.accountListMode();
			await browser.runtime.sendMessage({
				class: "Options",
				direction: "signal",
				method: "update" });

			await setAccountList(ostt);

			return ostt.optionsObject();
		}

		case "importPasswordOkClicked": {
			const ostt = await optionsStateFromSender(s);
			console.log(
				"background.ts: IMPORT PASSWORD OK CLICKED"
			);
			return ostt.optionsObject();
		}

		case "logClear": {
			const ostt = await optionsStateFromSender(s);
			Log.clear();
			return ostt.optionsObject();
		}

		case "showLogsChanged": {
			const ostt = await optionsStateFromSender(s);
			ostt.setLogsHidden(!m.boolean);
			return ostt.optionsObject();
		}

		case "importPasswordNsecShowChanged": {
			const ostt = await optionsStateFromSender(s);
			ostt.setImportNsecPasswordShow(m.boolean);
			return ostt.optionsObject();
		}

		case "importPasswordShowChanged": {
			const ostt = await optionsStateFromSender(s);
			ostt.setImportPasswordShow(m.boolean);
			return ostt.optionsObject();
		}

		case "close": {
			await initializeReady;
			if (s.tab?.id === undefined) throw new Error("bad");
			const id = await otbs.key(s.tab.id);
			if (id == null) throw new Error("bad");
			const ostt = optionsStates.get(id);
			if (ostt === undefined) throw new Error("bad");
			optionsStates.delete(id);
			ostt.remove();
			await browser.tabs.remove(s.tab.id);
			const { cancelled: cclld } = await otbs.tabClosed(s.tab.id);
			const cclld0 = cclld[0];
			if (!cclld0) throw new Error("bad");
			const { sources: src } = cclld0;
			if (!src[0]) throw new Error("bad");
			browser.tabs.update(src[0], { active: true });
		}

		case "toSettings": {
			const ostt = await optionsStateFromSender(s);
			ostt.selectSetMode(false);
			return ostt.optionsObject();
		}

		case "logoutButtonClicked": {
			const ostt = await optionsStateFromSender(s);
			console.log(
				"background.ts: LOG OUT BUTTON CLICKED:",
				m.publicKey );
			SymmetricKeyCache.dlt(hex(m.publicKey));
			setAccountListToAll();
			browser.runtime.sendMessage({
				class: "Options",
				direction: "signal",
				method: "update" });
			return ostt.optionsObject();
		}
	}
}

async function
newClient(
	s: browser.runtime.MessageSender, uuid: UUID,
	urlPattern: string | undefined, name: string | undefined )
{
	const ostt = await optionsStateFromSender(s);
	if (!ostt) throw new Error("bad2");
	ostt.setClientUuid(uuid);
	ostt.setCurrentKeyOptions(await DB.getPublicKeyOptions2(ostt.clientUuid()));
	ostt.newClientMode();
	if (urlPattern !== undefined) ostt.setUrlPattern(urlPattern);
	if (name !== undefined) ostt.setClientName(name);

	const pmss = await DB.getPermissionsByClientUuid3(fromUuid(uuid));
	console.log("background.ts: NEW CLIENT: pmss =", pmss);
	ostt.setPermissions(pmss);

	console.log(
		"background.ts: newClient(): ostt.optionsObject().deleteClientButtonHidden",
		ostt.optionsObject().deleteClientButtonHidden
	);

	ostt.save();
	return ostt.optionsObject();
}


async function
setPermissions(ostt: OptionsState, cu: UUID | null)
{
	let cuid;
	console.log("background.ts: setPermissions: before CLIENT UUID");
	if (await ostt.doesClientUuidExist()) {
		if (cu === null) cuid = await ostt.clientUuid();
		else cuid = cu;
		if (cuid !== null) {
			const pmss = await DB.getPermissionsByClientUuid3(fromUuid(cuid));
			console.log("background.ts: NEW CLIENT: pmss =", pmss);
			ostt.setPermissions(pmss);
		}
	}
}

async function
optionsStateFromSender(s: browser.runtime.MessageSender): Promise<OptionsState>
{
	await initializeReady;
	if (s.tab?.id === undefined) throw new Error("bad3");
	const id = await otbs.key(s.tab.id);
	if (id === null) throw new Error("bad4");
	const os = optionsStates.get(id);
	if (os === undefined) throw new Error(
		`optionsState for ${id} is not found` );
	return os;
}

type GlobalMethod =
	| { method: "accountDisplayInfo"; }
	| { method: "publicKey"; kind: "get" | "sign" }
	| { method: "prepareSymmetricKey", pubKey: string; }
	| { method: "registerSymmetricKey", pubKey: string, pswd: Uint8Array; }
	| { method: "signEvent", pubKey: string, event: Event; }
	| { method: "contentStarted" }
	| { method: "clientChanged" }
	| { method: "openSettings" }
	| { method: "testOptionsSender" }
	| { method: "openOptionsInTab" }
	| { method: "prepareClient", clientUrl: string }
	| { method: "addLogTab" }
	| { method: "getClientsDev" }
	| { method: "resetDatabase" }
	| { method: "createAccountFromNcryptsec" }

	/*
type Client = {
	uuid: string,
	displayAccount: boolean,
	publicKey: Uint8Array,
	positionX: number, positionY: number,
	backgroundColor: string, backgroundOpacity: number,
	priority: number,
	urlPattern: string
}
*/

async function
globalMethod(m: GlobalMethod, s: browser.runtime.MessageSender)
{
	console.log("message received", m);
	switch (m.method) {
		case "accountDisplayInfo":
			if (!s.url) throw new Error("bad6");
			return getAccountMethod(s.url);
		case "publicKey":
			if (!s.tab) throw new Error("bad7");
			if (s.tab.id === undefined) throw new Error("bad8");
			if (!s.url) throw new Error("bad9");
			return orErr(hex, await getPublicKey(s.url, s.tab.id, m.kind));
		case "prepareSymmetricKey":
			if (!s.tab) throw new Error("bad10");
			if (s.tab.id === undefined) throw new Error("bad11");
			return qPswd(m.pubKey, s.tab.id);
		case "registerSymmetricKey":
			if (!s.tab) throw new Error("bad12");
			if (s.tab.id === undefined) throw new Error("bad13");
			return await rgSymkey(s.tab.id, m.pubKey);
		case "signEvent": return signEvent(m.pubKey, m.event);
		case "contentStarted":
			if (!s.tab) throw new Error("background.ts: contentStarted: bad1");
			if (s.tab.id === undefined) throw new Error(
				"background.ts: contentStarted: bad2");
			contentTabs.add(s.tab.id);

			await contentTabsMutex.acquire();
			try {
				const { contentTabs: cts = new Set<number>() } = await browser.storage.session.get("contentTabs");
				cts.add(s.tab.id);
				await browser.storage.session.set({ contentTabs: cts });
				console.log("background.ts: CONTENT STARTED:", cts, contentTabs) }
			finally { contentTabsMutex.release(); }


			return pgVanished(s.tab.id);
		case "clientChanged": return broadcast({ method: "clientChanged" });
		case "openSettings": {
			await initializeReady;

			console.log("background: openSettings");
			console.log("background.ts: !!! OPEN SETTINGS !!!");
			console.log(s.url);

			const ups = await DB.getUseClientSet();
			console.log("background.ts: OPEN SETTINGS: USE CLIENT SET:", ups);
			if (!s.url) throw new Error("bad14");
			const cl = await getClient(s.url);
			console.log("background.ts: OPEN SETTINGS: URL and CLIENT:", s.url, cl);

			if (!ups && cl && s.tab?.id !== undefined) {

				const urls = clientUrls.get(cl.uuid);
				if (urls) urls.add({ url: s.url, tabId: s.tab.id});
				else clientUrls.set(cl.uuid, new Set([{ url: s.url, tabId: s.tab.id}]));

				console.log("background.ts: OPEN TYPE: clientUrls:", clientUrls);

				console.log("background.ts: OPEN TYPE UUID:", cl.uuid);

				const ex = await findKey(optionsStates, st => st.doesClientDetailOpen(uuid(cl.uuid)));
				console.log(ex);

				if (ex) {
					console.log(ex);
					if (ex === undefined) throw new Error("badC");
					const tb = await otbs.tab(ex);
					if (tb) {
						console.log(tb);
						console.log(otbs);
						console.log(await otbs.keyInputTabs());
						if (tb === null) throw new Error("badD");
						browser.tabs.update(tb, { active: true });
						return; }
				}

			}

			if (await DB.getUseClientSet()) {
				if (!s.tab?.id) throw new Error("badbad");
				openOptionsSet(s.tab.id);
			}
			else if (cl) {
				if (!s.tab?.id) throw new Error("bad19");
				openOptionsByUuid(cl.uuid, s.tab.id); }
			return;
		}
		case "openOptionsInTab":
			await openOptionsInTab()
			return;

		case "prepareClient":
			console.log("background: prepareClient");
			const c = await getClient(m.clientUrl);
			const c2 = await getClientNoProfile(m.clientUrl);
			console.log("background: getClient return: ", c);
			if (s.tab?.id === undefined) throw new Error("bad27");
			if (c !== null) await browser.tabs.sendMessage(s.tab.id, { method: "clientReady", clientUrl: m.clientUrl });
			else openOptionsByUrl(m.clientUrl, s.tab.id);
			return;
		case "addLogTab":
			console.log("addLogTab");
			if (s.tab?.id === undefined) throw backgroundError(
				"addLogTab: no sender tab ID" );
			return;
		case "getClientsDev":
			console.log("background.ts: getClientsDev");
			const clnts = await DB.getClients();
			console.log("background.ts: getClientsDev:", clnts);
			return clientsSummary(clnts);
		case "resetDatabase":
			console.log("RESET DATABASE");
			await DB.resetDatabase();
			const tabs = await browser.tabs.query({});
			tabs.forEach(tab => {
				if (tab.id === undefined) return;
				browser.tabs.reload(tab.id).catch(error => {
					console.warn("Failed to reload tab:", tab.id, error);
				});
			});
			return;
		case "createAccountFromNcryptsec":
			console.log(
				"background.ts: CREATE ACCOUNT FROM NCRYPTSEC:" +
				" message source:",
				s.tab?.id
			);
			if (s.tab?.id === undefined) throw new Error("bad");
			const pswd = await browser.tabs.sendMessage(s.tab.id, {
				from: "background",
				method: "password"
			});

			// FOR DEBUG. DELETE IT!!!
			console.log("background.ts: CREATE ACCOUNT FROM NCRYPTSEC: pswd =", pswd);

			const hsh = await stbs.key(s.tab.id);
			console.log(hsh);
			if (!hsh) throw new Error("bad");

			const tid = (await stbs.sources(s.tab.id))[0];
			console.log(tid);
			console.log(otbs);
			console.log(await otbs.keyInputTabs());
			if (!tid) throw new Error("bad");
			const id = (await otbs.key(tid));
			if (!id) throw new Error("bad: hello");
			console.log(id);
			const ostt = optionsStates.get(id);
			if (!ostt) throw new Error("bad: world");
			console.log("ostt =", ostt);

			// FOR DEBUG. REMOVE IT!!!
			console.log("background.ts: CREATE ACCOUNT FROM NCRYPTSEC:" +
				" ncryptsecs =", ncryptsecs);
			const cs = ncryptsecs.get(hsh);
			if (!cs) throw new Error("bad");
			const esk = await EncryptedSecretKey.fromCryptsec(
				ostt.optionsObject().accountNameImport,
				cs, pswd
			);
			console.log(esk);
			await DB.addKeyPair(esk.toObject_563e7e39d4());
			return;
	}
}

function
clientsSummary(cls: Client[]): ClientSummary[]
{
	return cls.map(cl => { return {
		type: "ClientSummary",
		uuid: { type: "UUID", value: cl.uuid },
		name: cl.name,
		urlPattern: cl.urlPattern }; });
}

browser.tabs.onRemoved.addListener(async tid => {

	await contentTabsMutex.acquire();
	try {
		const { contentTabs: cts = new Set<number>() } = await browser.storage.session.get("contentTabs");
		cts.delete(tid);
		await browser.storage.session.set({ contentTabs: cts }); }
	finally { contentTabsMutex.release(); }

	contentTabs.delete(tid);
	pgVanished(tid);
});

type Account = {
	name: string;
}

async function
getAccountMethod(url: string)
{
			console.log("getAccountMethod: ", url);
			const c = await getClient(url);
			if (c === null || c.displayAccount === false) return null;
			const pbk = c.publicKey;

			const acc = await getAccount(pbk);
			console.log("getAccountMethod: acc = ", acc);
			return {
				name: acc.name,
				publicKey: Bech32.encode("npub", acc.publicKey),
				positionX: c.positionX ?? 100,
				positionY: c.positionY ?? 0,
				backgroundColor: hexToRgb(c.backgroundColor ?? "#008000"),
				backgroundOpacity: c.backgroundOpacity ?? 0.5,
				openSettingsByClick: c.openSettingsByClick
			};
}

type PasswordMessage = {
	result: Uint8Array
};

async function
rgSymkey(tid: number, pbk: string)
{
	const acc2 = await getAccount(unhex(pbk));
	const tid2 = (await itbs.keyInputTabs()).get(pbk);
	if (tid !== tid2) throw new Error("bad33");
	const port = browser.tabs.connect(tid, { name: "readPassword_ecd3f236f8" });
	const { promise: pr, resolve: rs } = Promise.withResolvers<Uint8Array>();
	port.onMessage.addListener(m => {
		if (!("result" in m) || !(m.result instanceof Uint8Array))
			throw new Error("bad34");
		rs(m.result); });
	const pswd3: Uint8Array = await pr;
	try {
		if (await acc2.checkPassword(pswd3)) {
			await SymmetricKeyCache.set(
				pbk, await acc2.getSymmetricKey(pswd3) );

			await setAccountListToAll();
			browser.runtime.sendMessage({
				class: "Options",
				direction: "signal",
				method: "update" });

			console.log("*** rgSymkey ***");
			const sts = await itbs.complete(pbk, tid);
			for (const st of sts)
				await browser.tabs.sendMessage(st,
					{ method: "pswdReady", pubKey: pbk });
			const st = sts[0];
			if (st !== undefined)
				await browser.tabs.update(st, { active: true });
			await browser.tabs.remove(tid);
			console.log("*** rgSymkey: return true ***");
			return true; }
		else {	return false; } }
	finally { pswd3.fill(0); }
}

async function
signEvent(pbk: string, evt: Event)
{
	const acc = await getAccount(unhex(pbk));
	const smk = await SymmetricKeyCache.get(pbk);

	if (smk === undefined) throw new
		Error("The expected cached symmetric key does not found.");
	return acc.signEvent(evt, smk);
}

const requestsWAitingForClient = new Map();

async function
getPublicKey(url: string, tid: number, knd: "get" | "sign"): Promise<Uint8Array | Err>
{
	console.log("background.ts: GET PUBLIC KEY");
	const pbk = await getAccountPublicKey();
	if (pbk !== null) return pbk;
	return err("never occur");

	async function
	getAccountPublicKey(): Promise<Uint8Array | Err | null>
	{
		const c = await getClient(url);
		if (c === null) return null;
		else {
			console.log("background.ts: GET ACCOUNT PUBLIC KEY:", c);
			const p = await DB.getPermission(c.uuid, c.publicKey);
			console.log("background.ts: GET ACCOUNT PUBLIC KEY:", p);
			let b: boolean;
			let em: string = "";
			if (!p) b = false;
			else switch (knd) {
				case "get":
					b = p.getPublicKey;
					em = "This client is not permitted " +
						"to access this account's public key." +
						"Please update the permissions and reload the page."
					break;
				case "sign":
					b = p.sign;
					em = "This client is not permitted " +
						"to sign events for this account." +
						"Please update the permissions and reload the page."
					break; }
			if (b) return c.publicKey;
			else return err(em);
		}

	}
}

async function
getClientNoProfile(url: string): Promise<ClientSummaryRaw|null>
{
	console.log("background.ts: GET CLIENT: BEGIN:", url);
	console.log("background.ts: GET CLIENT: ALL CLIENTS:",
		await DB.getAllClients());
	const cs: ClientSummaryRaw[] = await DB.getAllClients();
	cs.sort((a, b) => (b.priority ?? 100) - (a.priority ?? 100));
	for (const c of cs) {
		const pattern = new URLPattern(c.urlPattern);
		if (pattern.test(url)) return c; }
	return null;
}

async function
getClient(url: string): Promise<Client|null>
{
	console.log("background.ts: GET CLIENT: BEGIN:", url);
	console.log("background.ts: GET CLIENT: ALL CLIENTS:",
		await DB.getAllClients());
	const cs: Client[] = await DB.getClients();
	cs.sort((a, b) => (b.priority ?? 100) - (a.priority ?? 100));
	for (const c of cs) {
		const pattern = new URLPattern(c.urlPattern);
		if (pattern.test(url)) return c; }
	return null;
}

function
checkClient(patstr: string, url: string): boolean
{
	const pat = new URLPattern(patstr);
	return pat.test(url);
}

async function
qPswd(pk: string, st: number)
{
	const smk = await SymmetricKeyCache.get(pk);
	if (smk !== undefined) {
		await browser.tabs.sendMessage(
			st, { method: "pswdReady", pubKey: pk }); return; }
	const it = await browser.tabs.create({
		active: false,
		url: browser.runtime.getURL(
			"input.html?" +
			"accountName=" + encodeURIComponent((await getAccount(unhex(pk))).name) +
			"&publicKey=" + encodeURIComponent(pk) ) });
	if (it.id === undefined) throw new Error("bad36");
	const use = await itbs.assign(pk, st, it.id);
	if (use != it.id) {
		if (!it.id) throw new Error("bad37");
		await browser.tabs.remove(it.id);
	}
	await browser.tabs.update(use, { active: true });
}

function
hex(bs: Iterable<number>): string
{
	return [...bs]
		.map(b => b.toString(16).padStart(2, "0")).join("");
}

function
unhex(s: string)
{
	const bs = new Uint8Array(s.length / 2);
	for (let i = 0; i < bs.length; ++i)
		bs[i] = parseInt(s.slice(i * 2, i * 2 + 2), 16);
	return bs;
}

async function
getAccount(pbk: Uint8Array): Promise<EncryptedSecretKey>
{
	const acc = await DB.getAccount(pbk);
	return new EncryptedSecretKey(
		acc.publicKey, acc.name,
		acc.logN, acc.salt, acc.nonce,
		acc.keySecurityByte, acc.ciphertext,
		acc.saltForCheckPassword,
		acc.hashForCheckPassword )
}

async function
broadcast(m: object)
{
//	const tabs = await browser.tabs.query({});
	const { contentTabs: cts = new Set<number>() } = await browser.storage.session.get("contentTabs");
//	const tabs = [...contentTabs];
	const tabs = [...cts];
	await broadcastTabs(tabs.map(tid => {
		if (tid === undefined) throw new Error("badE");
		return tid
	}), m);
}

async function
broadcastOptions(m: object)
{
	const tabs = [...(await otbs.keyInputTabs())]
		.filter(([key]) => key !== "browser")
		.map(([, value]) => value);
	await broadcastTabs(tabs, m);
}

async function
broadcastTabs(tabs: number[], m: object)
{
	for (const id of tabs) {
		if (id === undefined) continue;
		browser.tabs.sendMessage(id, m);
	}
}

function
hexToRgb(hex: string)
{
	console.log("hexToRgb", hex);
	return {
		red: parseInt(hex.slice(1, 3), 16),
		green: parseInt(hex.slice(3, 5), 16),
		blue: parseInt(hex.slice(5, 7), 16)
	};
}

async function
pgVanished(vt: number)
{
	console.log("vanished:", vt);
	const r = await itbs.tabClosed(vt);
	for (const c of r.toClose) {
		console.log("TAB REMOVE 3", c);
		await browser.tabs.remove(c);
	}
	for (const c of r.cancelled) for (const s of c.sources)
		await browser.tabs.sendMessage(
			s, { method: "inputPageVanished", pubKey: c.pubKey });

	console.log("pgVanished:", r.cancelled[0]);
	const rc0 = r.cancelled[0]?.sources[0]
	if (rc0 !== undefined) browser.tabs.update(rc0, { active: true });

	console.log("otbs");
	const s = await otbs.tabClosed(vt);
	console.log("*** pgVanished:", s);
	console.log("*** pgVanished:", s.toClose);
	console.log("*** pgVanished:", s.cancelled);
	for (const d of s.toClose) {
		console.log("TAB REMOVE 4", d);
		await browser.tabs.remove(d);
	}
	console.log("HERE");
	for (const d of s.cancelled) for (const s of d.sources) {
		console.log(s);
		console.log("background.ts: send optionsPageVanished");
		await browser.tabs.sendMessage(
			s, { method: "optionsPageVanished", isUrl: isUrl(d.pubKey), clientUrl: d.pubKey });
	}

	const sc0 = s.cancelled[0]?.sources[0];
	if (sc0 !== undefined) browser.tabs.update(sc0, { active: true });

	const ots = [...(await otbs.keyInputTabs())]
		.filter(([key]) => key !== "browser")
		.map(([, value]) => value);
}

const ports = new Map();

function
ensurePort(tabId: number)
{
	let port = ports.get(tabId);
	if (port) return port;
	port = browser.tabs.connect(tabId);
	setPort(tabId, port);
	return port;
}

browser.runtime.onConnect.addListener(port => {
	const tabId = port.sender?.tab?.id;
	if (tabId === undefined) return;
	setPort(tabId, port);
});

function
setPort(tabId: number, port: browser.runtime.Port)
{
	ports.set(tabId, port);
	port.onDisconnect.addListener(() => {
		if (ports.get(tabId) === port) ports.delete(tabId);
	});
}

function
backgroundError(msg: string)
{
	new Error(`background.ts: ${msg}`);
}

async function
getOptionsTabTag(tid: number): Promise<OptionsTabTag | null>
{
	const id = await otbs.key(tid);
	if (id === null) return null;
	else return optionsTabTag(id);
}

type GenerateMessage =
	| { method: "generate", password: Uint8Array }
	| { method: "import", secretKey: Bech32.Bech32 }
	| { method: "importNew", secretKey: string }
	| { method: "importPassword",
		secretKey: Bech32.Bech32, password: Uint8Array }
	| { method: "importPasswordNsec",
		secretKey: Bech32.Bech32, password: Uint8Array }

browser.runtime.onConnect.addListener(async p => {
	console.log("background.ts: onConnect:", p);
	if (p.sender?.tab?.id === undefined) throw new Error("bad38");
	const id = await otbs.key(p.sender.tab.id);
	if (!id) throw new Error("bad39");
	const ostt = optionsStates.get(id);
	if (!ostt) throw new Error("bad40");
	console.log(id);
	console.log(ostt);
	console.log(ostt.optionsObject());
	console.log(ostt.optionsObject().accountName);
	console.log(ostt.optionsObject().accountNameImport);
	p.onMessage.addListener(async m => {
		const m2 = m as GenerateMessage;
		switch (m2.method) {
			case "generate":
				// FOR DEVELOPMENT. REMOVE IT!
				// console.log("background.ts: port:", m2.password);
				const esk = await EncryptedSecretKey.generate(
					ostt.optionsObject().accountName,
					m2.password );
				DB.addKeyPair(esk.toObject_563e7e39d4());
				if (ostt.doesClientUuidExist())
					ostt.setCurrentKeyOptions(await DB.getPublicKeyOptions2(ostt.clientUuid()));
				p.postMessage({ method: "generateDone" });
				p.disconnect();
				browser.runtime.sendMessage({
					class: "Options",
					direction: "signal",
					method: "update" });
				break;
			case "import":
				// FOR DEVELOPMENT. REMOVE IT!
				console.log("background: ON CONNECT: IMPORT:", m2.secretKey);
				const it = await browser.tabs.create({
					active: false,
					url: browser.runtime.getURL(
						"inputNcryptsec.html?" +
						"accountName=" + encodeURIComponent("foobar") +
						"&publicKey=" + encodeURIComponent("barbaz") ) });
				if (it.id === undefined) throw new Error("bad");
				if (p.sender?.tab?.id === undefined) throw new Error("bad");
				const use = await stbs.assign(
					await sha256hash(m2.secretKey.dp), p.sender.tab.id, it.id );
				ncryptsecs.set(await sha256hash(m2.secretKey.dp), m2.secretKey.dp);
				if (use !== it.id) await browser.tabs.remove(it.id);
				await browser.tabs.update(use, { active: true });
//				const port = browser.tabs.connect(it.id, { name: "readPassword_import" });
				break;
			case "importNew":
				console.log("background: ON CONNECT: IMPORT NEW:", m2.secretKey);
				if (p.sender?.tab?.id === undefined) throw new Error("bad");

				console.log("background.ts: IMPORT NEW: hrp =",
					m2.secretKey);

				if (m2.secretKey === "ncryptsec") ostt.importPasswordMode();
				if (m2.secretKey === "nsec") ostt.importPasswordNsecMode();
				/*
				browser.tabs.sendMessage(p.sender?.tab?.id, {
				*/
				browser.runtime.sendMessage({
					class: "Options",
					direction: "signal",
					method: "update" });
				break;
			case "importPassword": {
				console.log(
					"background: ON CONNECT: IMPORT PASSWORD:",
					m2.secretKey, m2.password );
				try {
					const esk = await EncryptedSecretKey.fromCryptsec(
						ostt.optionsObject().accountNameImport,
						m2.secretKey.dp, m2.password );
					console.log(
						"background.ts: IMPORT PASSWORD:",
						esk );
					await DB.addKeyPair(esk.toObject_563e7e39d4());
					ostt.accountListMode();
					browser.runtime.sendMessage({
						class: "Options",
						direction: "signal",
						method: "update" });
				}
				catch (e) {
					console.log("IMPORT PASSWORD ERROR:", e);
					if (e instanceof DB.KeyAlreadyExistsError)
						ostt.setImportPasswordKeyExistError(true);
					else ostt.setImportPasswordError(true);
					browser.runtime.sendMessage({
						class: "Options",
						direction: "signal",
						method: "update" });
				}
				break;
			}
			case "importPasswordNsec": {
				const esk = await EncryptedSecretKey.fromSec(
					ostt.optionsObject().accountNameImport,
					m2.secretKey.dp, m2.password, 0 );
				try {
					await DB.addKeyPair(esk.toObject_563e7e39d4());
					ostt.accountListMode();
				}
				catch (e) {
					ostt.setImportPasswordNsecKeyExistError(true);
				}
				browser.runtime.sendMessage({
					class: "Options",
					direction: "signal",
					method: "update" });
				break;
			}
		}
	});
});

async function
sha256hash(d: Uint8Array): Promise<string>
{
	const buffer = new ArrayBuffer(d.byteLength);
	new Uint8Array(buffer).set(d);
	const hash: Uint8Array =
		new Uint8Array(await crypto.subtle.digest("SHA-256", buffer));
	return Array.from(hash)
		.map(b => b.toString(16).padStart(2, "0"))
		.join("");

}

async function
checkUrlPattern(s: browser.runtime.MessageSender): Promise<ClientResult>
{
	const ostt = await optionsStateFromSender(s);
	const r = ostt.checkUrlPattern();
	if (isError(r)) return InvalidUrlPattern;
	else return ClientSuccess
}

async function
isClientMatched(s: browser.runtime.MessageSender): Promise<ClientResult>
{
	if (s.tab?.id === undefined) throw new Error("bad1");
	const mid = await otbs.key(s.tab.id);
	if (mid === null) throw new Error("bad31");
	const tag = optionsTabTag(mid);
	if (tag.openType !== "url") return ClientSuccess;

	const ostt = await optionsStateFromSender(s);
	const url = await otbs.key(s.tab.id);
	if (url === null) throw new Error("badB");
	if (checkClient(ostt.urlPattern(), url)) return ClientSuccess;
	else return UrlPatternMismatch;
}

async function
applyClient(s: browser.runtime.MessageSender): Promise<OptionsObject>
{
	console.log("APPLY CLIENT: begin");
			const ostt = await optionsStateFromSender(s);
//			await DB.putClient(ostt.makeClient());
			await DB.putProfile(ostt.getProfile());
			ostt.setClientSummaries(await DB.getClientSummaries());
			browser.runtime.sendMessage({
				class: "Options", direction: "signal",
				method: "update" });
			broadcast({ method: "clientChanged" });
			return ostt.optionsObject();
}

async function
clientSubmitted(s: browser.runtime.MessageSender)
{
	console.log("background: clientSubmited");
	if (s.tab?.id === undefined) throw new Error("bad30");
	const mid = await otbs.key(s.tab.id);
	if (mid === null) throw new Error("bad31");
	const tag = optionsTabTag(mid);
	console.log("background.ts: clientSubmited: tag =", tag);
	if (tag.openType !== "url") return;
	const ostt = await optionsStateFromSender(s);

	const sts = await otbs.complete(mid, s.tab.id);
	for (const st of sts)
		await browser.tabs.sendMessage(st, {
			method: "clientReady", clientUrl: mid });
	const st0 = sts[0]
	if (st0 !== undefined)
		await browser.tabs.update(st0, { active: true });
	if (s.tab.id === undefined) throw new Error("bad32");
	await browser.tabs.remove(s.tab.id);
	return;
}

async function
download(flnm: string, cnt: string): Promise<void>
{
	console.log("background.ts: download BEGIN");
	const blob = new Blob([cnt], { type: "text/plain" });
	const url = URL.createObjectURL(blob);

	let downloadId: number | undefined;
	let state: "complete" | "interrupted" | undefined;

	const { promise: pr, resolve: rs, reject: rj } =
		Promise.withResolvers();

	const listener = (delta: browser.downloads._OnChangedDownloadDelta) => {
		if (delta.id !== downloadId) return;

		if (delta.state?.current === "complete") {
			state = "complete";
			rs(undefined);
		} else if (delta.state?.current === "interrupted") {
			state = "interrupted";
			rj(new Error("Download interrupted"));
		}
	};

	browser.downloads.onChanged.addListener(listener);

	console.log("background.ts: download: before try");

	try {
		downloadId = await browser.downloads.download({
//			url, filename: flnm, saveAs: true });
			url, filename: flnm, saveAs: false });

		console.log("background.ts: after browser.downloads.download");

		const [item] = await browser.downloads.search({ id: downloadId });

		console.log("background.ts: after browser.downloads.search");

		if (item?.state === "complete") {
			state = "complete";
			rs(undefined);
		} else if (item?.state === "interrupted") {
			state = "interrupted";
			rj(new Error("Download interrupted"));
		}

		if (state === undefined) await pr;
	}
	catch (e) {
		console.log("background.ts: download: catch:", e);
	}
	finally {
		console.log("background.ts: download: finally");
		browser.downloads.onChanged.removeListener(listener);
		URL.revokeObjectURL(url);
	}
	console.log("background.ts: download END");
}

function
findOptionsStateByAccountPublicKey(accountPublicKey: Uint8Array): string | undefined
{
	const ret = Array.from(optionsStates.entries())
		.find(([_, ostt]) => {
			console.log(
				"background.ts: findOptionsStateByAccountPublicKey:",
				ostt.accountPublicKey()
			);
			return equalBytes(ostt.accountPublicKey(), accountPublicKey);
		});
	return ret ? ret[0] : undefined;
}

function
equalBytes(a: Uint8Array | null, b: Uint8Array): boolean
{
	return a !== null &&
		a.length === b.length &&
		a.every((value, i) => value === b[i]);
}

async function
isLogoutDisabled(account: KeyWithName): Promise<boolean>
{
	return !await SymmetricKeyCache.get(hex(account.publicKey));
}

async function
setAccountList(ostt: OptionsState): Promise<void>
{
	const accl = await DB.getPublicKeysWithNames()
	console.log("background.ts: OPTIONS BEGIN: Accounts:", accl);
	const naccl = await Promise.all(
		accl.map(async account => ({
			...account,
			logoutDisabled: await isLogoutDisabled(account)
		})));
	console.log("background.ts: OPTIONS BEGIN: NEW Accounts: naccl");
	ostt.setAccountList(naccl);
}

async function
setAccountListToAll(): Promise<void>
{
	for (const ostt of optionsStates.values())
		await setAccountList(ostt);
}

async function
openOptionsInTab()
{
			console.log("background: openOptionsInTab");
			const ot2 = await browser.tabs.create({
				active: false,
				url: browser.runtime.getURL("options.html")
			});
			if (ot2.id === undefined) throw new Error("bad25");
			const use = await otbs.assign("tab", null, ot2.id)
			if (use !== ot2.id) {
				await browser.tabs.remove(ot2.id);
			}
			await browser.tabs.update(use, { active: true });
			return;
}


async function
openOptionsByUrl(url: string, stid : number | null)
{
				const ot = await browser.tabs.create({
					active: false,
					url: browser.runtime.getURL("options.html")
				});
				console.log(ot);
				console.log("getPublicKey", url, stid, ot.id)
				if (!ot.id) throw new Error("bad28");
				const use = await otbs.assign(url, stid, ot.id);
				if (use != ot.id) await browser.tabs.remove(ot.id);
				await browser.tabs.update(use, { active: true });
}

async function
openOptionsByUuid(uuid: string, stid: number | null)
{
				const ot = await browser.tabs.create({
					active: false,
					url: browser.runtime.getURL(
						"options.html" ) });
				if (!ot.id) throw new Error("bad20");
				const use = await otbs.assign(uuid, stid, ot.id)
				console.log("openSettings:", use);
				if (!ot) throw new Error("bad21");
				if (!ot.id) throw new Error("bad22");
				if (use === undefined) throw new Error("bad23");
				if (use !== ot.id) {
					await browser.tabs.remove(ot.id);
				}
				await browser.tabs.update(use, { active: true });
}

async function
openOptionsSet(stid: number | null)
{
				const ot = await browser.tabs.create({
					active: false,
					url: browser.runtime.getURL(
						"options.html")
				});
				if (!ot.id) throw new Error("bad17");
				const use = await otbs.assign("set", stid, ot.id)
				console.log("openSettings:", use);
				if (!ot) throw new Error("bad21");
				if (!ot.id) throw new Error("bad22");
				if (use === undefined) throw new Error("bad23");
				if (use !== ot.id) {
					await browser.tabs.remove(ot.id);
				}
				await browser.tabs.update(use, { active: true });
}
