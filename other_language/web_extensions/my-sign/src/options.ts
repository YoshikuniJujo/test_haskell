// ========================================================================
// OPTIONS TS
// ========================================================================

// ------------------------------------------------------------------------
// IMPORT MODULES

import type { OptionsObject } from "./optionsObject.js";
import type {
	Client, ClientSummary, EditingClient,
	UUID, OptionsInputMessages, PublicKeyOption, Result,
	} from "./types.js";
import {
	defaultOptionsObject, newClientMode, selectOrToString
	} from "./optionsObject.js";
import {
	defaultEditingClient, uuid, fromUuid, uuidNull,
	isClientError, isInvalidUrlPattern, isUrlPatternMismatch,
	isError,
	accountToPublicKeyOption, permissionObjectToRadio,
	permissionValueToRadio } from "./types.js";
import { EncryptedSecretKey } from "./crypto/ncryptsec.js";
import * as Log from "./log.js"
import { getElement, scrollToBottom } from "./domTools.js";
import { toHex, fromHex } from "./tools.js";
import * as Bech32 from "./codec/bech32.js";

declare const __DEV__: boolean;

// ------------------------------------------------------------------------

const logOutput = getElement("#log-output");

browser.runtime.onMessage.addListener((m, s) => {
	console.log("options.js: onMessage:", m, s);
	if (m.class !== "Options" || m.direction !== "signal") return;
	switch(m.method) {
		case "logUpdated":
			(async () => {
				console.log("LOG OUTPUT BEGIN");
				logOutput.textContent = await Log.toString();
				scrollToBottom(logOutput);
				return; })();
		case "update": (async () => {
			console.log("options.ts: recieve UPDATE signal");
			const obj = await browser.runtime.sendMessage({
				class: "Options",
				direction: "request",
				method: "loadCommonState" });
			loadOptions(obj);
			return; })();
		default: return;
	}
});

// ------------------------------------------------------------------------

// ------------------------------------------------------------------------
// CONTENTS
//
// * GET ELEMENT
// * INITIALIZATION
// * ADD EVENT LISTENER
//	+ Client List
//	+ Client Detail
//	+ Account
//	+ Input Element
//	+ Client Set
//	+ Others
// * FOR DEVELOPMENT
// * TYPES
// * FUNCTIONS

// ------------------------------------------------------------------------
// GET ELEMENT

const logTest = getElement<HTMLButtonElement>("#log-test");

const clientsElm = getElement<HTMLElement>("#clients");
const newClient = getElement<HTMLElement>("#new-client");
const clientDetail = getElement<HTMLElement>("#client-detail");
const clientFormD = getElement<HTMLFormElement>("#client-form-d");
const clientFormDClientSettings = getElement<HTMLFormElement>(
	"#client-form-d-client-settings" );
const clientNameD = getElement<HTMLInputElement>("#client-name-d");
const urlPatternD = getElement<HTMLInputElement>("#url-pattern-d");
const usePriority = getElement<HTMLInputElement>("#use-priority");
const priorityLabel = getElement<HTMLElement>("#priority-label");
const priority = getElement<HTMLInputElement>("#priority");
const displayAccount = getElement<HTMLInputElement>("#display-account");
const accDisplaySettings = getElement<HTMLElement>("#account-display-settings");
const positionX = getElement<HTMLInputElement>("#position-x");
const positionY = getElement<HTMLInputElement>("#position-y");
const backgroundColor = getElement<HTMLInputElement>("#background-color");
const backgroundColor16 = getElement<HTMLInputElement>("#background-color-16");
const backgroundOpacity = getElement<HTMLInputElement>("#background-opacity");
const openSettingsByClick = getElement<HTMLInputElement>("#open-settings-by-click");
const currentKeyD = getElement<HTMLSelectElement>("#current-key-d");
const detailError = getElement<HTMLElement>("#detail-error");
const urlPatternNotMatchError = getElement<HTMLElement>("#url-pattern-not-match-error");

const deleteClient = getElement<HTMLElement>("#delete-client");
const applyEditClient = getElement<HTMLButtonElement>("#apply-client");
const cancelEditClient = getElement<HTMLButtonElement>("#cancel-edit-client");
const revert = getElement<HTMLButtonElement>("#revert");

const permissionSettingsExit =
	getElement<HTMLButtonElement>("#permission-settings-exit");

const permissionSettingsNext =
	getElement<HTMLButtonElement>("#permission-settings-next");

const form = getElement("#generate-form");
const accName = getElement<HTMLInputElement>("#account-name");
const password = getElement<HTMLInputElement>("#password");
const confirm = getElement<HTMLInputElement>("#password-confirm");
const showPassword = getElement<HTMLInputElement>("#show-password");
const passwordError = getElement<HTMLElement>("#password-error");
const optionsError = getElement("#options-error");
const useClientSet = getElement<HTMLInputElement>("#use-client-set");

const browserFooter = getElement<HTMLElement>("#browser-footer");
const openInTab = getElement<HTMLElement>("#open-in-tab");

const forDebug = getElement<HTMLElement>("#for-debug");
const resetDatabaseButton = getElement<HTMLInputElement>("#reset-database");

const selectSet = getElement<HTMLInputElement>("#select-set");
const setField = getElement<HTMLElement>("#set");
const notSetField = getElement<HTMLElement>("#not-set");
const selectOr = document.querySelectorAll<HTMLInputElement>(
	'input[name="select-or"]' );
const newSetForm = getElement<HTMLElement>("#new-set-form");
const newSetName = getElement<HTMLInputElement>("#new-set-name");
const newSet = getElement<HTMLInputElement>("#new-set");
const setList = getElement<HTMLElement>("#set-list");
const renameSetForm = getElement<HTMLElement>("#rename-set-form");
const renameSetName = getElement<HTMLInputElement>("#rename-set-name");

const profileSetErrorMessage =
	getElement<HTMLElement>("#profile-set-error-message");

const clientSettings = getElement<HTMLElement>("#client-settings");
const profileSettings = getElement<HTMLElement>("#profile-settings");
const editMode = getElement<HTMLElement>("#edit-mode");

const editModes =
	document.querySelectorAll<HTMLInputElement>(
		'input[name="edit-mode"]' );

const permissionSettings = getElement<HTMLElement>("#permission-settings");
const permissionSettingsField =
	getElement<HTMLElement>("#permission-settings-field");
const atLeastOnePermission = getElement<HTMLElement>("#at-least-one-permission");

const deleteClientConfirmation =
	getElement<HTMLElement>("#delete-client-confirmation");

const clientDeleteCancel =
	getElement<HTMLButtonElement>("#client-delete-cancel");

const clientDeleteOk = getElement<HTMLButtonElement>("#client-delete-ok");

const clientSettingsRevert = getElement<HTMLButtonElement>("#client-revert");
const clientSettingsApply = getElement<HTMLButtonElement>("#client-apply");
const clientSettingsCancel = getElement<HTMLButtonElement>("#client-cancel");

const accountList = getElement<HTMLElement>("#account-list");
const accountListArea = getElement<HTMLElement>("#account-list-area");
const newAccount = getElement<HTMLButtonElement>("#new-account");
const generateForm = getElement<HTMLElement>("#generate-form");
const generateFormExit = getElement<HTMLButtonElement>("#generate-form-exit");

const accountRadios =
	document.querySelectorAll<HTMLInputElement>(
		'input[name="account"]' );

const accountRename = getElement<HTMLElement>("#account-rename");
const accountRenameCancel = getElement<HTMLButtonElement>("#rename-cancel");
const accountRenameOk = getElement<HTMLButtonElement>("#rename-ok");

const accountRenamePublicKey = getElement<HTMLElement>("#public-key-for-rename");
const accountRenameName = getElement<HTMLInputElement>("#account-rename-name");

const accountExportForm = getElement<HTMLElement>("#account-export-form");
const accountExportTitle = getElement<HTMLElement>("#account-export-title");
const accountExportCancel = getElement<HTMLButtonElement>("#account-export-cancel");
const accountExportOk = getElement<HTMLButtonElement>("#account-export-ok");

const importButton = getElement<HTMLButtonElement>("#import-button");
const importForm = getElement<HTMLElement>("#import-form");
const accountNameImport = getElement<HTMLInputElement>("#account-name-import");
const secretKeyImport = getElement<HTMLInputElement>("#secret-key-import");
const showSecretKey = getElement<HTMLInputElement>("#show-secret-key");
const importButtonImport = getElement<HTMLButtonElement>("#import-button-import");
const importButtonImportNew = getElement<HTMLButtonElement>("#import-button-import-new");

const deleteForm = getElement<HTMLElement>("#delete-form");
const accountDeleteTitle = getElement<HTMLElement>("#account-delete-title");
const deleteCancel = getElement<HTMLButtonElement>("#delete-cancel");
const deleteError = getElement<HTMLElement>("#delete-error");
const deleteOk = getElement<HTMLButtonElement>("#delete-ok");

const importPasswordForm = getElement<HTMLElement>("#import-password-form");
const importPassword = getElement<HTMLInputElement>("#import-password");
const importPasswordShow = getElement<HTMLInputElement>("#import-password-show");
const importPasswordOk = getElement<HTMLButtonElement>("#import-password-ok");
const importPasswordError = getElement<HTMLElement>("#import-password-error");
const importPasswordKeyExistError = getElement<HTMLElement>(
	"#import-password-error-key-already-exists" );
const importPasswordNsecKeyExistError = getElement<HTMLElement>(
	"#import-password-error-key-already-exists-nsec" );

const importPasswordFormNsec = getElement<HTMLElement>("#import-password-form-nsec");
const importPasswordNsec = getElement<HTMLInputElement>("#import-password-nsec");
const importPasswordConfirmNsec = getElement<HTMLInputElement>("#import-password-confirm-nsec");
const importPasswordNsecShow = getElement<HTMLInputElement>("#import-password-nsec-show");
const passwordErrorNsec = getElement<HTMLElement>("#password-error-nsec");

const logs = getElement<HTMLElement>("#logs");
const logClear = getElement<HTMLButtonElement>("#log-clear");
const showLogs = getElement<HTMLInputElement>("#show-logs");

const copyMessage = getElement<HTMLElement>("#copyMessage");
const copyErrorMessage = getElement<HTMLElement>("#copyErrorMessage");

const nameForDelete = getElement<HTMLElement>("#name-for-delete");
const urlPatternForDelete = getElement<HTMLElement>("#url-pattern-for-delete");

const permissionClientName = getElement<HTMLElement>("#permission-client-name");
const permissionClientUrlPattern =
	getElement<HTMLElement>("#permission-client-url-pattern");

const profileClientName = getElement<HTMLElement>("#profile-client-name");
const profileClientUrlPattern =
	getElement<HTMLElement>("#profile-client-url-pattern");

const optionsCloseButtonWithHr = getElement<HTMLElement>("#options-close-with-hr");
const optionsCloseButton = getElement<HTMLButtonElement>("#options-close");

const toSettings = getElement<HTMLButtonElement>("#to-settings");

// ------------------------------------------------------------------------
// INITIALIZATION

(async () => {
	const obj = await browser.runtime.sendMessage({
		class: "Options", method: "optionsBegin" });
	console.log("FOOBAR", obj);
	await Log.write("options.ts: OPTIONS BEGIN");
	logOutput.textContent = await Log.toString();
	scrollToBottom(logOutput);
	await loadOptions(obj);

	// LOG WRITE
	browser.runtime.sendMessage({ method: "addLogTab" });
	logOutput.textContent = await Log.toString();
	scrollToBottom(logOutput); })();

if (__DEV__) forDebug.hidden = false;

// ------------------------------------------------------------------------
// ADD EVENT LISTENER

// Client List

newClient.addEventListener("click", async () => {
	const obj = await browser.runtime.sendMessage(
		{ class: "Options", method: "newClient" });
	await loadOptions(obj);
});

// Client Detail

editModes.forEach(radio => {
	radio.addEventListener('change', () => {
		if (!radio.checked) return;
		const mode = radio.value;
		sendMethodWithValueString("editModeChanged", mode);
	});
});

usePriority.addEventListener("change", async () => {
	const obj = await browser.runtime.sendMessage({
		class: "Options", method: "usePriorityChanged",
		checked: usePriority.checked });
	await loadOptions(obj); });

displayAccount.addEventListener("change", async () => {
	const obj = await browser.runtime.sendMessage({
		class: "Options", method: "displayAccountChanged",
		checked: displayAccount.checked });
	await loadOptions(obj); });

backgroundColor.addEventListener("input", async () => {
	const obj = await browser.runtime.sendMessage({
		class: "Options", method: "backgroundColorInput",
		value: backgroundColor.value });
	await loadOptions(obj); });

openSettingsByClick.addEventListener("change", async () => {
	const obj = await browser.runtime.sendMessage({
		class: "Options", method: "openSettingsByClickChanged",
		checked: openSettingsByClick.checked });
	loadOptions(obj);
});

clientFormDClientSettings.addEventListener("submit", async (e) => {
	e.preventDefault();
	if (!clientFormDClientSettings.reportValidity()) return;
	sendMethodAndLoadWithKind("clientOk", "ok");
});

deleteClient.addEventListener("click", async () => {
	const obj = await browser.runtime.sendMessage({
		class: "Options", method: "deleteClient" });
	await loadOptions(obj); });

applyEditClient.addEventListener("click", () => {
	if (!clientFormD.checkValidity()) {
		clientFormD.reportValidity(); return; }
	applyClient(false); });

cancelEditClient.addEventListener("click", () => {
	sendMethodAndLoad("clientListMode"); });

revert.addEventListener("click", () => {
	sendMethodAndLoad("revert"); });

permissionSettingsExit.addEventListener("click", () => {
	sendMethodAndLoad("clientListMode"); });

permissionSettingsField.addEventListener("submit", e => {
	e.preventDefault();
	sendMethodAndLoad("permissionSettingsNext"); });

document.addEventListener("keydown", event => {
	if (event.key === "Escape" && !clientDetail.hidden)
		cancelEditClient.click(); });

document.addEventListener("input", event => {
	sendMethodAndLoad("documentInput"); });

document.addEventListener("click", event => {
	sendMethodAndLoad("documentInput"); });

clientFormD.addEventListener("submit", async event => {
	event.preventDefault();
	const b = await applyClient(true);
});

async function
applyClient(isOk: boolean)
{
	const obj = await sendMethodWithBoolean("applyClient", isOk);
	loadOptions(obj);
}

// Account

showPassword.addEventListener("change", () => {
	const type = showPassword.checked ? "text" : "password";
	password.type = type; confirm.type = type; });

password.addEventListener("input", checkPassword);
confirm.addEventListener("input", checkPassword);

function
checkPassword()
{
	confirm.setCustomValidity(
		password.value === confirm.value
			? "" : "Passwords do not match." );
	if (password.value !== confirm.value) passwordError.hidden = false;
	else passwordError.hidden = true;
}

form.addEventListener("submit", async event => {
	event.preventDefault();
	const port = browser.runtime.connect();
	if (password.value !== confirm.value) {
		passwordError.hidden = false;
		confirm.setCustomValidity("Password do not match.");
		confirm.reportValidity(); return; }
	const pswd = encodePassword(password.value);
	try {	password.value = ""; confirm.value = "";
		port.postMessage({ method: "generate", password: pswd });
		port.onMessage.addListener(async m => {
			console.log("options.ts: GENERATE:", m);
			if (!isGenerateResponseMessage(m)) throw new Error("bad");
			switch (m.method) {
				case "generateDone":
					console.log("options.ts: generateDone");
					const obj = await browser.runtime.sendMessage({
						class: "Options",
						method: "optionsObject" });
					console.log("options.ts: GENERATE:", obj);
					await loadOptions(obj);
					break; } }); }
	finally { pswd.fill(0); }
	sendMethodAndLoad("currentKeyOptions");
});

type GenerateResponseMessage =
	| { method: "generateDone" }

function
isGenerateResponseMessage(m: unknown): m is GenerateResponseMessage {
	return typeof m === "object"
		&& m !== null
		&& "method" in m
		&& m.method === "generateDone";
}

// Input Element

type ValueElement = {
	addEventListener: HTMLElement["addEventListener"];
	value: string;
};

const inputElementList: [ValueElement, string][] = [
	[clientNameD, "clientNameInput"],
	[urlPatternD, "clientUrlPatternInput"],
	[backgroundColor16, "backgroundColorInput"],
	[currentKeyD, "currentKeyInput"],
	[accName, "accountNameInput"],
	[newSetName, "newSetNameInput"],
	[renameSetName, "renameSetNameInput"] ]

inputElementList.forEach(([e, m]) => {
	e.addEventListener("input", () => {
		browser.runtime.sendMessage({
			class: "Options", method: m, value: e.value }); }); });

const inputElementNumberList: [HTMLInputElement, string][] = [
	[priority, "priorityInput"],
	[positionX, "horizontalPositionInput"],
	[positionY, "verticalPositionInput"],
	[backgroundOpacity, "opacityInput"]
]

inputElementNumberList.forEach(([e, m]) => {
	e.addEventListener("input", () => {
		browser.runtime.sendMessage({
			class: "Options", method: m,
			value: e.valueAsNumber }); }); });

// Client Set

selectSet.addEventListener("click", async () => {
	const obj = await sendMethod("selectSetMode");
	if (obj !== undefined) await loadOptions(obj);
});

selectOr.forEach(r =>
	r.addEventListener("change", async () => {
		if(r.checked) {
			console.log("options.ts: selectOr: check", r.value);
			const obj = await sendMethod(r.value);
			await loadOptions(obj);
		}
	})
);

newSet.addEventListener("click", async () => {
	const obj = await sendMethod("newSet");
	loadOptions(obj);
});

// Others

logTest.addEventListener("click", async () => {
	await Log.write("options.ts: LOG TEST");
	logOutput.textContent = await Log.toString();
	scrollToBottom(logOutput);
});

useClientSet.addEventListener("change", async () => {
	const obj = await sendMethodChecked(
		"useClientSetChanged", useClientSet.checked );
	if (obj !== undefined) loadOptions(obj);
})

openInTab.addEventListener("click", () => {
	browser.runtime.sendMessage({ method: "openOptionsInTab" });
});

if (__DEV__)
	resetDatabaseButton.addEventListener("click", () => {
		browser.runtime.sendMessage({ method: "resetDatabase" });
	});

clientDeleteCancel.addEventListener("click", () => {
	sendMethodAndLoad("deleteClientCancel"); });

clientDeleteOk.addEventListener("click", () => {
	sendMethodAndLoad("deleteClientConfirmed");
});

clientSettingsRevert.addEventListener("click", () => {
	sendMethodAndLoad("clientSettingsRevert");
});

clientSettingsApply.addEventListener("click", () => {
	if (!clientFormDClientSettings.reportValidity()) return;
	sendMethodAndLoadWithKind("clientOk", "apply");
});

clientSettingsCancel.addEventListener("click", () => {
	sendMethodAndLoad("clientListMode");
});

newAccount.addEventListener("click", () => {
	sendMethodAndLoad("generateFormMode");
});

generateFormExit.addEventListener("click", () => {
	sendMethodAndLoad("accountListMode");
});

accountRadios.forEach(radio => {
	radio.addEventListener('change', async () => {
		if (!radio.checked) return;
		const mode = radio.value;
		console.log("options.ts: ACCOUNT RADIOS: FOR EACH:", mode);
		const obj = await sendMethodWithValueString("accountSettingsRadio", mode);
		loadOptions(obj);
	});
});

accountRenameCancel.addEventListener("click", () => {
	sendMethodAndLoad("accountListMode");
});

accountRenameOk.addEventListener("click", () => {
	sendMethodAndLoad("accountRenameOk");
});

accountRename.addEventListener("submit", ev => {
	ev.preventDefault();
});

accountRenameName.addEventListener("input", () => {
	sendMethodAndLoadWithValueString(
		"accountRenameNameInput", accountRenameName.value );
});

accountExportCancel.addEventListener("click", () => {
	sendMethodAndLoad("accountExportCancelClicked");
});

accountExportOk.addEventListener("click", () => {
	sendMethodAndLoad("accountExportOkClicked");
});

importButton.addEventListener("click", () => {
	console.log("options.ts: IMPORT BUTTON: CLICKED");
	sendMethodAndLoad("importButtonClicked");
});

accountNameImport.addEventListener("input", () => {
	sendMethodAndLoadWithValueString("accountNameImportInput", accountNameImport.value);
});

showSecretKey.addEventListener("change", () => {
	console.log("options.ts: SHOW SECRET KEY: CHANGED");
	sendMethodAndLoadWithBoolean("showSecretKeyChanged", showSecretKey.checked);
});


importForm.addEventListener("submit", event => {
	event.preventDefault();
	console.log("options.ts: IMPORT FORM: SUBMIT");
	const port = browser.runtime.connect();
	console.log("options.ts: IMPORT FORM: port =", port);
	const sk = Bech32.decode(secretKeyImport.value);
	secretKeyImport.value = "";
	try {
		port.postMessage({ method: "import", secretKey: sk }); }
	finally {
		sk.dp.fill(0);
	}
});

/*
importButtonImport.addEventListener("click", () => {
	// FOR DEBUG. REMOVE IT!!
	console.log("options.ts: IMPORT BUTTON IMPORT: CLICK");
});
*/

importButtonImportNew.addEventListener("click", () => {
	console.log("optionnnnns.ts: IMPORT BUTTON NEW");
	const port = browser.runtime.connect();
	const sk = Bech32.decode(secretKeyImport.value);
	sk.dp.fill(0);
//	secretKeyImport.value = "";
	try {
		port.postMessage({ method: "importNew", secretKey: sk.hrp });
	}
	finally {
		sk.dp.fill(0);
	}
});

deleteCancel.addEventListener("click", () => {
	sendMethodAndLoad("deleteCancelClicked");
});

deleteOk.addEventListener("click", () => {
	sendMethodAndLoad("deleteOkClicked");
});

importPasswordShow.addEventListener("change", () => {
	sendMethodAndLoadWithBoolean(
		"importPasswordShowChanged", importPasswordShow.checked );
});

importPasswordForm.addEventListener("submit", event => {
	event.preventDefault();
	const port = browser.runtime.connect();
	// FOR DEBUG DELETE IT!!!
	console.log(
		"options.ts: IMPORT PASSWORD FORM LISTENER: secretKeyImport.value =",
		secretKeyImport.value);
	const sk = Bech32.decode(secretKeyImport.value);
	secretKeyImport.value = "";
	const pwd = encodePassword(importPassword.value);
	importPassword.value = "";
	try {
		port.postMessage({
			method: "importPassword",
			secretKey: sk,
			password: pwd }); }
	finally {
		sk.dp.fill(0); pwd.fill(0); }
	// sendMethodAndLoad("importPasswordOkClicked");
});

importPasswordNsec.addEventListener("input", checkPasswordNsec);
importPasswordConfirmNsec.addEventListener("input", checkPasswordNsec);

importPasswordNsecShow.addEventListener("change", () => {
	sendMethodAndLoadWithBoolean(
		"importPasswordNsecShowChanged",
		importPasswordNsecShow.checked );
});

function
checkPasswordNsec()
{
	importPasswordConfirmNsec.setCustomValidity(
		importPasswordNsec.value === importPasswordConfirmNsec.value
			? "" : "Passwords do not match." );
	if (importPasswordNsec.value !== importPasswordConfirmNsec.value)
		passwordErrorNsec.hidden = false;
	else passwordErrorNsec.hidden = true;
}

importPasswordFormNsec.addEventListener("submit", ev => {
	ev.preventDefault()
	if (importPasswordNsec.value !== importPasswordConfirmNsec.value) {
		passwordErrorNsec.hidden = false;
		importPasswordConfirmNsec.setCustomValidity("Password do not match.");
		importPasswordConfirmNsec.reportValidity(); return; }
	const sk = Bech32.decode(secretKeyImport.value);
	secretKeyImport.value = "";
	const pwd = new TextEncoder().encode(importPasswordNsec.value.normalize("NFKC"));
	importPasswordNsec.value = "";
	console.log("options.ts: IMPORT PASSWORD FORM NSEC: SUBMIT:", sk, pwd)
	try {
		const port = browser.runtime.connect();
		port.postMessage({
			method: "importPasswordNsec",
			secretKey: sk,
			password: pwd }); }
	finally {
		sk.dp.fill(0); pwd.fill(0); }
});

logClear.addEventListener("click", () => {
	sendMethodAndLoad("logClear");
});

showLogs.addEventListener("change", () => {
	sendMethodAndLoadWithBoolean("showLogsChanged", showLogs.checked);
});

optionsCloseButton.addEventListener("click", () => {
	sendMethod("close");
});

toSettings.addEventListener("click", () => {
	sendMethodAndLoad("toSettings");
});

// ------------------------------------------------------------------------
// TYPES

type InputMessages = OptionsInputMessages<OptionsObject>;

type ClientDetail = {
	uuid: UUID;
	name: string;
	urlPattern: string;
	publicKey: string | null;
	publicKeyOptions: PublicKeyOption[];
	usePriority: boolean;
	priority: number | null;
	priorityLabelHidden: boolean;
	displayAccount: boolean;
	accountDisplaySettingsHidden: boolean;
	positionX: number;
	positionY: number;
	backgroundColor: string;
	backgroundColor16: string;
	backgroundOpacity: number;
	openSettingsByClick: boolean;
}

// ------------------------------------------------------------------------
// FUNCTIONS

function
loadOptions(obj: OptionsObject)
{
	accName.value = obj.accountName;

	clientsElm.hidden = obj.clientsHidden;
	newClient.hidden = obj.newClientButtonHidden;
	deleteClient.hidden = obj.deleteClientButtonHidden;
	clientDetail.hidden = obj.clientDetailHidden;

	revert.hidden = obj.revertButtonHidden;
	applyEditClient.hidden = obj.applyButtonHidden;
	cancelEditClient.hidden = obj.cancelButtonHidden;

	loadClientsFromSummaries(obj.clients);

	const cd = optionsObjectToClientDetail(obj);
	if (cd) clientDetailToForm(cd);

	browserFooter.hidden = obj.openInTabButtonHidden;
	optionsError.textContent = obj.optionsError;
	useClientSet.checked = obj.useClientSet;
	selectSet.hidden = !obj.useClientSet;

	setField.hidden = !obj.selectSetMode;
	notSetField.hidden = obj.selectSetMode;

	console.log("options.ts: loadOptions(): obj.selectSetOr = ", obj.selectSetOr);
	const selectSetOr = getElement<HTMLInputElement>(
		"#" + selectOrToString(obj.selectSetOr) );
	if (selectSetOr === null) throw new Error("bad");
	selectSetOr.checked = true;
	console.log("options.ts: SELECT OR:", selectOrToString(obj.selectSetOr));
	newSetForm.hidden = selectOrToString(obj.selectSetOr) !== "select-and-edit"

	renameSetForm.hidden = selectOrToString(obj.selectSetOr) !== "rename-set"

	profileSetErrorMessage.textContent = obj.profileSetErrorMessage;

	setList.replaceChildren();
	for (const st of obj.clientSetList) {
		console.log("options.ts: loadOptions: SET:", st.uuid);
		console.log("options.ts: loadOptions: CURRENT SET:", obj.currentSetUuid);
		const row = document.createElement("button");
		row.className = "set";
		row.textContent = st.name;
		row.classList.toggle("inactive", st.uuid !== obj.currentSetUuid);
		row.addEventListener("click", async () => {
			console.log("options.ts: set clicked:", st);
			const obj = await browser.runtime.sendMessage({
				class: "Options",
				method: "selectSet",
				value: st.uuid });
			loadOptions(obj);
		});
		setList.append(row);
	}

	newSetName.value = obj.newSetName;
	renameSetName.value = obj.renameSetName;

	detailError.hidden = obj.detailErrorHidden;
	urlPatternNotMatchError.hidden = obj.urlPatternNotMatchErrorHidden;

	clientSettings.hidden = obj.clientSettingsHidden;
	deleteClientConfirmation.hidden = obj.deleteClientConfirmationHidden;
	permissionSettingsField.hidden = obj.permissionSettingsHidden;
	profileSettings.hidden = obj.profileSettingsHidden;
	editMode.hidden = obj.editModeHidden;

	console.log("options.ts: LOAD OPTIONS: permissions =", obj.clientPermissions);
	permissionSettings.replaceChildren();
	for (const [pk, p] of Object.entries(obj.clientPermissions)) {
		console.log("options.ts: loadOptions: p =", p);
		const accnm = p.accountName;
		const row = document.createElement("div");
		console.log("options.ts: loadOptions: PUBLIC KEY OPTION:", accnm);
		row.classList.add("permission");
		row.classList.add("permission-row");
		const accountName = document.createElement("span");
		accountName.className = "account-name";
		accountName.textContent = publicKeyToString(
			fromHex(pk), accnm );
		accountName.title = publicKeyToStringFull(fromHex(pk), accnm);
//		accountName.title = accountName.textContent;
		row.append(accountName);
			/*
		row.textContent = publicKeyToString(
			p.permission.publicKey, accnm );
			*/
		console.log(
			"options.ts: loadOptions: p.permission.publicKey:", pk);
		const rs = mkRadioGroup(
			pk,
			permissionValueToRadio(p),
			[	{ value: "none", label: "None" },
				{ value: "publicKey", label: "Get Public Key" },
				{ value: "sign", label: "+ Sign" } ],
			async value => {
				const obj = await browser.runtime.sendMessage({
					class: "Options",
					method: "permissionChanged",
					publicKey: fromHex(pk),
					value });
				await loadOptions(obj);

			}
		);
		rs.classList.add("radio-group");
		row.append(rs);
		permissionSettings.append(row);
	}

	permissionSettingsExit.hidden = obj.permissionSettingsExitHidden;
	atLeastOnePermission.hidden = obj.atLeastOnePermissionHidden;

	deleteClient.hidden = obj.clientDeleteHidden;
	clientSettingsRevert.hidden = obj.clientRevertHidden;
	clientSettingsApply.hidden = obj.clientApplyHidden;
	clientSettingsCancel.hidden = obj.clientCancelHidden;

	accountList.hidden = obj.accountListHidden;
	generateForm.hidden = obj.generateFormHidden;

	accountListArea.textContent = ""

	console.log("options.ts: LOAD OPTIONS: accountList =", obj.accountList);
	for (const acc of obj.accountList) {
		const div = document.createElement("div");
		div.style.display = "flex";
		div.style.alignItems = "center";
		div.style.justifyContent = "flex-start";
		div.style.gap = "8px";

		const row = document.createElement("button");
		row.textContent = publicKeyToString(acc.publicKey, acc.name); // Bech32.encode("npub", acc.publicKey);
		row.title = publicKeyToStringFull(acc.publicKey, acc.name);
		row.className = "account";
		row.addEventListener("click", async () => {
			console.log("CLICKED:", acc);
			const obj = await browser.runtime.sendMessage({
				class: "Options",
				method: "accountClicked",
				name: acc.name,
				publicKey: acc.publicKey });
			loadOptions(obj);
		});

		const logout = document.createElement("button");
		logout.textContent = "Log OUt";
		logout.disabled = acc.logoutDisabled;
		logout.style.whiteSpace = "nowrap";
		logout.addEventListener("click", async () => {
			console.log("LOG OUT BUTTON CLICKED:", acc.publicKey);
			const obj = await browser.runtime.sendMessage({
				class: "Options",
				method: "logoutButtonClicked",
				publicKey: acc.publicKey });
			loadOptions(obj);
		});

		div.append(row, logout);

		accountListArea.append(div);
	}

	const accountRadioSelected = getElement<HTMLInputElement>(
		"#" + obj.accountSettingsRadio);
	if (accountRadioSelected === null) throw new Error("bad");
	accountRadioSelected.checked = true;

	accountRename.hidden = obj.accountRenameHidden;
	if (obj.accountPublicKey === null) accountRenamePublicKey.textContent = "";
	else accountRenamePublicKey.textContent =
		Bech32.encode("npub", obj.accountPublicKey);
	accountRenameName.value = obj.accountRenameName;

	accountExportForm.hidden = obj.accountExportFormHidden;
	if (obj.accountExportPublicKey)
		accountExportTitle.textContent =
			obj.accountExportName + " " +
			Bech32.encode("npub", obj.accountExportPublicKey);

	importForm.hidden = obj.importFormHidden;
	accountNameImport.value = obj.accountNameImport;
	secretKeyImport.type = obj.showSecretKey ? "text" : "password";
	showSecretKey.checked = obj.showSecretKey;

	deleteForm.hidden = obj.deleteFormHidden;
	if (obj.accountDeletePublicKey)
		accountDeleteTitle.textContent =
			obj.accountDeleteName + " " +
			Bech32.encode("npub", obj.accountDeletePublicKey);
	deleteError.hidden = obj.deleteErrorHidden;

	importPasswordForm.hidden = obj.importPasswordFormHidden;
	importPasswordFormNsec.hidden = obj.importPasswordFormNsecHidden;

	logs.hidden = obj.logsHidden;

	importPasswordNsec.type =
		obj.importNsecPasswordShow ? "text" : "password";
	importPasswordConfirmNsec.type =
		obj.importNsecPasswordShow ? "text" : "password";

	importPassword.type = obj.importPasswordShow ? "text" : "password";
	importPasswordError.hidden = !obj.importPasswordError;
	importPasswordKeyExistError.hidden = !obj.importPasswordKeyExistError;
	importPasswordNsecKeyExistError.hidden =
		!obj.importPasswordNsecKeyExistError;

	copyMessage.hidden = obj.copyMessageHidden;
	copyErrorMessage.hidden = obj.copyErrorMessageHidden;

	nameForDelete.textContent = obj.nameForDelete;
	urlPatternForDelete.textContent = obj.urlPatternForDelete;

	permissionClientName.textContent = obj.permissionClientName;
	permissionClientUrlPattern.textContent = obj.permissionClientUrlPattern;

	profileClientName.textContent = obj.profileClientName;
	profileClientUrlPattern.textContent = obj.profileClientUrlPattern;

	optionsCloseButtonWithHr.hidden = obj.optionsCloseButtonHidden;
}

function
mkRadioGroup(
	name: string,
	selectedValue: string,
	options: { value: string; label: string}[],
	onChange: (value: string) => void
): HTMLDivElement
{
	const div = document.createElement("div");

	for (const o of options) {
		const label = document.createElement("label");
		const radio = document.createElement("input");
		radio.type = "radio";
		radio.name = name;
		radio.value = o.value;
		radio.checked = o.value === selectedValue;

		radio.addEventListener("change", () => {
			if (radio.checked) onChange(radio.value);
		});

		label.append(radio, o.label);
		div.append(label); }

	return div;
}

let popoverTimer: ReturnType<typeof setTimeout> | undefined;

function
loadClientsFromSummaries(clientSummaries: ClientSummary[])
{

	clientsElm.replaceChildren();

	for (const client of clientSummaries) {
		const row = document.createElement("button");
		row.className = "client";
		row.id = client.uuid.value;
		row.dataset.name = client.name;
		row.dataset.urlPattern = client.urlPattern;
		row.textContent = client.name + " " + client.urlPattern;

		row.addEventListener("click", async () => {
			const obj = await browser.runtime.sendMessage({
				class: "Options",
				method: "openClientDetail",
				value: client.uuid });
			if (obj) loadOptions(obj);
			else {
				console.log("CLIENT ALREADY OPEN");
				if (popoverTimer !== undefined)
					clearTimeout(popoverTimer);
				const msg = getElement<HTMLElement>("#client-is-already-open");
				msg.showPopover()
				popoverTimer = setTimeout(() => {
					msg.hidePopover();
				}, 5000);
			}
		});
		clientsElm.append(row);
	}
}

function
clientDetailToForm(cd: ClientDetail): void
{
	clientDetail.dataset.clientUuid = fromUuid(cd.uuid);
	clientNameD.value = cd.name;
	urlPatternD.value = cd.urlPattern;
	loadPublicKeyFrom(cd.publicKeyOptions);
	currentKeyD.value = cd.publicKey ?? "";
	usePriority.checked = cd.usePriority;
	priority.valueAsNumber = cd.priority ?? 100;
	priorityLabel.hidden = cd.priorityLabelHidden;
	displayAccount.checked = cd.displayAccount;
	accDisplaySettings.hidden = cd.accountDisplaySettingsHidden;
	positionX.valueAsNumber = cd.positionX;
	positionY.valueAsNumber = cd.positionY;
	backgroundColor.value = cd.backgroundColor;
	backgroundColor16.value = cd.backgroundColor16;
	backgroundOpacity.valueAsNumber = cd.backgroundOpacity;
	openSettingsByClick.checked = cd.openSettingsByClick;
}

function
optionsObjectToClientDetail(obj: OptionsObject): ClientDetail | null
{
	if (!obj.clientUuid) return null;
	return {
		uuid: obj.clientUuid,
		name: obj.clientName,
		urlPattern: obj.urlPattern,
		publicKey: obj.currentKey,
		publicKeyOptions: obj.currentKeyOptions,
		usePriority: obj.usePriority,
		priority: obj.priority,
		priorityLabelHidden: !obj.usePriority,
		displayAccount: obj.displayAccount,
		accountDisplaySettingsHidden: !obj.displayAccount,
		positionX: obj.positionX,
		positionY: obj.positionY,
		backgroundColor: obj.backgroundColor,
		backgroundColor16: obj.backgroundColor,
		backgroundOpacity: obj.backgroundOpacity,
		openSettingsByClick: obj.openSettingsByClick
	};
}

function
loadPublicKeyFrom(pkos: PublicKeyOption[])
{
	currentKeyD.replaceChildren();
	for (const pk of pkos) {
		const option = document.createElement("option");
		const hex = pk.publicKey;
		option.value = hex;
		option.dataset.name = pk.name;

		const npub = Bech32.encode("npub", fromHex(pk.publicKey));
		option.textContent = publicKeyToString(fromHex(pk.publicKey), pk.name);
		option.title = publicKeyToStringFull(fromHex(pk.publicKey), pk.name);
		currentKeyD.append(option);
	}
}

function
publicKeyToString(pk: Uint8Array, nm: string): string
{
	const npub = Bech32.encode("npub", pk);
	return nm + " " + npub.slice(0, 21) + "..." + npub.slice(-6);
}

function
publicKeyToStringFull(pk: Uint8Array, nm: string): string
{
	const npub = Bech32.encode("npub", pk);
	return nm + " " + npub;
}

function
encodePassword(pswd: string): Uint8Array
{
	return new TextEncoder().encode(pswd.normalize("NFKC"));
}

function
sendMethod(mtd: string)
{
	return browser.runtime.sendMessage({ class: "Options", method: mtd });
}

function
sendMethodWithBoolean(mtd: string, b: boolean)
{
	return browser.runtime.sendMessage({
		class: "Options", method: mtd, boolean: b });
}

function
sendMethodWithValueString(mtd: string, v: string)
{
	return browser.runtime.sendMessage({
		class: "Options", method: mtd, value: v });
}

function
sendMethodWithValueObject(mtd: string, v: object)
{
	return browser.runtime.sendMessage({
		class: "Options", method: mtd, value: v });
}

function
sendMethodChecked(mtd: string, ckd: boolean): Promise<OptionsObject | undefined>
{
	return browser.runtime.sendMessage({
		class: "Options", method: mtd, checked: ckd });
}

async function
sendMethodAndLoad(mtd: string)
{
	await loadOptions(await sendMethod(mtd));
}

async function
sendMethodAndLoadWithKind(mtd: string, knd: string)
{
	await loadOptions(await browser.runtime.sendMessage({
		class: "Options",
		method: mtd,
		kind: knd }));
}

async function
sendMethodAndLoadWithValueString(mtd: string, v: string)
{
	await loadOptions(await sendMethodWithValueString(mtd, v));
}

async function
sendMethodAndLoadWithBoolean(mtd: string, b: boolean)
{
	await loadOptions(await sendMethodWithBoolean(mtd, b));
}

async function
sendMethodAndLoadWithValueObject(mtd: string, v: object)
{
	await loadOptions(await sendMethodWithValueObject(mtd, v));
}
