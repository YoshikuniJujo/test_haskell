import { addToArrayMap, forEachValues } from "./mapArray.js"
import { isErr } from "./types.js"

console.log("content.ts begin");

document.documentElement.style.border = "5px solid green";

const style = document.createElement("style");
style.textContent = `
.account-display {
	opacity: var(--opacity);
}

.account-display.clickable:hover {
	opacity: var(--hover-opacity);
}
`;
document.head.append(style);

const div = document.createElement("div");

type AccountDisplayInfo = {
	name: string,
	publicKey: string,
	backgroundColor: Color,
	backgroundOpacity: number,
	positionX: number, positionY: number,
	openSettingsByClick: boolean
}

type Color = { red: number, green: number, blue: number }

let account: AccountDisplayInfo | null = null;

console.log("content.ts: before (async () => {");

const ready = (async () => {
	console.log("content.ts: before contentStarted");
	await browser.runtime.sendMessage({
		class: "Account", method: "contentStarted" });

	console.log("content.ts: after contentStarted");

	div.className = "account-display";
	Object.assign(div.style, {
		position: "fixed",
		inset: "auto",
		margin: "0",
		padding: "8px 12px",
		background: "rgba(0, 128, 0, 0.5)",
		color: "white",
		whiteSpace: "nowrap"
//		whiteSpace: "pre-line"
	});

	console.log("content.ts: HERE");

	document.body.append(div);
	div.popover = "manual";
	div.showPopover();
	account = await browser.runtime.sendMessage({
		class: "Account", method: "accountInfo" });
	console.log("*** content.ts: account =", account);

	if (account !== null) {
		div.textContent = account.name + " " + account.publicKey.slice(0, 11) + "..." + account.publicKey.slice(-6);

		setAccountPosition(account);
		console.log(account.backgroundColor);
		const [r, g, b] = [
			account.backgroundColor.red,
			account.backgroundColor.green,
			account.backgroundColor.blue ]
		div.style.background = `rgb(${r} ${g} ${b})`;
		div.style.setProperty("--opacity", String(account.backgroundOpacity));
		div.style.setProperty("--hover-opacity", String(account.backgroundOpacity * 1.2));
		div.style.pointerEvents =
			account.openSettingsByClick ? "auto" : "none";
		div.classList.toggle(
			"clickable",
			account.openSettingsByClick);
		console.log(account.backgroundOpacity);
	} else {
		div.hidden = true; }
})();

const optionsError = document.createElement("div");
// optionsError.hidden = true;
optionsError.setAttribute("popover", "manual");

document.body.append(optionsError);
let popoverTimer: ReturnType<typeof setTimeout> | undefined;

function showPopover(msg: string): void {
//	if (popoverTimer !== undefined)
//		clearTimeout(popoverTimer);

	optionsError.textContent = msg;
	optionsError.showPopover();
//	optionsError.hidden = false;

//	popoverTimer = setTimeout(() => {
//		optionsError.hidePopover();
//		popoverTimer = undefined;
//	}, 5000);
}

console.log("content.ts: after (async () => { ... })();");

const error = document.createElement("div");
error.popover = "manual";
error.textContent = "Password input was canceled";

Object.assign(error.style, {
	color: "white",
	background: "rgba(220, 0, 0, 0.5)",
	padding: "0.7em 1.2em",
	border: "none",
	borderRadius: "0.3em",
	pointerEvents: "none",
	position: "fixed"
});

document.body.prepend(error);

document.addEventListener("input", () => error.hidePopover());


const requestsWaitingForPassword = new Map();
const waitingForClient = new Map();

const nostr = {

	getPublicKey()
	{
		return new window.Promise(async (rs, rj) => {
			try {

				const url = location.href;
				console.log("content.js:", url);

				await new Promise((rs, rj) => {
					addToArrayMap(
						waitingForClient, url,
						{ resolve: rs, reject: rj } );
					browser.runtime.sendMessage({
						class: "Options",
						method: "prepareClient", clientUrl: url });
				});

				const v = await browser.runtime.sendMessage({
					class: "Account", method: "publicKey", kind: "get"
				});
				if (isErr(v)) {
					rj(cloneInto(new Error(v.message), window));
					showPopover(v.message);
					return;
				}
				rs(v);
			}
			catch (e) { rj(cloneInto(e, window)); }
		});
	},

	signEvent(ev: object)
	{
		return new window.Promise(async (rs, rj) => {
			try {

				const url = location.href;
				await new Promise((rs, rj) => {
					addToArrayMap(
						waitingForClient, url,
						{ resolve: rs, reject: rj } );
					browser.runtime.sendMessage({
						class: "Options",
						method: "prepareClient", clientUrl: url });
				});

				const pbk = await browser.runtime.sendMessage({
					class: "Account", method: "publicKey", kind: "sign"
				});
				if (isErr(pbk)) {
					rj(cloneInto(new Error(pbk.message), window));
					showPopover(pbk.message);
					return;
				}
				await new Promise((rs, rj) => {
					addToArrayMap(
						requestsWaitingForPassword, pbk,
						{ resolve: rs, reject: rj } );
					console.log("signEvent: ", requestsWaitingForPassword);
					browser.runtime.sendMessage({
						class: "Account", method: "prepareSymmetricKey", pubKey: pbk });
				});
				const sig = await browser.runtime.sendMessage({
					class: "Account",
					method: "signEvent",
					pubKey: pbk,
					event: ev
				});
				rs(cloneInto(sig, window));
			}
			catch (e) { setTimeout(() => { rj(cloneInto(e, window)) }, 0); }
		});
	}
}

div.addEventListener("click", () => {
	console.log("DIV CLICKED");
	browser.runtime.sendMessage({
		class: "Options", method: "openSettings" });
});

type Message =
	| { method: "pswdReady", pubKey: string }
	| { method: "clientChanged" }
	| { method: "inputPageVanished", pubKey: string }
	| { method: "clientReady", clientUrl: string }
	| { method: "optionsPageVanished", isUrl: boolean, clientUrl: string }

type RequestWaitingForPassword = { resolve: () => void, reject: (err: Error) => void }

browser.runtime.onMessage.addListener(async (m: Message) => { switch (m.method) {
	case "pswdReady":
		console.log("content: pswdReady");
		console.log(m.pubKey);
		console.log(requestsWaitingForPassword);
		forEachValues(requestsWaitingForPassword,
			m.pubKey, (wtr: RequestWaitingForPassword) => wtr.resolve()); break;
	case "clientChanged":
		console.log("content: clientChanged");
		account = await browser.runtime.sendMessage({
			class: "Account", method: "accountInfo" });
		if (account === null) {
			div.hidePopover();
			div.hidden = true;
			break; }
		div.hidden = false;
		div.showPopover();
		div.textContent = account.name + " " + account.publicKey.slice(0, 15) + "...";

		console.log("clientChanged", account);
		setAccountPosition(account);
		console.log(account.backgroundColor);
		const [r, g, b] = [
			account.backgroundColor.red,
			account.backgroundColor.green,
			account.backgroundColor.blue ]
		div.style.background = `rgb(${r} ${g} ${b})`;
		div.style.setProperty("--opacity", String(account.backgroundOpacity));
		div.style.setProperty("--hover-opacity", String(account.backgroundOpacity * 1.2));
		div.style.pointerEvents =
			account.openSettingsByClick ? "auto" : "none";
		div.classList.toggle(
			"clickable",
			account.openSettingsByClick);
		console.log(account.backgroundOpacity);

		break;
	case "inputPageVanished":
		console.log("content: inputPageVanished");
		forEachValues(requestsWaitingForPassword,
			m.pubKey, (wtr: RequestWaitingForPassword) => {
				error.showPopover();
				setErrorPosition();
				wtr.reject(new Error("input page vanished"))
			});
		break;
	case "clientReady":
		console.log("content: clientReady");
		forEachValues(waitingForClient,
			m.clientUrl, (wtr: RequestWaitingForPassword) => wtr.resolve()); break;
		break;
	case "optionsPageVanished":
		console.log("content: optionsPageVanished");
		console.log(m);
		if (m.isUrl) {
			showPopover("My Sign: The options page was closed. Please reload this page to continue.");
			forEachValues(waitingForClient,
				m.clientUrl, (wtr: RequestWaitingForPassword) => wtr.reject(new Error ("options page vanished")));
		}
		break;
	default:
		console.log("content.ts: recieve message:", m);
} });

window.wrappedJSObject.nostr =
	cloneInto(nostr, window, { cloneFunctions: true });

function
setAccountPosition(account: AccountDisplayInfo)
{
		const rect = div.getBoundingClientRect();
		const left =
			(innerWidth - rect.width) * account.positionX / 100;
		const top =
			(innerHeight - rect.height) * account.positionY /100;
		div.style.left = `${left}px`
		div.style.top = `${top}px`
}

window.addEventListener("resize", async () => {
	await ready;
//	if (!account) throw new Error("bad1");
	if (!account) return;
	if (!div.hidden) setAccountPosition(account);
	if (error.matches(":popover-open")) setErrorPosition();
});

function
setErrorPosition() {
	error.style.inset = "auto";
	error.style.margin = "0";
	const rect = error.getBoundingClientRect();
	error.style.left = `${(innerWidth - rect.width) / 2}px`;
	error.style.top = `${(innerHeight - rect.height) / 2}px`;
}
