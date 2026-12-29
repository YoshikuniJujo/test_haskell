export function
requireUrl(s: browser.runtime.MessageSender): string
{
	if (!s.url) throw new Error("sender URL is missing");
	return s.url;
}

export function
requireTabId(s: browser.runtime.MessageSender): number
{
	if (s.tab?.id === undefined)
		throw new Error("sender tab id is missing");
	return s.tab.id;
}
