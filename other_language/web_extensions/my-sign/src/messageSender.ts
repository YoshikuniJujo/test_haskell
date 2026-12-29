

export function
requireUrl(s: browser.runtime.MessageSender): string
{
	if (!s.url) throw new Error("sender URL is missing");
	return s.url;
}
