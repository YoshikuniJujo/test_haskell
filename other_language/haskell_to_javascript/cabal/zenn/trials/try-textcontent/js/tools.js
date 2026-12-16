function
isPlainObject(v)
{
	if (typeof v !== 'object' || v === null)
		return false;

	if (Object.prototype.toString.call(v) !== '[object Object]')
		return false;

	const proto = Object.getPrototypeOf(v);
	if (proto === null) return true;

	let baseProto = proto;
	while (Object.getPrototypeOf(baseProto) !== null)
		baseProto = Object.getPrototypeOf(baseProto);

	return proto === baseProto;
}
