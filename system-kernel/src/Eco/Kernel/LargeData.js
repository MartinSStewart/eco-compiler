/*
import Elm.Kernel.Utils exposing (eq)
import Eco.Kernel.FNV exposing (hash)
import Maybe exposing (Just, Nothing)
*/

// LargeData for the JavaScript backend: the twin of src/eco-system/LargeData/LargeDataExports.cpp, which
// describes the table, the interning that makes `==` on handles (ids) agree with `==` on values, the files
// and `afterSnapshot`. The files are the same files, so a program built for either backend reads what the
// other wrote. This one never evicts (it runs where memory is not the point: in development and quick builds),
// so ECO_LARGE_DATA_RAM is not read. Its value hash is FNV.hash, which differs from the native one, so its
// keys carry another tag, and values stored by the native backend are loaded to be hashed (and the other way
// round) before the first `set` that could find them.

var _LargeData_entries = new Map();      // id -> entry
var _LargeData_byHash = new Map();       // value hash -> [id]
var _LargeData_bySha = new Map();        // stored file, type and format -> id
var _LargeData_unknownHash = [];
var _LargeData_nextId = 1;
var _LargeData_snapshots = 0;
var _LargeData_configured = false;
var _LargeData_dir = '';
var _LargeData_assets = '';
var _LargeData_tag = '';

function _LargeData_fs() { return require('fs'); }

function _LargeData_fail(message)
{
	throw new Error('LargeData: ' + message);
}

function _LargeData_configure()
{
	if (_LargeData_configured) return;
	_LargeData_configured = true;
	var dir = typeof process !== 'undefined' && process.env && process.env.ECO_LARGE_DATA_DIR;
	if (dir) _LargeData_dir = dir;
	var assets = typeof process !== 'undefined' && process.env && process.env.ECO_LARGE_DATA_ASSETS;
	if (assets) _LargeData_assets = assets;
}

function _LargeData_hashTag()
{
	if (!_LargeData_tag)
	{
		var h = __FNV_hash('LargeData value hash');
		h = (Math.imul(h, 31) + __FNV_hash(1234567891011)) >>> 0;
		h = (Math.imul(h, 31) + __FNV_hash(0.5)) >>> 0;
		_LargeData_tag = 'j' + ('0000000' + h.toString(16)).slice(-8);
	}
	return _LargeData_tag;
}

function _LargeData_entry(id)
{
	var e = _LargeData_entries.get(id);
	if (!e)
	{
		_LargeData_fail('value ' + id + " is gone: it wasn't saved, and the last snapshot didn't reach it"
			+ ' (a LargeData kept only outside the Model?)');
	}
	return e;
}

function _LargeData_fileOf(e)
{
	return (e.asset ? _LargeData_assets : _LargeData_dir) + '/' + e.sha;
}

function _LargeData_setHash(id, e, h)
{
	e.hash = h;
	e.hashKnown = true;
	var ids = _LargeData_byHash.get(h);
	if (ids) ids.push(id); else _LargeData_byHash.set(h, [id]);
}

function _LargeData_load(id)
{
	var e = _LargeData_entry(id);
	if (e.resident) return;
	if (e.migrated) _LargeData_fail('value ' + e.sha + " was passed on by `migrate`, so it can't be read until the program that migrated it has saved it and read it back with its own types");
	if (!_LargeData_dir && !e.asset) _LargeData_fail('value ' + e.sha + ' is not in memory and there is no ECO_LARGE_DATA_DIR');
	var buffer = _LargeData_fs().readFileSync(_LargeData_fileOf(e));
	var bytes = new DataView(buffer.buffer, buffer.byteOffset, buffer.byteLength);
	var result = e.decoder(bytes);
	if (result === __Maybe_Nothing) _LargeData_fail("the file " + e.sha + " doesn't decode");
	var value = result.a;
	e.value = value;
	e.resident = true;
	if (!e.hashKnown) _LargeData_setHash(id, e, __FNV_hash(value));
}

function _LargeData_learnUnknownHashes()
{
	while (_LargeData_unknownHash.length > 0)
	{
		var id = _LargeData_unknownHash.pop();
		var e = _LargeData_entries.get(id);
		if (!e || e.hashKnown) continue;
		_LargeData_load(id);
	}
}

function _LargeData_intern(value)
{
	_LargeData_configure();
	_LargeData_learnUnknownHashes();
	var h = __FNV_hash(value);
	var ids = _LargeData_byHash.get(h) || [];
	for (var i = 0; i < ids.length; i++)
	{
		_LargeData_load(ids[i]);
		var e = _LargeData_entry(ids[i]);
		if (__Utils_eq(e.value, value))
		{
			e.createdAt = _LargeData_snapshots;
			return ids[i];
		}
	}
	var id = _LargeData_nextId++;
	var entry = {
		value: value, resident: true, decoder: null, hashKnown: false, hash: 0, sha: '', size: 0,
		createdAt: _LargeData_snapshots, visitedAt: -1, format: 0, migrated: false
	};
	_LargeData_entries.set(id, entry);
	_LargeData_setHash(id, entry, h);
	return id;
}

function _LargeData_get(id)
{
	_LargeData_load(id);
	return _LargeData_entry(id).value;
}

// Whether entry `e`'s Bytes can be read from its file, and where they start in it (natively: bytesInFile).
function _LargeData_bytesInFile(e)
{
	if (e.bytesAt >= 0) return true;
	var head = _LargeData_readRange(e, 0, Math.min(e.size, 9));
	if (head.byteLength === 0) return false;
	var first = head.getUint8(0);
	var header = first <= 215 ? 1 : first < 252 ? 2 : first === 255 ? 9 : first - 249;
	if (head.byteLength < header) return false;
	var length;
	if (first === 255) length = head.getFloat64(1, true);
	else
	{
		var zigzag = first;
		if (header === 2) zigzag = (first - 216) * 256 + head.getUint8(1) + 216;
		else if (header > 2)
		{
			zigzag = 0;
			for (var i = 1; i < header; i++) zigzag = zigzag * 256 + head.getUint8(i);
		}
		length = zigzag / 2;
	}
	if (header + length !== e.size) return false;
	e.bytesAt = header;
	return true;
}

function _LargeData_readRange(e, from, length)
{
	var fs = _LargeData_fs();
	var out = new Uint8Array(length);
	var fd = fs.openSync(_LargeData_fileOf(e), 'r');
	try
	{
		for (var got = 0; got < length;)
		{
			var n = fs.readSync(fd, out, got, length - got, from + got);
			if (n === 0) _LargeData_fail('the file ' + e.sha + ' is shorter than it was');
			got += n;
		}
	}
	finally { fs.closeSync(fd); }
	return new DataView(out.buffer);
}

function _LargeData_readsFromFile(id)
{
	var e = _LargeData_entry(id);
	if (e.resident) return false;
	if (!e.migrated && (e.asset || _LargeData_dir) && _LargeData_bytesInFile(e)) return true;
	_LargeData_load(id);
	return false;
}

function _LargeData_width(id)
{
	var e = _LargeData_entry(id);
	return _LargeData_readsFromFile(id) ? e.size - e.bytesAt : e.value.byteLength;
}

var _LargeData_slice = F3(function(start, length, id)
{
	var e = _LargeData_entry(id);
	if (_LargeData_readsFromFile(id)) return _LargeData_readRange(e, e.bytesAt + start, length);
	var from = e.value.byteOffset + start;
	return new DataView(e.value.buffer.slice(from, from + length));
});

function _LargeData_keyOf(sha, e)
{
	return sha + '-' + (e.hashKnown ? _LargeData_hashTag() : 'u') + '-' + e.hash
		+ (e.format ? '@' + e.format : '');
}

// Writes the file `sha` unless it is there: a temporary file, fsync, rename, fsync of the directory.
function _LargeData_write(sha, bytes)
{
	var fs = _LargeData_fs();
	var path = _LargeData_dir + '/' + sha;
	try { if (fs.statSync(path).size === bytes.byteLength) return; } catch (e) {}
	// Made with the first file, as natively: the disk may not be mounted when the program starts.
	try { fs.mkdirSync(_LargeData_dir); } catch (e) { if (e.code !== 'EEXIST') throw e; }
	var tmp = _LargeData_dir + '/.tmp-' + process.pid + '-' + sha;
	var fd = fs.openSync(tmp, 'w', 0o644);
	try
	{
		fs.writeSync(fd, new Uint8Array(bytes.buffer, bytes.byteOffset, bytes.byteLength));
		fs.fsyncSync(fd);
	}
	finally { fs.closeSync(fd); }
	fs.renameSync(tmp, path);
	var dirFd = fs.openSync(_LargeData_dir, 'r');
	try { fs.fsyncSync(dirFd); } catch (e) {} finally { fs.closeSync(dirFd); }
}

var _LargeData_store = F5(function(type, format, encode, decoder, id)
{
	_LargeData_configure();
	var e = _LargeData_entry(id);
	e.visitedAt = _LargeData_snapshots;
	if (!e.decoder && !e.migrated) e.decoder = decoder;
	if (e.sha)
	{
		if (e.asset && _LargeData_dir)
		{
			var copy = _LargeData_fs().readFileSync(_LargeData_fileOf(e));
			_LargeData_write(e.sha, new DataView(copy.buffer, copy.byteOffset, copy.byteLength));
			e.asset = false;
		}
		return _LargeData_keyOf(e.sha, e);
	}
	var bytes = encode(e.value);
	var sha = require('crypto').createHash('sha256')
		.update(new Uint8Array(bytes.buffer, bytes.byteOffset, bytes.byteLength)).digest('hex');
	e.size = bytes.byteLength;
	e.format = format;
	if (!_LargeData_dir) return _LargeData_keyOf(sha, e);
	_LargeData_write(sha, bytes);
	e.sha = sha;
	_LargeData_bySha.set(sha + '|' + type + '|' + format, id);
	return _LargeData_keyOf(sha, e);
});

var _LargeData_stored = F4(function(type, current, decoder, key)
{
	return _LargeData_storedId(type, current, decoder, key, false);
});

// Natively: Eco_Kernel_LargeData_asset.
var _LargeData_asset = F3(function(type, decoder, key)
{
	var id = _LargeData_storedId(type, true, decoder, key, true);
	if (id < 0) _LargeData_fail("the program's asset " + key + ' is in neither ECO_LARGE_DATA_DIR (' + _LargeData_dir
		+ ') nor ECO_LARGE_DATA_ASSETS (' + _LargeData_assets + ')');
	return id;
});

function _LargeData_storedId(type, current, decoder, key, asset)
{
	_LargeData_configure();
	var at = key.indexOf('@');
	var format = at < 0 ? 0 : Number(key.slice(at + 1));
	var match = /^([0-9a-f]+)-([^-]*)-(-?[0-9]+)$/.exec(at < 0 ? key : key.slice(0, at));
	if (!match) return -1;
	var sha = match[1];
	var known = _LargeData_bySha.get(sha + '|' + type + '|' + format);
	if (known !== undefined && _LargeData_entries.has(known))
	{
		var found = _LargeData_entries.get(known);
		if (!found.decoder) found.decoder = decoder;
		return known;
	}
	var size = -1;
	var inAssets = false;
	if (_LargeData_dir)
	{
		try { size = _LargeData_fs().statSync(_LargeData_dir + '/' + sha).size; } catch (e) {}
	}
	if (size < 0 && asset && _LargeData_assets)
	{
		try { size = _LargeData_fs().statSync(_LargeData_assets + '/' + sha).size; inAssets = true; } catch (e) {}
	}
	if (size < 0) return -1;
	var id = _LargeData_nextId++;
	var entry = {
		value: null, resident: false, decoder: decoder, hashKnown: false, hash: 0, sha: sha, size: size,
		createdAt: _LargeData_snapshots, visitedAt: -1, format: format, migrated: false, asset: inAssets
	};
	_LargeData_entries.set(id, entry);
	_LargeData_bySha.set(sha + '|' + type + '|' + format, id);
	if (!current) {}
	else if (match[2] === _LargeData_hashTag()) _LargeData_setHash(id, entry, Number(match[3]));
	else if (!asset) _LargeData_unknownHash.push(id);
	return id;
}

// Natively: Eco_Kernel_LargeData_migrate.
var _LargeData_migrate = function(id)
{
	var old = _LargeData_entry(id);
	if (!old.sha) _LargeData_fail("`migrate` was given a value that isn't stored: a migration's values come from a snapshot");
	var made = {
		value: null, resident: false, decoder: null, hashKnown: false, hash: 0, sha: old.sha,
		size: old.size, createdAt: _LargeData_snapshots, visitedAt: -1, format: old.format, migrated: true
	};
	var newId = _LargeData_nextId++;
	_LargeData_entries.set(newId, made);
	return newId;
};

// `evict`: this kernel keeps every value in memory.
function _LargeData_evict(bytes)
{
	return 0;
}

function _LargeData_afterSnapshot(snapshot)
{
	var refs = '';
	var dropped = [];
	_LargeData_entries.forEach(function(e, id)
	{
		var visited = e.visitedAt === _LargeData_snapshots;
		if (e.sha)
		{
			if (visited) refs += e.sha + '\n';
		}
		else if (!visited && e.createdAt < _LargeData_snapshots)
		{
			dropped.push(id);
		}
	});
	for (var i = 0; i < dropped.length; i++)
	{
		var e = _LargeData_entries.get(dropped[i]);
		var ids = _LargeData_byHash.get(e.hash);
		if (ids)
		{
			var at = ids.indexOf(dropped[i]);
			if (at >= 0) ids.splice(at, 1);
		}
		_LargeData_entries.delete(dropped[i]);
	}
	_LargeData_snapshots++;
	return refs;
}
