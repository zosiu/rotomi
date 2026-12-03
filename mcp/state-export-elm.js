(function(scope){
'use strict';

function F(arity, fun, wrapper) {
  wrapper.a = arity;
  wrapper.f = fun;
  return wrapper;
}

function F2(fun) {
  return F(2, fun, function(a) { return function(b) { return fun(a,b); }; })
}
function F3(fun) {
  return F(3, fun, function(a) {
    return function(b) { return function(c) { return fun(a, b, c); }; };
  });
}
function F4(fun) {
  return F(4, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return fun(a, b, c, d); }; }; };
  });
}
function F5(fun) {
  return F(5, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return function(e) { return fun(a, b, c, d, e); }; }; }; };
  });
}
function F6(fun) {
  return F(6, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return function(e) { return function(f) {
    return fun(a, b, c, d, e, f); }; }; }; }; };
  });
}
function F7(fun) {
  return F(7, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return function(e) { return function(f) {
    return function(g) { return fun(a, b, c, d, e, f, g); }; }; }; }; }; };
  });
}
function F8(fun) {
  return F(8, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return function(e) { return function(f) {
    return function(g) { return function(h) {
    return fun(a, b, c, d, e, f, g, h); }; }; }; }; }; }; };
  });
}
function F9(fun) {
  return F(9, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return function(e) { return function(f) {
    return function(g) { return function(h) { return function(i) {
    return fun(a, b, c, d, e, f, g, h, i); }; }; }; }; }; }; }; };
  });
}

function A2(fun, a, b) {
  return fun.a === 2 ? fun.f(a, b) : fun(a)(b);
}
function A3(fun, a, b, c) {
  return fun.a === 3 ? fun.f(a, b, c) : fun(a)(b)(c);
}
function A4(fun, a, b, c, d) {
  return fun.a === 4 ? fun.f(a, b, c, d) : fun(a)(b)(c)(d);
}
function A5(fun, a, b, c, d, e) {
  return fun.a === 5 ? fun.f(a, b, c, d, e) : fun(a)(b)(c)(d)(e);
}
function A6(fun, a, b, c, d, e, f) {
  return fun.a === 6 ? fun.f(a, b, c, d, e, f) : fun(a)(b)(c)(d)(e)(f);
}
function A7(fun, a, b, c, d, e, f, g) {
  return fun.a === 7 ? fun.f(a, b, c, d, e, f, g) : fun(a)(b)(c)(d)(e)(f)(g);
}
function A8(fun, a, b, c, d, e, f, g, h) {
  return fun.a === 8 ? fun.f(a, b, c, d, e, f, g, h) : fun(a)(b)(c)(d)(e)(f)(g)(h);
}
function A9(fun, a, b, c, d, e, f, g, h, i) {
  return fun.a === 9 ? fun.f(a, b, c, d, e, f, g, h, i) : fun(a)(b)(c)(d)(e)(f)(g)(h)(i);
}

console.warn('Compiled in DEV mode. Follow the advice at https://elm-lang.org/0.19.1/optimize for better performance and smaller assets.');


var _List_Nil_UNUSED = { $: 0 };
var _List_Nil = { $: '[]' };

function _List_Cons_UNUSED(hd, tl) { return { $: 1, a: hd, b: tl }; }
function _List_Cons(hd, tl) { return { $: '::', a: hd, b: tl }; }


var _List_cons = F2(_List_Cons);

function _List_fromArray(arr)
{
	var out = _List_Nil;
	for (var i = arr.length; i--; )
	{
		out = _List_Cons(arr[i], out);
	}
	return out;
}

function _List_toArray(xs)
{
	for (var out = []; xs.b; xs = xs.b) // WHILE_CONS
	{
		out.push(xs.a);
	}
	return out;
}

var _List_map2 = F3(function(f, xs, ys)
{
	for (var arr = []; xs.b && ys.b; xs = xs.b, ys = ys.b) // WHILE_CONSES
	{
		arr.push(A2(f, xs.a, ys.a));
	}
	return _List_fromArray(arr);
});

var _List_map3 = F4(function(f, xs, ys, zs)
{
	for (var arr = []; xs.b && ys.b && zs.b; xs = xs.b, ys = ys.b, zs = zs.b) // WHILE_CONSES
	{
		arr.push(A3(f, xs.a, ys.a, zs.a));
	}
	return _List_fromArray(arr);
});

var _List_map4 = F5(function(f, ws, xs, ys, zs)
{
	for (var arr = []; ws.b && xs.b && ys.b && zs.b; ws = ws.b, xs = xs.b, ys = ys.b, zs = zs.b) // WHILE_CONSES
	{
		arr.push(A4(f, ws.a, xs.a, ys.a, zs.a));
	}
	return _List_fromArray(arr);
});

var _List_map5 = F6(function(f, vs, ws, xs, ys, zs)
{
	for (var arr = []; vs.b && ws.b && xs.b && ys.b && zs.b; vs = vs.b, ws = ws.b, xs = xs.b, ys = ys.b, zs = zs.b) // WHILE_CONSES
	{
		arr.push(A5(f, vs.a, ws.a, xs.a, ys.a, zs.a));
	}
	return _List_fromArray(arr);
});

var _List_sortBy = F2(function(f, xs)
{
	return _List_fromArray(_List_toArray(xs).sort(function(a, b) {
		return _Utils_cmp(f(a), f(b));
	}));
});

var _List_sortWith = F2(function(f, xs)
{
	return _List_fromArray(_List_toArray(xs).sort(function(a, b) {
		var ord = A2(f, a, b);
		return ord === $elm$core$Basics$EQ ? 0 : ord === $elm$core$Basics$LT ? -1 : 1;
	}));
});



var _JsArray_empty = [];

function _JsArray_singleton(value)
{
    return [value];
}

function _JsArray_length(array)
{
    return array.length;
}

var _JsArray_initialize = F3(function(size, offset, func)
{
    var result = new Array(size);

    for (var i = 0; i < size; i++)
    {
        result[i] = func(offset + i);
    }

    return result;
});

var _JsArray_initializeFromList = F2(function (max, ls)
{
    var result = new Array(max);

    for (var i = 0; i < max && ls.b; i++)
    {
        result[i] = ls.a;
        ls = ls.b;
    }

    result.length = i;
    return _Utils_Tuple2(result, ls);
});

var _JsArray_unsafeGet = F2(function(index, array)
{
    return array[index];
});

var _JsArray_unsafeSet = F3(function(index, value, array)
{
    var length = array.length;
    var result = new Array(length);

    for (var i = 0; i < length; i++)
    {
        result[i] = array[i];
    }

    result[index] = value;
    return result;
});

var _JsArray_push = F2(function(value, array)
{
    var length = array.length;
    var result = new Array(length + 1);

    for (var i = 0; i < length; i++)
    {
        result[i] = array[i];
    }

    result[length] = value;
    return result;
});

var _JsArray_foldl = F3(function(func, acc, array)
{
    var length = array.length;

    for (var i = 0; i < length; i++)
    {
        acc = A2(func, array[i], acc);
    }

    return acc;
});

var _JsArray_foldr = F3(function(func, acc, array)
{
    for (var i = array.length - 1; i >= 0; i--)
    {
        acc = A2(func, array[i], acc);
    }

    return acc;
});

var _JsArray_map = F2(function(func, array)
{
    var length = array.length;
    var result = new Array(length);

    for (var i = 0; i < length; i++)
    {
        result[i] = func(array[i]);
    }

    return result;
});

var _JsArray_indexedMap = F3(function(func, offset, array)
{
    var length = array.length;
    var result = new Array(length);

    for (var i = 0; i < length; i++)
    {
        result[i] = A2(func, offset + i, array[i]);
    }

    return result;
});

var _JsArray_slice = F3(function(from, to, array)
{
    return array.slice(from, to);
});

var _JsArray_appendN = F3(function(n, dest, source)
{
    var destLen = dest.length;
    var itemsToCopy = n - destLen;

    if (itemsToCopy > source.length)
    {
        itemsToCopy = source.length;
    }

    var size = destLen + itemsToCopy;
    var result = new Array(size);

    for (var i = 0; i < destLen; i++)
    {
        result[i] = dest[i];
    }

    for (var i = 0; i < itemsToCopy; i++)
    {
        result[i + destLen] = source[i];
    }

    return result;
});



// LOG

var _Debug_log_UNUSED = F2(function(tag, value)
{
	return value;
});

var _Debug_log = F2(function(tag, value)
{
	console.log(tag + ': ' + _Debug_toString(value));
	return value;
});


// TODOS

function _Debug_todo(moduleName, region)
{
	return function(message) {
		_Debug_crash(8, moduleName, region, message);
	};
}

function _Debug_todoCase(moduleName, region, value)
{
	return function(message) {
		_Debug_crash(9, moduleName, region, value, message);
	};
}


// TO STRING

function _Debug_toString_UNUSED(value)
{
	return '<internals>';
}

function _Debug_toString(value)
{
	return _Debug_toAnsiString(false, value);
}

function _Debug_toAnsiString(ansi, value)
{
	if (typeof value === 'function')
	{
		return _Debug_internalColor(ansi, '<function>');
	}

	if (typeof value === 'boolean')
	{
		return _Debug_ctorColor(ansi, value ? 'True' : 'False');
	}

	if (typeof value === 'number')
	{
		return _Debug_numberColor(ansi, value + '');
	}

	if (value instanceof String)
	{
		return _Debug_charColor(ansi, "'" + _Debug_addSlashes(value, true) + "'");
	}

	if (typeof value === 'string')
	{
		return _Debug_stringColor(ansi, '"' + _Debug_addSlashes(value, false) + '"');
	}

	if (typeof value === 'object' && '$' in value)
	{
		var tag = value.$;

		if (typeof tag === 'number')
		{
			return _Debug_internalColor(ansi, '<internals>');
		}

		if (tag[0] === '#')
		{
			var output = [];
			for (var k in value)
			{
				if (k === '$') continue;
				output.push(_Debug_toAnsiString(ansi, value[k]));
			}
			return '(' + output.join(',') + ')';
		}

		if (tag === 'Set_elm_builtin')
		{
			return _Debug_ctorColor(ansi, 'Set')
				+ _Debug_fadeColor(ansi, '.fromList') + ' '
				+ _Debug_toAnsiString(ansi, $elm$core$Set$toList(value));
		}

		if (tag === 'RBNode_elm_builtin' || tag === 'RBEmpty_elm_builtin')
		{
			return _Debug_ctorColor(ansi, 'Dict')
				+ _Debug_fadeColor(ansi, '.fromList') + ' '
				+ _Debug_toAnsiString(ansi, $elm$core$Dict$toList(value));
		}

		if (tag === 'Array_elm_builtin')
		{
			return _Debug_ctorColor(ansi, 'Array')
				+ _Debug_fadeColor(ansi, '.fromList') + ' '
				+ _Debug_toAnsiString(ansi, $elm$core$Array$toList(value));
		}

		if (tag === '::' || tag === '[]')
		{
			var output = '[';

			value.b && (output += _Debug_toAnsiString(ansi, value.a), value = value.b)

			for (; value.b; value = value.b) // WHILE_CONS
			{
				output += ',' + _Debug_toAnsiString(ansi, value.a);
			}
			return output + ']';
		}

		var output = '';
		for (var i in value)
		{
			if (i === '$') continue;
			var str = _Debug_toAnsiString(ansi, value[i]);
			var c0 = str[0];
			var parenless = c0 === '{' || c0 === '(' || c0 === '[' || c0 === '<' || c0 === '"' || str.indexOf(' ') < 0;
			output += ' ' + (parenless ? str : '(' + str + ')');
		}
		return _Debug_ctorColor(ansi, tag) + output;
	}

	if (typeof DataView === 'function' && value instanceof DataView)
	{
		return _Debug_stringColor(ansi, '<' + value.byteLength + ' bytes>');
	}

	if (typeof File !== 'undefined' && value instanceof File)
	{
		return _Debug_internalColor(ansi, '<' + value.name + '>');
	}

	if (typeof value === 'object')
	{
		var output = [];
		for (var key in value)
		{
			var field = key[0] === '_' ? key.slice(1) : key;
			output.push(_Debug_fadeColor(ansi, field) + ' = ' + _Debug_toAnsiString(ansi, value[key]));
		}
		if (output.length === 0)
		{
			return '{}';
		}
		return '{ ' + output.join(', ') + ' }';
	}

	return _Debug_internalColor(ansi, '<internals>');
}

function _Debug_addSlashes(str, isChar)
{
	var s = str
		.replace(/\\/g, '\\\\')
		.replace(/\n/g, '\\n')
		.replace(/\t/g, '\\t')
		.replace(/\r/g, '\\r')
		.replace(/\v/g, '\\v')
		.replace(/\0/g, '\\0');

	if (isChar)
	{
		return s.replace(/\'/g, '\\\'');
	}
	else
	{
		return s.replace(/\"/g, '\\"');
	}
}

function _Debug_ctorColor(ansi, string)
{
	return ansi ? '\x1b[96m' + string + '\x1b[0m' : string;
}

function _Debug_numberColor(ansi, string)
{
	return ansi ? '\x1b[95m' + string + '\x1b[0m' : string;
}

function _Debug_stringColor(ansi, string)
{
	return ansi ? '\x1b[93m' + string + '\x1b[0m' : string;
}

function _Debug_charColor(ansi, string)
{
	return ansi ? '\x1b[92m' + string + '\x1b[0m' : string;
}

function _Debug_fadeColor(ansi, string)
{
	return ansi ? '\x1b[37m' + string + '\x1b[0m' : string;
}

function _Debug_internalColor(ansi, string)
{
	return ansi ? '\x1b[36m' + string + '\x1b[0m' : string;
}

function _Debug_toHexDigit(n)
{
	return String.fromCharCode(n < 10 ? 48 + n : 55 + n);
}


// CRASH


function _Debug_crash_UNUSED(identifier)
{
	throw new Error('https://github.com/elm/core/blob/1.0.0/hints/' + identifier + '.md');
}


function _Debug_crash(identifier, fact1, fact2, fact3, fact4)
{
	switch(identifier)
	{
		case 0:
			throw new Error('What node should I take over? In JavaScript I need something like:\n\n    Elm.Main.init({\n        node: document.getElementById("elm-node")\n    })\n\nYou need to do this with any Browser.sandbox or Browser.element program.');

		case 1:
			throw new Error('Browser.application programs cannot handle URLs like this:\n\n    ' + document.location.href + '\n\nWhat is the root? The root of your file system? Try looking at this program with `elm reactor` or some other server.');

		case 2:
			var jsonErrorString = fact1;
			throw new Error('Problem with the flags given to your Elm program on initialization.\n\n' + jsonErrorString);

		case 3:
			var portName = fact1;
			throw new Error('There can only be one port named `' + portName + '`, but your program has multiple.');

		case 4:
			var portName = fact1;
			var problem = fact2;
			throw new Error('Trying to send an unexpected type of value through port `' + portName + '`:\n' + problem);

		case 5:
			throw new Error('Trying to use `(==)` on functions.\nThere is no way to know if functions are "the same" in the Elm sense.\nRead more about this at https://package.elm-lang.org/packages/elm/core/latest/Basics#== which describes why it is this way and what the better version will look like.');

		case 6:
			var moduleName = fact1;
			throw new Error('Your page is loading multiple Elm scripts with a module named ' + moduleName + '. Maybe a duplicate script is getting loaded accidentally? If not, rename one of them so I know which is which!');

		case 8:
			var moduleName = fact1;
			var region = fact2;
			var message = fact3;
			throw new Error('TODO in module `' + moduleName + '` ' + _Debug_regionToString(region) + '\n\n' + message);

		case 9:
			var moduleName = fact1;
			var region = fact2;
			var value = fact3;
			var message = fact4;
			throw new Error(
				'TODO in module `' + moduleName + '` from the `case` expression '
				+ _Debug_regionToString(region) + '\n\nIt received the following value:\n\n    '
				+ _Debug_toString(value).replace('\n', '\n    ')
				+ '\n\nBut the branch that handles it says:\n\n    ' + message.replace('\n', '\n    ')
			);

		case 10:
			throw new Error('Bug in https://github.com/elm/virtual-dom/issues');

		case 11:
			throw new Error('Cannot perform mod 0. Division by zero error.');
	}
}

function _Debug_regionToString(region)
{
	if (region.start.line === region.end.line)
	{
		return 'on line ' + region.start.line;
	}
	return 'on lines ' + region.start.line + ' through ' + region.end.line;
}



// EQUALITY

function _Utils_eq(x, y)
{
	for (
		var pair, stack = [], isEqual = _Utils_eqHelp(x, y, 0, stack);
		isEqual && (pair = stack.pop());
		isEqual = _Utils_eqHelp(pair.a, pair.b, 0, stack)
		)
	{}

	return isEqual;
}

function _Utils_eqHelp(x, y, depth, stack)
{
	if (x === y)
	{
		return true;
	}

	if (typeof x !== 'object' || x === null || y === null)
	{
		typeof x === 'function' && _Debug_crash(5);
		return false;
	}

	if (depth > 100)
	{
		stack.push(_Utils_Tuple2(x,y));
		return true;
	}

	/**/
	if (x.$ === 'Set_elm_builtin')
	{
		x = $elm$core$Set$toList(x);
		y = $elm$core$Set$toList(y);
	}
	if (x.$ === 'RBNode_elm_builtin' || x.$ === 'RBEmpty_elm_builtin')
	{
		x = $elm$core$Dict$toList(x);
		y = $elm$core$Dict$toList(y);
	}
	//*/

	/**_UNUSED/
	if (x.$ < 0)
	{
		x = $elm$core$Dict$toList(x);
		y = $elm$core$Dict$toList(y);
	}
	//*/

	for (var key in x)
	{
		if (!_Utils_eqHelp(x[key], y[key], depth + 1, stack))
		{
			return false;
		}
	}
	return true;
}

var _Utils_equal = F2(_Utils_eq);
var _Utils_notEqual = F2(function(a, b) { return !_Utils_eq(a,b); });



// COMPARISONS

// Code in Generate/JavaScript.hs, Basics.js, and List.js depends on
// the particular integer values assigned to LT, EQ, and GT.

function _Utils_cmp(x, y, ord)
{
	if (typeof x !== 'object')
	{
		return x === y ? /*EQ*/ 0 : x < y ? /*LT*/ -1 : /*GT*/ 1;
	}

	/**/
	if (x instanceof String)
	{
		var a = x.valueOf();
		var b = y.valueOf();
		return a === b ? 0 : a < b ? -1 : 1;
	}
	//*/

	/**_UNUSED/
	if (typeof x.$ === 'undefined')
	//*/
	/**/
	if (x.$[0] === '#')
	//*/
	{
		return (ord = _Utils_cmp(x.a, y.a))
			? ord
			: (ord = _Utils_cmp(x.b, y.b))
				? ord
				: _Utils_cmp(x.c, y.c);
	}

	// traverse conses until end of a list or a mismatch
	for (; x.b && y.b && !(ord = _Utils_cmp(x.a, y.a)); x = x.b, y = y.b) {} // WHILE_CONSES
	return ord || (x.b ? /*GT*/ 1 : y.b ? /*LT*/ -1 : /*EQ*/ 0);
}

var _Utils_lt = F2(function(a, b) { return _Utils_cmp(a, b) < 0; });
var _Utils_le = F2(function(a, b) { return _Utils_cmp(a, b) < 1; });
var _Utils_gt = F2(function(a, b) { return _Utils_cmp(a, b) > 0; });
var _Utils_ge = F2(function(a, b) { return _Utils_cmp(a, b) >= 0; });

var _Utils_compare = F2(function(x, y)
{
	var n = _Utils_cmp(x, y);
	return n < 0 ? $elm$core$Basics$LT : n ? $elm$core$Basics$GT : $elm$core$Basics$EQ;
});


// COMMON VALUES

var _Utils_Tuple0_UNUSED = 0;
var _Utils_Tuple0 = { $: '#0' };

function _Utils_Tuple2_UNUSED(a, b) { return { a: a, b: b }; }
function _Utils_Tuple2(a, b) { return { $: '#2', a: a, b: b }; }

function _Utils_Tuple3_UNUSED(a, b, c) { return { a: a, b: b, c: c }; }
function _Utils_Tuple3(a, b, c) { return { $: '#3', a: a, b: b, c: c }; }

function _Utils_chr_UNUSED(c) { return c; }
function _Utils_chr(c) { return new String(c); }


// RECORDS

function _Utils_update(oldRecord, updatedFields)
{
	var newRecord = {};

	for (var key in oldRecord)
	{
		newRecord[key] = oldRecord[key];
	}

	for (var key in updatedFields)
	{
		newRecord[key] = updatedFields[key];
	}

	return newRecord;
}


// APPEND

var _Utils_append = F2(_Utils_ap);

function _Utils_ap(xs, ys)
{
	// append Strings
	if (typeof xs === 'string')
	{
		return xs + ys;
	}

	// append Lists
	if (!xs.b)
	{
		return ys;
	}
	var root = _List_Cons(xs.a, ys);
	xs = xs.b
	for (var curr = root; xs.b; xs = xs.b) // WHILE_CONS
	{
		curr = curr.b = _List_Cons(xs.a, ys);
	}
	return root;
}



// MATH

var _Basics_add = F2(function(a, b) { return a + b; });
var _Basics_sub = F2(function(a, b) { return a - b; });
var _Basics_mul = F2(function(a, b) { return a * b; });
var _Basics_fdiv = F2(function(a, b) { return a / b; });
var _Basics_idiv = F2(function(a, b) { return (a / b) | 0; });
var _Basics_pow = F2(Math.pow);

var _Basics_remainderBy = F2(function(b, a) { return a % b; });

// https://www.microsoft.com/en-us/research/wp-content/uploads/2016/02/divmodnote-letter.pdf
var _Basics_modBy = F2(function(modulus, x)
{
	var answer = x % modulus;
	return modulus === 0
		? _Debug_crash(11)
		:
	((answer > 0 && modulus < 0) || (answer < 0 && modulus > 0))
		? answer + modulus
		: answer;
});


// TRIGONOMETRY

var _Basics_pi = Math.PI;
var _Basics_e = Math.E;
var _Basics_cos = Math.cos;
var _Basics_sin = Math.sin;
var _Basics_tan = Math.tan;
var _Basics_acos = Math.acos;
var _Basics_asin = Math.asin;
var _Basics_atan = Math.atan;
var _Basics_atan2 = F2(Math.atan2);


// MORE MATH

function _Basics_toFloat(x) { return x; }
function _Basics_truncate(n) { return n | 0; }
function _Basics_isInfinite(n) { return n === Infinity || n === -Infinity; }

var _Basics_ceiling = Math.ceil;
var _Basics_floor = Math.floor;
var _Basics_round = Math.round;
var _Basics_sqrt = Math.sqrt;
var _Basics_log = Math.log;
var _Basics_isNaN = isNaN;


// BOOLEANS

function _Basics_not(bool) { return !bool; }
var _Basics_and = F2(function(a, b) { return a && b; });
var _Basics_or  = F2(function(a, b) { return a || b; });
var _Basics_xor = F2(function(a, b) { return a !== b; });



var _String_cons = F2(function(chr, str)
{
	return chr + str;
});

function _String_uncons(string)
{
	var word = string.charCodeAt(0);
	return !isNaN(word)
		? $elm$core$Maybe$Just(
			0xD800 <= word && word <= 0xDBFF
				? _Utils_Tuple2(_Utils_chr(string[0] + string[1]), string.slice(2))
				: _Utils_Tuple2(_Utils_chr(string[0]), string.slice(1))
		)
		: $elm$core$Maybe$Nothing;
}

var _String_append = F2(function(a, b)
{
	return a + b;
});

function _String_length(str)
{
	return str.length;
}

var _String_map = F2(function(func, string)
{
	var len = string.length;
	var array = new Array(len);
	var i = 0;
	while (i < len)
	{
		var word = string.charCodeAt(i);
		if (0xD800 <= word && word <= 0xDBFF)
		{
			array[i] = func(_Utils_chr(string[i] + string[i+1]));
			i += 2;
			continue;
		}
		array[i] = func(_Utils_chr(string[i]));
		i++;
	}
	return array.join('');
});

var _String_filter = F2(function(isGood, str)
{
	var arr = [];
	var len = str.length;
	var i = 0;
	while (i < len)
	{
		var char = str[i];
		var word = str.charCodeAt(i);
		i++;
		if (0xD800 <= word && word <= 0xDBFF)
		{
			char += str[i];
			i++;
		}

		if (isGood(_Utils_chr(char)))
		{
			arr.push(char);
		}
	}
	return arr.join('');
});

function _String_reverse(str)
{
	var len = str.length;
	var arr = new Array(len);
	var i = 0;
	while (i < len)
	{
		var word = str.charCodeAt(i);
		if (0xD800 <= word && word <= 0xDBFF)
		{
			arr[len - i] = str[i + 1];
			i++;
			arr[len - i] = str[i - 1];
			i++;
		}
		else
		{
			arr[len - i] = str[i];
			i++;
		}
	}
	return arr.join('');
}

var _String_foldl = F3(function(func, state, string)
{
	var len = string.length;
	var i = 0;
	while (i < len)
	{
		var char = string[i];
		var word = string.charCodeAt(i);
		i++;
		if (0xD800 <= word && word <= 0xDBFF)
		{
			char += string[i];
			i++;
		}
		state = A2(func, _Utils_chr(char), state);
	}
	return state;
});

var _String_foldr = F3(function(func, state, string)
{
	var i = string.length;
	while (i--)
	{
		var char = string[i];
		var word = string.charCodeAt(i);
		if (0xDC00 <= word && word <= 0xDFFF)
		{
			i--;
			char = string[i] + char;
		}
		state = A2(func, _Utils_chr(char), state);
	}
	return state;
});

var _String_split = F2(function(sep, str)
{
	return str.split(sep);
});

var _String_join = F2(function(sep, strs)
{
	return strs.join(sep);
});

var _String_slice = F3(function(start, end, str) {
	return str.slice(start, end);
});

function _String_trim(str)
{
	return str.trim();
}

function _String_trimLeft(str)
{
	return str.replace(/^\s+/, '');
}

function _String_trimRight(str)
{
	return str.replace(/\s+$/, '');
}

function _String_words(str)
{
	return _List_fromArray(str.trim().split(/\s+/g));
}

function _String_lines(str)
{
	return _List_fromArray(str.split(/\r\n|\r|\n/g));
}

function _String_toUpper(str)
{
	return str.toUpperCase();
}

function _String_toLower(str)
{
	return str.toLowerCase();
}

var _String_any = F2(function(isGood, string)
{
	var i = string.length;
	while (i--)
	{
		var char = string[i];
		var word = string.charCodeAt(i);
		if (0xDC00 <= word && word <= 0xDFFF)
		{
			i--;
			char = string[i] + char;
		}
		if (isGood(_Utils_chr(char)))
		{
			return true;
		}
	}
	return false;
});

var _String_all = F2(function(isGood, string)
{
	var i = string.length;
	while (i--)
	{
		var char = string[i];
		var word = string.charCodeAt(i);
		if (0xDC00 <= word && word <= 0xDFFF)
		{
			i--;
			char = string[i] + char;
		}
		if (!isGood(_Utils_chr(char)))
		{
			return false;
		}
	}
	return true;
});

var _String_contains = F2(function(sub, str)
{
	return str.indexOf(sub) > -1;
});

var _String_startsWith = F2(function(sub, str)
{
	return str.indexOf(sub) === 0;
});

var _String_endsWith = F2(function(sub, str)
{
	return str.length >= sub.length &&
		str.lastIndexOf(sub) === str.length - sub.length;
});

var _String_indexes = F2(function(sub, str)
{
	var subLen = sub.length;

	if (subLen < 1)
	{
		return _List_Nil;
	}

	var i = 0;
	var is = [];

	while ((i = str.indexOf(sub, i)) > -1)
	{
		is.push(i);
		i = i + subLen;
	}

	return _List_fromArray(is);
});


// TO STRING

function _String_fromNumber(number)
{
	return number + '';
}


// INT CONVERSIONS

function _String_toInt(str)
{
	var total = 0;
	var code0 = str.charCodeAt(0);
	var start = code0 == 0x2B /* + */ || code0 == 0x2D /* - */ ? 1 : 0;

	for (var i = start; i < str.length; ++i)
	{
		var code = str.charCodeAt(i);
		if (code < 0x30 || 0x39 < code)
		{
			return $elm$core$Maybe$Nothing;
		}
		total = 10 * total + code - 0x30;
	}

	return i == start
		? $elm$core$Maybe$Nothing
		: $elm$core$Maybe$Just(code0 == 0x2D ? -total : total);
}


// FLOAT CONVERSIONS

function _String_toFloat(s)
{
	// check if it is a hex, octal, or binary number
	if (s.length === 0 || /[\sxbo]/.test(s))
	{
		return $elm$core$Maybe$Nothing;
	}
	var n = +s;
	// faster isNaN check
	return n === n ? $elm$core$Maybe$Just(n) : $elm$core$Maybe$Nothing;
}

function _String_fromList(chars)
{
	return _List_toArray(chars).join('');
}




function _Char_toCode(char)
{
	var code = char.charCodeAt(0);
	if (0xD800 <= code && code <= 0xDBFF)
	{
		return (code - 0xD800) * 0x400 + char.charCodeAt(1) - 0xDC00 + 0x10000
	}
	return code;
}

function _Char_fromCode(code)
{
	return _Utils_chr(
		(code < 0 || 0x10FFFF < code)
			? '\uFFFD'
			:
		(code <= 0xFFFF)
			? String.fromCharCode(code)
			:
		(code -= 0x10000,
			String.fromCharCode(Math.floor(code / 0x400) + 0xD800, code % 0x400 + 0xDC00)
		)
	);
}

function _Char_toUpper(char)
{
	return _Utils_chr(char.toUpperCase());
}

function _Char_toLower(char)
{
	return _Utils_chr(char.toLowerCase());
}

function _Char_toLocaleUpper(char)
{
	return _Utils_chr(char.toLocaleUpperCase());
}

function _Char_toLocaleLower(char)
{
	return _Utils_chr(char.toLocaleLowerCase());
}



/**/
function _Json_errorToString(error)
{
	return $elm$json$Json$Decode$errorToString(error);
}
//*/


// CORE DECODERS

function _Json_succeed(msg)
{
	return {
		$: 0,
		a: msg
	};
}

function _Json_fail(msg)
{
	return {
		$: 1,
		a: msg
	};
}

function _Json_decodePrim(decoder)
{
	return { $: 2, b: decoder };
}

var _Json_decodeInt = _Json_decodePrim(function(value) {
	return (typeof value !== 'number')
		? _Json_expecting('an INT', value)
		:
	(-2147483647 < value && value < 2147483647 && (value | 0) === value)
		? $elm$core$Result$Ok(value)
		:
	(isFinite(value) && !(value % 1))
		? $elm$core$Result$Ok(value)
		: _Json_expecting('an INT', value);
});

var _Json_decodeBool = _Json_decodePrim(function(value) {
	return (typeof value === 'boolean')
		? $elm$core$Result$Ok(value)
		: _Json_expecting('a BOOL', value);
});

var _Json_decodeFloat = _Json_decodePrim(function(value) {
	return (typeof value === 'number')
		? $elm$core$Result$Ok(value)
		: _Json_expecting('a FLOAT', value);
});

var _Json_decodeValue = _Json_decodePrim(function(value) {
	return $elm$core$Result$Ok(_Json_wrap(value));
});

var _Json_decodeString = _Json_decodePrim(function(value) {
	return (typeof value === 'string')
		? $elm$core$Result$Ok(value)
		: (value instanceof String)
			? $elm$core$Result$Ok(value + '')
			: _Json_expecting('a STRING', value);
});

function _Json_decodeList(decoder) { return { $: 3, b: decoder }; }
function _Json_decodeArray(decoder) { return { $: 4, b: decoder }; }

function _Json_decodeNull(value) { return { $: 5, c: value }; }

var _Json_decodeField = F2(function(field, decoder)
{
	return {
		$: 6,
		d: field,
		b: decoder
	};
});

var _Json_decodeIndex = F2(function(index, decoder)
{
	return {
		$: 7,
		e: index,
		b: decoder
	};
});

function _Json_decodeKeyValuePairs(decoder)
{
	return {
		$: 8,
		b: decoder
	};
}

function _Json_mapMany(f, decoders)
{
	return {
		$: 9,
		f: f,
		g: decoders
	};
}

var _Json_andThen = F2(function(callback, decoder)
{
	return {
		$: 10,
		b: decoder,
		h: callback
	};
});

function _Json_oneOf(decoders)
{
	return {
		$: 11,
		g: decoders
	};
}


// DECODING OBJECTS

var _Json_map1 = F2(function(f, d1)
{
	return _Json_mapMany(f, [d1]);
});

var _Json_map2 = F3(function(f, d1, d2)
{
	return _Json_mapMany(f, [d1, d2]);
});

var _Json_map3 = F4(function(f, d1, d2, d3)
{
	return _Json_mapMany(f, [d1, d2, d3]);
});

var _Json_map4 = F5(function(f, d1, d2, d3, d4)
{
	return _Json_mapMany(f, [d1, d2, d3, d4]);
});

var _Json_map5 = F6(function(f, d1, d2, d3, d4, d5)
{
	return _Json_mapMany(f, [d1, d2, d3, d4, d5]);
});

var _Json_map6 = F7(function(f, d1, d2, d3, d4, d5, d6)
{
	return _Json_mapMany(f, [d1, d2, d3, d4, d5, d6]);
});

var _Json_map7 = F8(function(f, d1, d2, d3, d4, d5, d6, d7)
{
	return _Json_mapMany(f, [d1, d2, d3, d4, d5, d6, d7]);
});

var _Json_map8 = F9(function(f, d1, d2, d3, d4, d5, d6, d7, d8)
{
	return _Json_mapMany(f, [d1, d2, d3, d4, d5, d6, d7, d8]);
});


// DECODE

var _Json_runOnString = F2(function(decoder, string)
{
	try
	{
		var value = JSON.parse(string);
		return _Json_runHelp(decoder, value);
	}
	catch (e)
	{
		return $elm$core$Result$Err(A2($elm$json$Json$Decode$Failure, 'This is not valid JSON! ' + e.message, _Json_wrap(string)));
	}
});

var _Json_run = F2(function(decoder, value)
{
	return _Json_runHelp(decoder, _Json_unwrap(value));
});

function _Json_runHelp(decoder, value)
{
	switch (decoder.$)
	{
		case 2:
			return decoder.b(value);

		case 5:
			return (value === null)
				? $elm$core$Result$Ok(decoder.c)
				: _Json_expecting('null', value);

		case 3:
			if (!_Json_isArray(value))
			{
				return _Json_expecting('a LIST', value);
			}
			return _Json_runArrayDecoder(decoder.b, value, _List_fromArray);

		case 4:
			if (!_Json_isArray(value))
			{
				return _Json_expecting('an ARRAY', value);
			}
			return _Json_runArrayDecoder(decoder.b, value, _Json_toElmArray);

		case 6:
			var field = decoder.d;
			if (typeof value !== 'object' || value === null || !(field in value))
			{
				return _Json_expecting('an OBJECT with a field named `' + field + '`', value);
			}
			var result = _Json_runHelp(decoder.b, value[field]);
			return ($elm$core$Result$isOk(result)) ? result : $elm$core$Result$Err(A2($elm$json$Json$Decode$Field, field, result.a));

		case 7:
			var index = decoder.e;
			if (!_Json_isArray(value))
			{
				return _Json_expecting('an ARRAY', value);
			}
			if (index >= value.length)
			{
				return _Json_expecting('a LONGER array. Need index ' + index + ' but only see ' + value.length + ' entries', value);
			}
			var result = _Json_runHelp(decoder.b, value[index]);
			return ($elm$core$Result$isOk(result)) ? result : $elm$core$Result$Err(A2($elm$json$Json$Decode$Index, index, result.a));

		case 8:
			if (typeof value !== 'object' || value === null || _Json_isArray(value))
			{
				return _Json_expecting('an OBJECT', value);
			}

			var keyValuePairs = _List_Nil;
			// TODO test perf of Object.keys and switch when support is good enough
			for (var key in value)
			{
				if (Object.prototype.hasOwnProperty.call(value, key))
				{
					var result = _Json_runHelp(decoder.b, value[key]);
					if (!$elm$core$Result$isOk(result))
					{
						return $elm$core$Result$Err(A2($elm$json$Json$Decode$Field, key, result.a));
					}
					keyValuePairs = _List_Cons(_Utils_Tuple2(key, result.a), keyValuePairs);
				}
			}
			return $elm$core$Result$Ok($elm$core$List$reverse(keyValuePairs));

		case 9:
			var answer = decoder.f;
			var decoders = decoder.g;
			for (var i = 0; i < decoders.length; i++)
			{
				var result = _Json_runHelp(decoders[i], value);
				if (!$elm$core$Result$isOk(result))
				{
					return result;
				}
				answer = answer(result.a);
			}
			return $elm$core$Result$Ok(answer);

		case 10:
			var result = _Json_runHelp(decoder.b, value);
			return (!$elm$core$Result$isOk(result))
				? result
				: _Json_runHelp(decoder.h(result.a), value);

		case 11:
			var errors = _List_Nil;
			for (var temp = decoder.g; temp.b; temp = temp.b) // WHILE_CONS
			{
				var result = _Json_runHelp(temp.a, value);
				if ($elm$core$Result$isOk(result))
				{
					return result;
				}
				errors = _List_Cons(result.a, errors);
			}
			return $elm$core$Result$Err($elm$json$Json$Decode$OneOf($elm$core$List$reverse(errors)));

		case 1:
			return $elm$core$Result$Err(A2($elm$json$Json$Decode$Failure, decoder.a, _Json_wrap(value)));

		case 0:
			return $elm$core$Result$Ok(decoder.a);
	}
}

function _Json_runArrayDecoder(decoder, value, toElmValue)
{
	var len = value.length;
	var array = new Array(len);
	for (var i = 0; i < len; i++)
	{
		var result = _Json_runHelp(decoder, value[i]);
		if (!$elm$core$Result$isOk(result))
		{
			return $elm$core$Result$Err(A2($elm$json$Json$Decode$Index, i, result.a));
		}
		array[i] = result.a;
	}
	return $elm$core$Result$Ok(toElmValue(array));
}

function _Json_isArray(value)
{
	return Array.isArray(value) || (typeof FileList !== 'undefined' && value instanceof FileList);
}

function _Json_toElmArray(array)
{
	return A2($elm$core$Array$initialize, array.length, function(i) { return array[i]; });
}

function _Json_expecting(type, value)
{
	return $elm$core$Result$Err(A2($elm$json$Json$Decode$Failure, 'Expecting ' + type, _Json_wrap(value)));
}


// EQUALITY

function _Json_equality(x, y)
{
	if (x === y)
	{
		return true;
	}

	if (x.$ !== y.$)
	{
		return false;
	}

	switch (x.$)
	{
		case 0:
		case 1:
			return x.a === y.a;

		case 2:
			return x.b === y.b;

		case 5:
			return x.c === y.c;

		case 3:
		case 4:
		case 8:
			return _Json_equality(x.b, y.b);

		case 6:
			return x.d === y.d && _Json_equality(x.b, y.b);

		case 7:
			return x.e === y.e && _Json_equality(x.b, y.b);

		case 9:
			return x.f === y.f && _Json_listEquality(x.g, y.g);

		case 10:
			return x.h === y.h && _Json_equality(x.b, y.b);

		case 11:
			return _Json_listEquality(x.g, y.g);
	}
}

function _Json_listEquality(aDecoders, bDecoders)
{
	var len = aDecoders.length;
	if (len !== bDecoders.length)
	{
		return false;
	}
	for (var i = 0; i < len; i++)
	{
		if (!_Json_equality(aDecoders[i], bDecoders[i]))
		{
			return false;
		}
	}
	return true;
}


// ENCODE

var _Json_encode = F2(function(indentLevel, value)
{
	return JSON.stringify(_Json_unwrap(value), null, indentLevel) + '';
});

function _Json_wrap(value) { return { $: 0, a: value }; }
function _Json_unwrap(value) { return value.a; }

function _Json_wrap_UNUSED(value) { return value; }
function _Json_unwrap_UNUSED(value) { return value; }

function _Json_emptyArray() { return []; }
function _Json_emptyObject() { return {}; }

var _Json_addField = F3(function(key, value, object)
{
	var unwrapped = _Json_unwrap(value);
	if (!(key === 'toJSON' && typeof unwrapped === 'function'))
	{
		object[key] = unwrapped;
	}
	return object;
});

function _Json_addEntry(func)
{
	return F2(function(entry, array)
	{
		array.push(_Json_unwrap(func(entry)));
		return array;
	});
}

var _Json_encodeNull = _Json_wrap(null);



// TASKS

function _Scheduler_succeed(value)
{
	return {
		$: 0,
		a: value
	};
}

function _Scheduler_fail(error)
{
	return {
		$: 1,
		a: error
	};
}

function _Scheduler_binding(callback)
{
	return {
		$: 2,
		b: callback,
		c: null
	};
}

var _Scheduler_andThen = F2(function(callback, task)
{
	return {
		$: 3,
		b: callback,
		d: task
	};
});

var _Scheduler_onError = F2(function(callback, task)
{
	return {
		$: 4,
		b: callback,
		d: task
	};
});

function _Scheduler_receive(callback)
{
	return {
		$: 5,
		b: callback
	};
}


// PROCESSES

var _Scheduler_guid = 0;

function _Scheduler_rawSpawn(task)
{
	var proc = {
		$: 0,
		e: _Scheduler_guid++,
		f: task,
		g: null,
		h: []
	};

	_Scheduler_enqueue(proc);

	return proc;
}

function _Scheduler_spawn(task)
{
	return _Scheduler_binding(function(callback) {
		callback(_Scheduler_succeed(_Scheduler_rawSpawn(task)));
	});
}

function _Scheduler_rawSend(proc, msg)
{
	proc.h.push(msg);
	_Scheduler_enqueue(proc);
}

var _Scheduler_send = F2(function(proc, msg)
{
	return _Scheduler_binding(function(callback) {
		_Scheduler_rawSend(proc, msg);
		callback(_Scheduler_succeed(_Utils_Tuple0));
	});
});

function _Scheduler_kill(proc)
{
	return _Scheduler_binding(function(callback) {
		var task = proc.f;
		if (task.$ === 2 && task.c)
		{
			task.c();
		}

		proc.f = null;

		callback(_Scheduler_succeed(_Utils_Tuple0));
	});
}


/* STEP PROCESSES

type alias Process =
  { $ : tag
  , id : unique_id
  , root : Task
  , stack : null | { $: SUCCEED | FAIL, a: callback, b: stack }
  , mailbox : [msg]
  }

*/


var _Scheduler_working = false;
var _Scheduler_queue = [];


function _Scheduler_enqueue(proc)
{
	_Scheduler_queue.push(proc);
	if (_Scheduler_working)
	{
		return;
	}
	_Scheduler_working = true;
	while (proc = _Scheduler_queue.shift())
	{
		_Scheduler_step(proc);
	}
	_Scheduler_working = false;
}


function _Scheduler_step(proc)
{
	while (proc.f)
	{
		var rootTag = proc.f.$;
		if (rootTag === 0 || rootTag === 1)
		{
			while (proc.g && proc.g.$ !== rootTag)
			{
				proc.g = proc.g.i;
			}
			if (!proc.g)
			{
				return;
			}
			proc.f = proc.g.b(proc.f.a);
			proc.g = proc.g.i;
		}
		else if (rootTag === 2)
		{
			proc.f.c = proc.f.b(function(newRoot) {
				proc.f = newRoot;
				_Scheduler_enqueue(proc);
			});
			return;
		}
		else if (rootTag === 5)
		{
			if (proc.h.length === 0)
			{
				return;
			}
			proc.f = proc.f.b(proc.h.shift());
		}
		else // if (rootTag === 3 || rootTag === 4)
		{
			proc.g = {
				$: rootTag === 3 ? 0 : 1,
				b: proc.f.b,
				i: proc.g
			};
			proc.f = proc.f.d;
		}
	}
}



function _Process_sleep(time)
{
	return _Scheduler_binding(function(callback) {
		var id = setTimeout(function() {
			callback(_Scheduler_succeed(_Utils_Tuple0));
		}, time);

		return function() { clearTimeout(id); };
	});
}




// PROGRAMS


var _Platform_worker = F4(function(impl, flagDecoder, debugMetadata, args)
{
	return _Platform_initialize(
		flagDecoder,
		args,
		impl.init,
		impl.update,
		impl.subscriptions,
		function() { return function() {} }
	);
});



// INITIALIZE A PROGRAM


function _Platform_initialize(flagDecoder, args, init, update, subscriptions, stepperBuilder)
{
	var result = A2(_Json_run, flagDecoder, _Json_wrap(args ? args['flags'] : undefined));
	$elm$core$Result$isOk(result) || _Debug_crash(2 /**/, _Json_errorToString(result.a) /**/);
	var managers = {};
	var initPair = init(result.a);
	var model = initPair.a;
	var stepper = stepperBuilder(sendToApp, model);
	var ports = _Platform_setupEffects(managers, sendToApp);

	function sendToApp(msg, viewMetadata)
	{
		var pair = A2(update, msg, model);
		stepper(model = pair.a, viewMetadata);
		_Platform_enqueueEffects(managers, pair.b, subscriptions(model));
	}

	_Platform_enqueueEffects(managers, initPair.b, subscriptions(model));

	return ports ? { ports: ports } : {};
}



// TRACK PRELOADS
//
// This is used by code in elm/browser and elm/http
// to register any HTTP requests that are triggered by init.
//


var _Platform_preload;


function _Platform_registerPreload(url)
{
	_Platform_preload.add(url);
}



// EFFECT MANAGERS


var _Platform_effectManagers = {};


function _Platform_setupEffects(managers, sendToApp)
{
	var ports;

	// setup all necessary effect managers
	for (var key in _Platform_effectManagers)
	{
		var manager = _Platform_effectManagers[key];

		if (manager.a)
		{
			ports = ports || {};
			ports[key] = manager.a(key, sendToApp);
		}

		managers[key] = _Platform_instantiateManager(manager, sendToApp);
	}

	return ports;
}


function _Platform_createManager(init, onEffects, onSelfMsg, cmdMap, subMap)
{
	return {
		b: init,
		c: onEffects,
		d: onSelfMsg,
		e: cmdMap,
		f: subMap
	};
}


function _Platform_instantiateManager(info, sendToApp)
{
	var router = {
		g: sendToApp,
		h: undefined
	};

	var onEffects = info.c;
	var onSelfMsg = info.d;
	var cmdMap = info.e;
	var subMap = info.f;

	function loop(state)
	{
		return A2(_Scheduler_andThen, loop, _Scheduler_receive(function(msg)
		{
			var value = msg.a;

			if (msg.$ === 0)
			{
				return A3(onSelfMsg, router, value, state);
			}

			return cmdMap && subMap
				? A4(onEffects, router, value.i, value.j, state)
				: A3(onEffects, router, cmdMap ? value.i : value.j, state);
		}));
	}

	return router.h = _Scheduler_rawSpawn(A2(_Scheduler_andThen, loop, info.b));
}



// ROUTING


var _Platform_sendToApp = F2(function(router, msg)
{
	return _Scheduler_binding(function(callback)
	{
		router.g(msg);
		callback(_Scheduler_succeed(_Utils_Tuple0));
	});
});


var _Platform_sendToSelf = F2(function(router, msg)
{
	return A2(_Scheduler_send, router.h, {
		$: 0,
		a: msg
	});
});



// BAGS


function _Platform_leaf(home)
{
	return function(value)
	{
		return {
			$: 1,
			k: home,
			l: value
		};
	};
}


function _Platform_batch(list)
{
	return {
		$: 2,
		m: list
	};
}


var _Platform_map = F2(function(tagger, bag)
{
	return {
		$: 3,
		n: tagger,
		o: bag
	}
});



// PIPE BAGS INTO EFFECT MANAGERS
//
// Effects must be queued!
//
// Say your init contains a synchronous command, like Time.now or Time.here
//
//   - This will produce a batch of effects (FX_1)
//   - The synchronous task triggers the subsequent `update` call
//   - This will produce a batch of effects (FX_2)
//
// If we just start dispatching FX_2, subscriptions from FX_2 can be processed
// before subscriptions from FX_1. No good! Earlier versions of this code had
// this problem, leading to these reports:
//
//   https://github.com/elm/core/issues/980
//   https://github.com/elm/core/pull/981
//   https://github.com/elm/compiler/issues/1776
//
// The queue is necessary to avoid ordering issues for synchronous commands.


// Why use true/false here? Why not just check the length of the queue?
// The goal is to detect "are we currently dispatching effects?" If we
// are, we need to bail and let the ongoing while loop handle things.
//
// Now say the queue has 1 element. When we dequeue the final element,
// the queue will be empty, but we are still actively dispatching effects.
// So you could get queue jumping in a really tricky category of cases.
//
var _Platform_effectsQueue = [];
var _Platform_effectsActive = false;


function _Platform_enqueueEffects(managers, cmdBag, subBag)
{
	_Platform_effectsQueue.push({ p: managers, q: cmdBag, r: subBag });

	if (_Platform_effectsActive) return;

	_Platform_effectsActive = true;
	for (var fx; fx = _Platform_effectsQueue.shift(); )
	{
		_Platform_dispatchEffects(fx.p, fx.q, fx.r);
	}
	_Platform_effectsActive = false;
}


function _Platform_dispatchEffects(managers, cmdBag, subBag)
{
	var effectsDict = {};
	_Platform_gatherEffects(true, cmdBag, effectsDict, null);
	_Platform_gatherEffects(false, subBag, effectsDict, null);

	for (var home in managers)
	{
		_Scheduler_rawSend(managers[home], {
			$: 'fx',
			a: effectsDict[home] || { i: _List_Nil, j: _List_Nil }
		});
	}
}


function _Platform_gatherEffects(isCmd, bag, effectsDict, taggers)
{
	switch (bag.$)
	{
		case 1:
			var home = bag.k;
			var effect = _Platform_toEffect(isCmd, home, taggers, bag.l);
			effectsDict[home] = _Platform_insert(isCmd, effect, effectsDict[home]);
			return;

		case 2:
			for (var list = bag.m; list.b; list = list.b) // WHILE_CONS
			{
				_Platform_gatherEffects(isCmd, list.a, effectsDict, taggers);
			}
			return;

		case 3:
			_Platform_gatherEffects(isCmd, bag.o, effectsDict, {
				s: bag.n,
				t: taggers
			});
			return;
	}
}


function _Platform_toEffect(isCmd, home, taggers, value)
{
	function applyTaggers(x)
	{
		for (var temp = taggers; temp; temp = temp.t)
		{
			x = temp.s(x);
		}
		return x;
	}

	var map = isCmd
		? _Platform_effectManagers[home].e
		: _Platform_effectManagers[home].f;

	return A2(map, applyTaggers, value)
}


function _Platform_insert(isCmd, newEffect, effects)
{
	effects = effects || { i: _List_Nil, j: _List_Nil };

	isCmd
		? (effects.i = _List_Cons(newEffect, effects.i))
		: (effects.j = _List_Cons(newEffect, effects.j));

	return effects;
}



// PORTS


function _Platform_checkPortName(name)
{
	if (_Platform_effectManagers[name])
	{
		_Debug_crash(3, name)
	}
}



// OUTGOING PORTS


function _Platform_outgoingPort(name, converter)
{
	_Platform_checkPortName(name);
	_Platform_effectManagers[name] = {
		e: _Platform_outgoingPortMap,
		u: converter,
		a: _Platform_setupOutgoingPort
	};
	return _Platform_leaf(name);
}


var _Platform_outgoingPortMap = F2(function(tagger, value) { return value; });


function _Platform_setupOutgoingPort(name)
{
	var subs = [];
	var converter = _Platform_effectManagers[name].u;

	// CREATE MANAGER

	var init = _Process_sleep(0);

	_Platform_effectManagers[name].b = init;
	_Platform_effectManagers[name].c = F3(function(router, cmdList, state)
	{
		for ( ; cmdList.b; cmdList = cmdList.b) // WHILE_CONS
		{
			// grab a separate reference to subs in case unsubscribe is called
			var currentSubs = subs;
			var value = _Json_unwrap(converter(cmdList.a));
			for (var i = 0; i < currentSubs.length; i++)
			{
				currentSubs[i](value);
			}
		}
		return init;
	});

	// PUBLIC API

	function subscribe(callback)
	{
		subs.push(callback);
	}

	function unsubscribe(callback)
	{
		// copy subs into a new array in case unsubscribe is called within a
		// subscribed callback
		subs = subs.slice();
		var index = subs.indexOf(callback);
		if (index >= 0)
		{
			subs.splice(index, 1);
		}
	}

	return {
		subscribe: subscribe,
		unsubscribe: unsubscribe
	};
}



// INCOMING PORTS


function _Platform_incomingPort(name, converter)
{
	_Platform_checkPortName(name);
	_Platform_effectManagers[name] = {
		f: _Platform_incomingPortMap,
		u: converter,
		a: _Platform_setupIncomingPort
	};
	return _Platform_leaf(name);
}


var _Platform_incomingPortMap = F2(function(tagger, finalTagger)
{
	return function(value)
	{
		return tagger(finalTagger(value));
	};
});


function _Platform_setupIncomingPort(name, sendToApp)
{
	var subs = _List_Nil;
	var converter = _Platform_effectManagers[name].u;

	// CREATE MANAGER

	var init = _Scheduler_succeed(null);

	_Platform_effectManagers[name].b = init;
	_Platform_effectManagers[name].c = F3(function(router, subList, state)
	{
		subs = subList;
		return init;
	});

	// PUBLIC API

	function send(incomingValue)
	{
		var result = A2(_Json_run, converter, _Json_wrap(incomingValue));

		$elm$core$Result$isOk(result) || _Debug_crash(4, name, result.a);

		var value = result.a;
		for (var temp = subs; temp.b; temp = temp.b) // WHILE_CONS
		{
			sendToApp(temp.a(value));
		}
	}

	return { send: send };
}



// EXPORT ELM MODULES
//
// Have DEBUG and PROD versions so that we can (1) give nicer errors in
// debug mode and (2) not pay for the bits needed for that in prod mode.
//


function _Platform_export_UNUSED(exports)
{
	scope['Elm']
		? _Platform_mergeExportsProd(scope['Elm'], exports)
		: scope['Elm'] = exports;
}


function _Platform_mergeExportsProd(obj, exports)
{
	for (var name in exports)
	{
		(name in obj)
			? (name == 'init')
				? _Debug_crash(6)
				: _Platform_mergeExportsProd(obj[name], exports[name])
			: (obj[name] = exports[name]);
	}
}


function _Platform_export(exports)
{
	scope['Elm']
		? _Platform_mergeExportsDebug('Elm', scope['Elm'], exports)
		: scope['Elm'] = exports;
}


function _Platform_mergeExportsDebug(moduleName, obj, exports)
{
	for (var name in exports)
	{
		(name in obj)
			? (name == 'init')
				? _Debug_crash(6, moduleName)
				: _Platform_mergeExportsDebug(moduleName + '.' + name, obj[name], exports[name])
			: (obj[name] = exports[name]);
	}
}



var _Bitwise_and = F2(function(a, b)
{
	return a & b;
});

var _Bitwise_or = F2(function(a, b)
{
	return a | b;
});

var _Bitwise_xor = F2(function(a, b)
{
	return a ^ b;
});

function _Bitwise_complement(a)
{
	return ~a;
};

var _Bitwise_shiftLeftBy = F2(function(offset, a)
{
	return a << offset;
});

var _Bitwise_shiftRightBy = F2(function(offset, a)
{
	return a >> offset;
});

var _Bitwise_shiftRightZfBy = F2(function(offset, a)
{
	return a >>> offset;
});
var $elm$core$Basics$EQ = {$: 'EQ'};
var $elm$core$Basics$LT = {$: 'LT'};
var $elm$core$List$cons = _List_cons;
var $elm$core$Elm$JsArray$foldr = _JsArray_foldr;
var $elm$core$Array$foldr = F3(
	function (func, baseCase, _v0) {
		var tree = _v0.c;
		var tail = _v0.d;
		var helper = F2(
			function (node, acc) {
				if (node.$ === 'SubTree') {
					var subTree = node.a;
					return A3($elm$core$Elm$JsArray$foldr, helper, acc, subTree);
				} else {
					var values = node.a;
					return A3($elm$core$Elm$JsArray$foldr, func, acc, values);
				}
			});
		return A3(
			$elm$core$Elm$JsArray$foldr,
			helper,
			A3($elm$core$Elm$JsArray$foldr, func, baseCase, tail),
			tree);
	});
var $elm$core$Array$toList = function (array) {
	return A3($elm$core$Array$foldr, $elm$core$List$cons, _List_Nil, array);
};
var $elm$core$Dict$foldr = F3(
	function (func, acc, t) {
		foldr:
		while (true) {
			if (t.$ === 'RBEmpty_elm_builtin') {
				return acc;
			} else {
				var key = t.b;
				var value = t.c;
				var left = t.d;
				var right = t.e;
				var $temp$func = func,
					$temp$acc = A3(
					func,
					key,
					value,
					A3($elm$core$Dict$foldr, func, acc, right)),
					$temp$t = left;
				func = $temp$func;
				acc = $temp$acc;
				t = $temp$t;
				continue foldr;
			}
		}
	});
var $elm$core$Dict$toList = function (dict) {
	return A3(
		$elm$core$Dict$foldr,
		F3(
			function (key, value, list) {
				return A2(
					$elm$core$List$cons,
					_Utils_Tuple2(key, value),
					list);
			}),
		_List_Nil,
		dict);
};
var $elm$core$Dict$keys = function (dict) {
	return A3(
		$elm$core$Dict$foldr,
		F3(
			function (key, value, keyList) {
				return A2($elm$core$List$cons, key, keyList);
			}),
		_List_Nil,
		dict);
};
var $elm$core$Set$toList = function (_v0) {
	var dict = _v0.a;
	return $elm$core$Dict$keys(dict);
};
var $elm$core$Basics$GT = {$: 'GT'};
var $elm$core$Basics$identity = function (x) {
	return x;
};
var $author$project$StateExport$GotRequest = function (a) {
	return {$: 'GotRequest', a: a};
};
var $elm$core$Maybe$Nothing = {$: 'Nothing'};
var $elm$core$Result$Err = function (a) {
	return {$: 'Err', a: a};
};
var $elm$json$Json$Decode$Failure = F2(
	function (a, b) {
		return {$: 'Failure', a: a, b: b};
	});
var $elm$json$Json$Decode$Field = F2(
	function (a, b) {
		return {$: 'Field', a: a, b: b};
	});
var $elm$json$Json$Decode$Index = F2(
	function (a, b) {
		return {$: 'Index', a: a, b: b};
	});
var $elm$core$Result$Ok = function (a) {
	return {$: 'Ok', a: a};
};
var $elm$json$Json$Decode$OneOf = function (a) {
	return {$: 'OneOf', a: a};
};
var $elm$core$Basics$False = {$: 'False'};
var $elm$core$Basics$add = _Basics_add;
var $elm$core$Maybe$Just = function (a) {
	return {$: 'Just', a: a};
};
var $elm$core$String$all = _String_all;
var $elm$core$Basics$and = _Basics_and;
var $elm$core$Basics$append = _Utils_append;
var $elm$json$Json$Encode$encode = _Json_encode;
var $elm$core$String$fromInt = _String_fromNumber;
var $elm$core$String$join = F2(
	function (sep, chunks) {
		return A2(
			_String_join,
			sep,
			_List_toArray(chunks));
	});
var $elm$core$String$split = F2(
	function (sep, string) {
		return _List_fromArray(
			A2(_String_split, sep, string));
	});
var $elm$json$Json$Decode$indent = function (str) {
	return A2(
		$elm$core$String$join,
		'\n    ',
		A2($elm$core$String$split, '\n', str));
};
var $elm$core$List$foldl = F3(
	function (func, acc, list) {
		foldl:
		while (true) {
			if (!list.b) {
				return acc;
			} else {
				var x = list.a;
				var xs = list.b;
				var $temp$func = func,
					$temp$acc = A2(func, x, acc),
					$temp$list = xs;
				func = $temp$func;
				acc = $temp$acc;
				list = $temp$list;
				continue foldl;
			}
		}
	});
var $elm$core$List$length = function (xs) {
	return A3(
		$elm$core$List$foldl,
		F2(
			function (_v0, i) {
				return i + 1;
			}),
		0,
		xs);
};
var $elm$core$List$map2 = _List_map2;
var $elm$core$Basics$le = _Utils_le;
var $elm$core$Basics$sub = _Basics_sub;
var $elm$core$List$rangeHelp = F3(
	function (lo, hi, list) {
		rangeHelp:
		while (true) {
			if (_Utils_cmp(lo, hi) < 1) {
				var $temp$lo = lo,
					$temp$hi = hi - 1,
					$temp$list = A2($elm$core$List$cons, hi, list);
				lo = $temp$lo;
				hi = $temp$hi;
				list = $temp$list;
				continue rangeHelp;
			} else {
				return list;
			}
		}
	});
var $elm$core$List$range = F2(
	function (lo, hi) {
		return A3($elm$core$List$rangeHelp, lo, hi, _List_Nil);
	});
var $elm$core$List$indexedMap = F2(
	function (f, xs) {
		return A3(
			$elm$core$List$map2,
			f,
			A2(
				$elm$core$List$range,
				0,
				$elm$core$List$length(xs) - 1),
			xs);
	});
var $elm$core$Char$toCode = _Char_toCode;
var $elm$core$Char$isLower = function (_char) {
	var code = $elm$core$Char$toCode(_char);
	return (97 <= code) && (code <= 122);
};
var $elm$core$Char$isUpper = function (_char) {
	var code = $elm$core$Char$toCode(_char);
	return (code <= 90) && (65 <= code);
};
var $elm$core$Basics$or = _Basics_or;
var $elm$core$Char$isAlpha = function (_char) {
	return $elm$core$Char$isLower(_char) || $elm$core$Char$isUpper(_char);
};
var $elm$core$Char$isDigit = function (_char) {
	var code = $elm$core$Char$toCode(_char);
	return (code <= 57) && (48 <= code);
};
var $elm$core$Char$isAlphaNum = function (_char) {
	return $elm$core$Char$isLower(_char) || ($elm$core$Char$isUpper(_char) || $elm$core$Char$isDigit(_char));
};
var $elm$core$List$reverse = function (list) {
	return A3($elm$core$List$foldl, $elm$core$List$cons, _List_Nil, list);
};
var $elm$core$String$uncons = _String_uncons;
var $elm$json$Json$Decode$errorOneOf = F2(
	function (i, error) {
		return '\n\n(' + ($elm$core$String$fromInt(i + 1) + (') ' + $elm$json$Json$Decode$indent(
			$elm$json$Json$Decode$errorToString(error))));
	});
var $elm$json$Json$Decode$errorToString = function (error) {
	return A2($elm$json$Json$Decode$errorToStringHelp, error, _List_Nil);
};
var $elm$json$Json$Decode$errorToStringHelp = F2(
	function (error, context) {
		errorToStringHelp:
		while (true) {
			switch (error.$) {
				case 'Field':
					var f = error.a;
					var err = error.b;
					var isSimple = function () {
						var _v1 = $elm$core$String$uncons(f);
						if (_v1.$ === 'Nothing') {
							return false;
						} else {
							var _v2 = _v1.a;
							var _char = _v2.a;
							var rest = _v2.b;
							return $elm$core$Char$isAlpha(_char) && A2($elm$core$String$all, $elm$core$Char$isAlphaNum, rest);
						}
					}();
					var fieldName = isSimple ? ('.' + f) : ('[\'' + (f + '\']'));
					var $temp$error = err,
						$temp$context = A2($elm$core$List$cons, fieldName, context);
					error = $temp$error;
					context = $temp$context;
					continue errorToStringHelp;
				case 'Index':
					var i = error.a;
					var err = error.b;
					var indexName = '[' + ($elm$core$String$fromInt(i) + ']');
					var $temp$error = err,
						$temp$context = A2($elm$core$List$cons, indexName, context);
					error = $temp$error;
					context = $temp$context;
					continue errorToStringHelp;
				case 'OneOf':
					var errors = error.a;
					if (!errors.b) {
						return 'Ran into a Json.Decode.oneOf with no possibilities' + function () {
							if (!context.b) {
								return '!';
							} else {
								return ' at json' + A2(
									$elm$core$String$join,
									'',
									$elm$core$List$reverse(context));
							}
						}();
					} else {
						if (!errors.b.b) {
							var err = errors.a;
							var $temp$error = err,
								$temp$context = context;
							error = $temp$error;
							context = $temp$context;
							continue errorToStringHelp;
						} else {
							var starter = function () {
								if (!context.b) {
									return 'Json.Decode.oneOf';
								} else {
									return 'The Json.Decode.oneOf at json' + A2(
										$elm$core$String$join,
										'',
										$elm$core$List$reverse(context));
								}
							}();
							var introduction = starter + (' failed in the following ' + ($elm$core$String$fromInt(
								$elm$core$List$length(errors)) + ' ways:'));
							return A2(
								$elm$core$String$join,
								'\n\n',
								A2(
									$elm$core$List$cons,
									introduction,
									A2($elm$core$List$indexedMap, $elm$json$Json$Decode$errorOneOf, errors)));
						}
					}
				default:
					var msg = error.a;
					var json = error.b;
					var introduction = function () {
						if (!context.b) {
							return 'Problem with the given value:\n\n';
						} else {
							return 'Problem with the value at json' + (A2(
								$elm$core$String$join,
								'',
								$elm$core$List$reverse(context)) + ':\n\n    ');
						}
					}();
					return introduction + ($elm$json$Json$Decode$indent(
						A2($elm$json$Json$Encode$encode, 4, json)) + ('\n\n' + msg));
			}
		}
	});
var $elm$core$Array$branchFactor = 32;
var $elm$core$Array$Array_elm_builtin = F4(
	function (a, b, c, d) {
		return {$: 'Array_elm_builtin', a: a, b: b, c: c, d: d};
	});
var $elm$core$Elm$JsArray$empty = _JsArray_empty;
var $elm$core$Basics$ceiling = _Basics_ceiling;
var $elm$core$Basics$fdiv = _Basics_fdiv;
var $elm$core$Basics$logBase = F2(
	function (base, number) {
		return _Basics_log(number) / _Basics_log(base);
	});
var $elm$core$Basics$toFloat = _Basics_toFloat;
var $elm$core$Array$shiftStep = $elm$core$Basics$ceiling(
	A2($elm$core$Basics$logBase, 2, $elm$core$Array$branchFactor));
var $elm$core$Array$empty = A4($elm$core$Array$Array_elm_builtin, 0, $elm$core$Array$shiftStep, $elm$core$Elm$JsArray$empty, $elm$core$Elm$JsArray$empty);
var $elm$core$Elm$JsArray$initialize = _JsArray_initialize;
var $elm$core$Array$Leaf = function (a) {
	return {$: 'Leaf', a: a};
};
var $elm$core$Basics$apL = F2(
	function (f, x) {
		return f(x);
	});
var $elm$core$Basics$apR = F2(
	function (x, f) {
		return f(x);
	});
var $elm$core$Basics$eq = _Utils_equal;
var $elm$core$Basics$floor = _Basics_floor;
var $elm$core$Elm$JsArray$length = _JsArray_length;
var $elm$core$Basics$gt = _Utils_gt;
var $elm$core$Basics$max = F2(
	function (x, y) {
		return (_Utils_cmp(x, y) > 0) ? x : y;
	});
var $elm$core$Basics$mul = _Basics_mul;
var $elm$core$Array$SubTree = function (a) {
	return {$: 'SubTree', a: a};
};
var $elm$core$Elm$JsArray$initializeFromList = _JsArray_initializeFromList;
var $elm$core$Array$compressNodes = F2(
	function (nodes, acc) {
		compressNodes:
		while (true) {
			var _v0 = A2($elm$core$Elm$JsArray$initializeFromList, $elm$core$Array$branchFactor, nodes);
			var node = _v0.a;
			var remainingNodes = _v0.b;
			var newAcc = A2(
				$elm$core$List$cons,
				$elm$core$Array$SubTree(node),
				acc);
			if (!remainingNodes.b) {
				return $elm$core$List$reverse(newAcc);
			} else {
				var $temp$nodes = remainingNodes,
					$temp$acc = newAcc;
				nodes = $temp$nodes;
				acc = $temp$acc;
				continue compressNodes;
			}
		}
	});
var $elm$core$Tuple$first = function (_v0) {
	var x = _v0.a;
	return x;
};
var $elm$core$Array$treeFromBuilder = F2(
	function (nodeList, nodeListSize) {
		treeFromBuilder:
		while (true) {
			var newNodeSize = $elm$core$Basics$ceiling(nodeListSize / $elm$core$Array$branchFactor);
			if (newNodeSize === 1) {
				return A2($elm$core$Elm$JsArray$initializeFromList, $elm$core$Array$branchFactor, nodeList).a;
			} else {
				var $temp$nodeList = A2($elm$core$Array$compressNodes, nodeList, _List_Nil),
					$temp$nodeListSize = newNodeSize;
				nodeList = $temp$nodeList;
				nodeListSize = $temp$nodeListSize;
				continue treeFromBuilder;
			}
		}
	});
var $elm$core$Array$builderToArray = F2(
	function (reverseNodeList, builder) {
		if (!builder.nodeListSize) {
			return A4(
				$elm$core$Array$Array_elm_builtin,
				$elm$core$Elm$JsArray$length(builder.tail),
				$elm$core$Array$shiftStep,
				$elm$core$Elm$JsArray$empty,
				builder.tail);
		} else {
			var treeLen = builder.nodeListSize * $elm$core$Array$branchFactor;
			var depth = $elm$core$Basics$floor(
				A2($elm$core$Basics$logBase, $elm$core$Array$branchFactor, treeLen - 1));
			var correctNodeList = reverseNodeList ? $elm$core$List$reverse(builder.nodeList) : builder.nodeList;
			var tree = A2($elm$core$Array$treeFromBuilder, correctNodeList, builder.nodeListSize);
			return A4(
				$elm$core$Array$Array_elm_builtin,
				$elm$core$Elm$JsArray$length(builder.tail) + treeLen,
				A2($elm$core$Basics$max, 5, depth * $elm$core$Array$shiftStep),
				tree,
				builder.tail);
		}
	});
var $elm$core$Basics$idiv = _Basics_idiv;
var $elm$core$Basics$lt = _Utils_lt;
var $elm$core$Array$initializeHelp = F5(
	function (fn, fromIndex, len, nodeList, tail) {
		initializeHelp:
		while (true) {
			if (fromIndex < 0) {
				return A2(
					$elm$core$Array$builderToArray,
					false,
					{nodeList: nodeList, nodeListSize: (len / $elm$core$Array$branchFactor) | 0, tail: tail});
			} else {
				var leaf = $elm$core$Array$Leaf(
					A3($elm$core$Elm$JsArray$initialize, $elm$core$Array$branchFactor, fromIndex, fn));
				var $temp$fn = fn,
					$temp$fromIndex = fromIndex - $elm$core$Array$branchFactor,
					$temp$len = len,
					$temp$nodeList = A2($elm$core$List$cons, leaf, nodeList),
					$temp$tail = tail;
				fn = $temp$fn;
				fromIndex = $temp$fromIndex;
				len = $temp$len;
				nodeList = $temp$nodeList;
				tail = $temp$tail;
				continue initializeHelp;
			}
		}
	});
var $elm$core$Basics$remainderBy = _Basics_remainderBy;
var $elm$core$Array$initialize = F2(
	function (len, fn) {
		if (len <= 0) {
			return $elm$core$Array$empty;
		} else {
			var tailLen = len % $elm$core$Array$branchFactor;
			var tail = A3($elm$core$Elm$JsArray$initialize, tailLen, len - tailLen, fn);
			var initialFromIndex = (len - tailLen) - $elm$core$Array$branchFactor;
			return A5($elm$core$Array$initializeHelp, fn, initialFromIndex, len, _List_Nil, tail);
		}
	});
var $elm$core$Basics$True = {$: 'True'};
var $elm$core$Result$isOk = function (result) {
	if (result.$ === 'Ok') {
		return true;
	} else {
		return false;
	}
};
var $elm$core$Platform$Cmd$batch = _Platform_batch;
var $elm$core$Platform$Cmd$none = $elm$core$Platform$Cmd$batch(_List_Nil);
var $elm$json$Json$Decode$value = _Json_decodeValue;
var $author$project$StateExport$request = _Platform_incomingPort('request', $elm$json$Json$Decode$value);
var $elm$json$Json$Decode$succeed = _Json_succeed;
var $elm$core$Maybe$andThen = F2(
	function (callback, maybeValue) {
		if (maybeValue.$ === 'Just') {
			var value = maybeValue.a;
			return callback(value);
		} else {
			return $elm$core$Maybe$Nothing;
		}
	});
var $elm$json$Json$Encode$bool = _Json_wrap;
var $elm$json$Json$Encode$float = _Json_wrap;
var $elm$json$Json$Encode$list = F2(
	function (func, entries) {
		return _Json_wrap(
			A3(
				$elm$core$List$foldl,
				_Json_addEntry(func),
				_Json_emptyArray(_Utils_Tuple0),
				entries));
	});
var $elm$json$Json$Encode$null = _Json_encodeNull;
var $elm$json$Json$Encode$object = function (pairs) {
	return _Json_wrap(
		A3(
			$elm$core$List$foldl,
			F2(
				function (_v0, obj) {
					var k = _v0.a;
					var v = _v0.b;
					return A3(_Json_addField, k, v, obj);
				}),
			_Json_emptyObject(_Utils_Tuple0),
			pairs));
};
var $elm$json$Json$Encode$string = _Json_wrap;
var $author$project$StateExport$alternativesAnswer = F2(
	function (positionField, many) {
		var best = A3(
			$elm$core$List$foldl,
			F2(
				function (_v3, acc) {
					var label = _v3.a;
					var r = _v3.b;
					if (acc.$ === 'Just') {
						var _v5 = acc.a;
						var bestValue = _v5.b;
						return (_Utils_cmp(r.objective, bestValue + 1.0e-12) > 0) ? $elm$core$Maybe$Just(
							_Utils_Tuple2(label, r.objective)) : acc;
					} else {
						return $elm$core$Maybe$Just(
							_Utils_Tuple2(label, r.objective));
					}
				}),
			$elm$core$Maybe$Nothing,
			many);
		return $elm$json$Json$Encode$object(
			_List_fromArray(
				[
					positionField,
					_Utils_Tuple2(
					'alternatives',
					A2(
						$elm$json$Json$Encode$list,
						function (_v0) {
							var label = _v0.a;
							var r = _v0.b;
							return $elm$json$Json$Encode$object(
								A2(
									$elm$core$List$cons,
									_Utils_Tuple2(
										'label',
										$elm$json$Json$Encode$string(label)),
									r.fields));
						},
						many)),
					_Utils_Tuple2(
					'best',
					function () {
						if (best.$ === 'Just') {
							var _v2 = best.a;
							var label = _v2.a;
							var chance = _v2.b;
							return $elm$json$Json$Encode$object(
								_List_fromArray(
									[
										_Utils_Tuple2(
										'label',
										$elm$json$Json$Encode$string(label)),
										_Utils_Tuple2(
										'chanceOfFirstGoal',
										$elm$json$Json$Encode$float(chance))
									]));
						} else {
							return $elm$json$Json$Encode$null;
						}
					}())
				]));
	});
var $elm$json$Json$Decode$map2 = _Json_map2;
var $author$project$StateExport$andMap = F2(
	function (value, fn) {
		return A3(
			$elm$json$Json$Decode$map2,
			F2(
				function (f, x) {
					return f(x);
				}),
			fn,
			value);
	});
var $elm$core$Result$andThen = F2(
	function (callback, result) {
		if (result.$ === 'Ok') {
			var value = result.a;
			return callback(value);
		} else {
			var msg = result.a;
			return $elm$core$Result$Err(msg);
		}
	});
var $elm$json$Json$Decode$bool = _Json_decodeBool;
var $elm$core$List$any = F2(
	function (isOkay, list) {
		any:
		while (true) {
			if (!list.b) {
				return false;
			} else {
				var x = list.a;
				var xs = list.b;
				if (isOkay(x)) {
					return true;
				} else {
					var $temp$isOkay = isOkay,
						$temp$list = xs;
					isOkay = $temp$isOkay;
					list = $temp$list;
					continue any;
				}
			}
		}
	});
var $author$project$Chain$DiscardAny = function (a) {
	return {$: 'DiscardAny', a: a};
};
var $author$project$Chain$FromBottom = {$: 'FromBottom'};
var $author$project$Chain$FromTop = {$: 'FromTop'};
var $author$project$Chain$HandSizeZ = {$: 'HandSizeZ'};
var $author$project$Chain$InHand = {$: 'InHand'};
var $author$project$Chain$Move = function (a) {
	return {$: 'Move', a: a};
};
var $author$project$Chain$PBoard = {$: 'PBoard'};
var $author$project$Chain$PBottom = {$: 'PBottom'};
var $author$project$Chain$PDeck = {$: 'PDeck'};
var $author$project$Chain$PDiscard = {$: 'PDiscard'};
var $author$project$Chain$PHand = {$: 'PHand'};
var $author$project$Chain$PRevealed = {$: 'PRevealed'};
var $author$project$Chain$Prize = function (a) {
	return {$: 'Prize', a: a};
};
var $author$project$Chain$Rest = function (a) {
	return {$: 'Rest', a: a};
};
var $author$project$Chain$Reveal = F2(
	function (a, b) {
		return {$: 'Reveal', a: a, b: b};
	});
var $author$project$Chain$Shuffle = {$: 'Shuffle'};
var $elm$core$List$foldrHelper = F4(
	function (fn, acc, ctr, ls) {
		if (!ls.b) {
			return acc;
		} else {
			var a = ls.a;
			var r1 = ls.b;
			if (!r1.b) {
				return A2(fn, a, acc);
			} else {
				var b = r1.a;
				var r2 = r1.b;
				if (!r2.b) {
					return A2(
						fn,
						a,
						A2(fn, b, acc));
				} else {
					var c = r2.a;
					var r3 = r2.b;
					if (!r3.b) {
						return A2(
							fn,
							a,
							A2(
								fn,
								b,
								A2(fn, c, acc)));
					} else {
						var d = r3.a;
						var r4 = r3.b;
						var res = (ctr > 500) ? A3(
							$elm$core$List$foldl,
							fn,
							acc,
							$elm$core$List$reverse(r4)) : A4($elm$core$List$foldrHelper, fn, acc, ctr + 1, r4);
						return A2(
							fn,
							a,
							A2(
								fn,
								b,
								A2(
									fn,
									c,
									A2(fn, d, res))));
					}
				}
			}
		}
	});
var $elm$core$List$foldr = F3(
	function (fn, acc, ls) {
		return A4($elm$core$List$foldrHelper, fn, acc, 0, ls);
	});
var $elm$core$List$append = F2(
	function (xs, ys) {
		if (!ys.b) {
			return xs;
		} else {
			return A3($elm$core$List$foldr, $elm$core$List$cons, ys, xs);
		}
	});
var $elm$core$List$concat = function (lists) {
	return A3($elm$core$List$foldr, $elm$core$List$append, _List_Nil, lists);
};
var $elm$core$List$map = F2(
	function (f, xs) {
		return A3(
			$elm$core$List$foldr,
			F2(
				function (x, acc) {
					return A2(
						$elm$core$List$cons,
						f(x),
						acc);
				}),
			_List_Nil,
			xs);
	});
var $elm$core$List$concatMap = F2(
	function (f, list) {
		return $elm$core$List$concat(
			A2($elm$core$List$map, f, list));
	});
var $elm$core$List$filter = F2(
	function (isGood, list) {
		return A3(
			$elm$core$List$foldr,
			F2(
				function (x, xs) {
					return isGood(x) ? A2($elm$core$List$cons, x, xs) : xs;
				}),
			_List_Nil,
			list);
	});
var $elm$core$String$length = _String_length;
var $elm$core$String$slice = _String_slice;
var $elm$core$String$dropLeft = F2(
	function (n, string) {
		return (n < 1) ? string : A3(
			$elm$core$String$slice,
			n,
			$elm$core$String$length(string),
			string);
	});
var $elm$core$String$endsWith = _String_endsWith;
var $elm$core$String$filter = _String_filter;
var $elm$core$Basics$neq = _Utils_notEqual;
var $elm$core$String$startsWith = _String_startsWith;
var $elm$core$Char$toLower = _Char_toLower;
var $elm$core$String$toLower = _String_toLower;
var $elm$core$Char$toUpper = _Char_toUpper;
var $elm$core$String$trim = _String_trim;
var $elm$core$String$trimRight = _String_trimRight;
var $author$project$Odds$nameKey = function (name) {
	var lower = $elm$core$String$toLower(
		$elm$core$String$trim(name));
	var withoutBasic = A2($elm$core$String$startsWith, 'basic ', lower) ? A2($elm$core$String$dropLeft, 6, lower) : lower;
	var energyTail = A2(
		$elm$core$String$endsWith,
		' energy',
		$elm$core$String$trimRight(withoutBasic)) ? $elm$core$String$trimRight(withoutBasic) : withoutBasic;
	return A2(
		$elm$core$String$filter,
		function (c) {
			return $elm$core$Char$isDigit(c) || (!_Utils_eq(
				$elm$core$Char$toUpper(c),
				$elm$core$Char$toLower(c)));
		},
		energyTail);
};
var $author$project$Odds$keysOf = function (card) {
	return A2(
		$elm$core$List$map,
		$author$project$Odds$nameKey,
		A2(
			$elm$core$List$filter,
			function (t) {
				return t !== '';
			},
			A2(
				$elm$core$List$map,
				$elm$core$String$trim,
				A2($elm$core$String$split, '|', card))));
};
var $elm$core$Maybe$map = F2(
	function (f, maybe) {
		if (maybe.$ === 'Just') {
			var value = maybe.a;
			return $elm$core$Maybe$Just(
				f(value));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	});
var $author$project$Chain$PPrize = {$: 'PPrize'};
var $author$project$Chain$PTop = {$: 'PTop'};
var $author$project$Odds$placeOf = function (name) {
	var _v0 = $elm$core$String$toLower(name);
	switch (_v0) {
		case 'revealed':
			return $author$project$Chain$PRevealed;
		case 'hand':
			return $author$project$Chain$PHand;
		case 'board':
			return $author$project$Chain$PBoard;
		case 'discard':
			return $author$project$Chain$PDiscard;
		case 'deck':
			return $author$project$Chain$PDeck;
		case 'top':
			return $author$project$Chain$PTop;
		case 'bottom':
			return $author$project$Chain$PBottom;
		case 'prize':
			return $author$project$Chain$PPrize;
		case 'prizes':
			return $author$project$Chain$PPrize;
		default:
			return $author$project$Chain$PHand;
	}
};
var $elm$core$List$sum = function (numbers) {
	return A3($elm$core$List$foldl, $elm$core$Basics$add, 0, numbers);
};
var $elm$core$Maybe$withDefault = F2(
	function (_default, maybe) {
		if (maybe.$ === 'Just') {
			var value = maybe.a;
			return value;
		} else {
			return _default;
		}
	});
var $author$project$Chain$BottomOf = {$: 'BottomOf'};
var $author$project$Chain$Everywhere = {$: 'Everywhere'};
var $author$project$Chain$InDiscard = {$: 'InDiscard'};
var $author$project$Chain$MovedIn = {$: 'MovedIn'};
var $author$project$Chain$NotUsed = {$: 'NotUsed'};
var $author$project$Chain$OnBoard = {$: 'OnBoard'};
var $author$project$Chain$Stacked = {$: 'Stacked'};
var $author$project$Chain$TopOf = {$: 'TopOf'};
var $author$project$Odds$zoneOf = function (name) {
	var _v0 = $elm$core$String$toLower(name);
	switch (_v0) {
		case 'hand':
			return $author$project$Chain$InHand;
		case 'board':
			return $author$project$Chain$OnBoard;
		case 'moved':
			return $author$project$Chain$MovedIn;
		case 'unused':
			return $author$project$Chain$NotUsed;
		case 'discard':
			return $author$project$Chain$InDiscard;
		case 'top':
			return $author$project$Chain$TopOf;
		case 'bottom':
			return $author$project$Chain$BottomOf;
		case 'stacked':
			return $author$project$Chain$Stacked;
		case 'handsize':
			return $author$project$Chain$HandSizeZ;
		default:
			return $author$project$Chain$Everywhere;
	}
};
var $author$project$Odds$compileEvent = function (e) {
	var need = function (n) {
		return {
			atLeast: n.atLeast,
			atMost: n.atMost,
			depth: n.depth,
			names: $author$project$Odds$keysOf(n.card),
			zone: $author$project$Odds$zoneOf(
				(n.zone === '') ? 'hand' : n.zone)
		};
	};
	var move = F4(
		function (names, count, from, to) {
			return $author$project$Chain$Move(
				{count: count, from: from, names: names, to: to});
		});
	var searching = A2(
		$elm$core$List$map,
		function (f) {
			return A4(
				move,
				$author$project$Odds$keysOf(f.card),
				f.count,
				$author$project$Chain$PDeck,
				$author$project$Chain$PHand);
		},
		e.search);
	var written = function (a) {
		var _v1 = $elm$core$String$toLower(a.kind);
		switch (_v1) {
			case 'reveal':
				return _List_fromArray(
					[
						A2(
						$author$project$Chain$Reveal,
						($elm$core$String$toLower(a.from) === 'bottom') ? $author$project$Chain$FromBottom : $author$project$Chain$FromTop,
						a.count)
					]);
			case 'move':
				return _List_fromArray(
					[
						A4(
						move,
						$author$project$Odds$keysOf(a.card),
						a.count,
						$author$project$Odds$placeOf(a.from),
						$author$project$Odds$placeOf(a.to))
					]);
			case 'rest':
				return _List_fromArray(
					[
						$author$project$Chain$Rest(
						$author$project$Odds$placeOf(a.to))
					]);
			case 'shuffle':
				return _List_fromArray(
					[$author$project$Chain$Shuffle]);
			case 'prize':
				return _List_fromArray(
					[
						$author$project$Chain$Prize(a.count)
					]);
			case 'discardany':
				return _List_fromArray(
					[
						$author$project$Chain$DiscardAny(a.count)
					]);
			default:
				return _List_Nil;
		}
	};
	var looking = function () {
		var _v0 = e.look;
		if (_v0.$ === 'Just') {
			var l = _v0.a;
			return _Utils_ap(
				_List_fromArray(
					[
						A2($author$project$Chain$Reveal, $author$project$Chain$FromTop, l.count)
					]),
				_Utils_ap(
					A2(
						$elm$core$List$map,
						function (f) {
							return A4(
								move,
								$author$project$Odds$keysOf(f.card),
								f.count,
								$author$project$Chain$PRevealed,
								$author$project$Chain$PHand);
						},
						l.take),
					_List_fromArray(
						[
							$author$project$Chain$Rest(
							(l.rest === 'bottom') ? $author$project$Chain$PBottom : $author$project$Chain$PDeck)
						])));
		} else {
			return _List_Nil;
		}
	}();
	var drawing = (e.draw > 0) ? _List_fromArray(
		[
			A2($author$project$Chain$Reveal, $author$project$Chain$FromTop, e.draw),
			$author$project$Chain$Rest($author$project$Chain$PHand)
		]) : _List_Nil;
	var costs = _Utils_ap(
		A2(
			$elm$core$List$map,
			function (f) {
				return A4(
					move,
					$author$project$Odds$keysOf(f.card),
					f.count,
					$author$project$Chain$PHand,
					$author$project$Chain$PDiscard);
			},
			e.discards),
		_Utils_ap(
			A2(
				$elm$core$List$map,
				function (f) {
					return A4(
						move,
						$author$project$Odds$keysOf(f.card),
						f.count,
						$author$project$Chain$PHand,
						$author$project$Chain$PBoard);
				},
				e.moves),
			(e.anyDiscards > 0) ? _List_fromArray(
				[
					$author$project$Chain$DiscardAny(e.anyDiscards)
				]) : _List_Nil));
	var costConditions = _Utils_ap(
		A2(
			$elm$core$List$map,
			function (f) {
				return {
					atLeast: f.count,
					atMost: $elm$core$Maybe$Nothing,
					depth: 0,
					names: $author$project$Odds$keysOf(f.card),
					zone: $author$project$Chain$InHand
				};
			},
			_Utils_ap(e.discards, e.moves)),
		function () {
			var leaving = $elm$core$List$sum(
				A2(
					$elm$core$List$map,
					function ($) {
						return $.count;
					},
					_Utils_ap(e.discards, e.moves))) + e.anyDiscards;
			return (leaving > 0) ? _List_fromArray(
				[
					{atLeast: leaving, atMost: $elm$core$Maybe$Nothing, depth: 0, names: _List_Nil, zone: $author$project$Chain$HandSizeZ}
				]) : _List_Nil;
		}());
	return {
		actions: _Utils_ap(
			costs,
			_Utils_ap(
				looking,
				_Utils_ap(
					searching,
					_Utils_ap(
						drawing,
						A2($elm$core$List$concatMap, written, e.actions))))),
		consumes: A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2($elm$core$Maybe$map, $author$project$Odds$keysOf, e.consumes)),
		label: e.label,
		once: e.once,
		optional: e.optional,
		when: _Utils_ap(
			A2($elm$core$List$map, need, e.when),
			costConditions)
	};
};
var $elm$core$Dict$RBEmpty_elm_builtin = {$: 'RBEmpty_elm_builtin'};
var $elm$core$Dict$empty = $elm$core$Dict$RBEmpty_elm_builtin;
var $elm$core$Basics$compare = _Utils_compare;
var $elm$core$Dict$get = F2(
	function (targetKey, dict) {
		get:
		while (true) {
			if (dict.$ === 'RBEmpty_elm_builtin') {
				return $elm$core$Maybe$Nothing;
			} else {
				var key = dict.b;
				var value = dict.c;
				var left = dict.d;
				var right = dict.e;
				var _v1 = A2($elm$core$Basics$compare, targetKey, key);
				switch (_v1.$) {
					case 'LT':
						var $temp$targetKey = targetKey,
							$temp$dict = left;
						targetKey = $temp$targetKey;
						dict = $temp$dict;
						continue get;
					case 'EQ':
						return $elm$core$Maybe$Just(value);
					default:
						var $temp$targetKey = targetKey,
							$temp$dict = right;
						targetKey = $temp$targetKey;
						dict = $temp$dict;
						continue get;
				}
			}
		}
	});
var $elm$core$Dict$Black = {$: 'Black'};
var $elm$core$Dict$RBNode_elm_builtin = F5(
	function (a, b, c, d, e) {
		return {$: 'RBNode_elm_builtin', a: a, b: b, c: c, d: d, e: e};
	});
var $elm$core$Dict$Red = {$: 'Red'};
var $elm$core$Dict$balance = F5(
	function (color, key, value, left, right) {
		if ((right.$ === 'RBNode_elm_builtin') && (right.a.$ === 'Red')) {
			var _v1 = right.a;
			var rK = right.b;
			var rV = right.c;
			var rLeft = right.d;
			var rRight = right.e;
			if ((left.$ === 'RBNode_elm_builtin') && (left.a.$ === 'Red')) {
				var _v3 = left.a;
				var lK = left.b;
				var lV = left.c;
				var lLeft = left.d;
				var lRight = left.e;
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					$elm$core$Dict$Red,
					key,
					value,
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Black, lK, lV, lLeft, lRight),
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Black, rK, rV, rLeft, rRight));
			} else {
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					color,
					rK,
					rV,
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Red, key, value, left, rLeft),
					rRight);
			}
		} else {
			if ((((left.$ === 'RBNode_elm_builtin') && (left.a.$ === 'Red')) && (left.d.$ === 'RBNode_elm_builtin')) && (left.d.a.$ === 'Red')) {
				var _v5 = left.a;
				var lK = left.b;
				var lV = left.c;
				var _v6 = left.d;
				var _v7 = _v6.a;
				var llK = _v6.b;
				var llV = _v6.c;
				var llLeft = _v6.d;
				var llRight = _v6.e;
				var lRight = left.e;
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					$elm$core$Dict$Red,
					lK,
					lV,
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Black, llK, llV, llLeft, llRight),
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Black, key, value, lRight, right));
			} else {
				return A5($elm$core$Dict$RBNode_elm_builtin, color, key, value, left, right);
			}
		}
	});
var $elm$core$Dict$insertHelp = F3(
	function (key, value, dict) {
		if (dict.$ === 'RBEmpty_elm_builtin') {
			return A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Red, key, value, $elm$core$Dict$RBEmpty_elm_builtin, $elm$core$Dict$RBEmpty_elm_builtin);
		} else {
			var nColor = dict.a;
			var nKey = dict.b;
			var nValue = dict.c;
			var nLeft = dict.d;
			var nRight = dict.e;
			var _v1 = A2($elm$core$Basics$compare, key, nKey);
			switch (_v1.$) {
				case 'LT':
					return A5(
						$elm$core$Dict$balance,
						nColor,
						nKey,
						nValue,
						A3($elm$core$Dict$insertHelp, key, value, nLeft),
						nRight);
				case 'EQ':
					return A5($elm$core$Dict$RBNode_elm_builtin, nColor, nKey, value, nLeft, nRight);
				default:
					return A5(
						$elm$core$Dict$balance,
						nColor,
						nKey,
						nValue,
						nLeft,
						A3($elm$core$Dict$insertHelp, key, value, nRight));
			}
		}
	});
var $elm$core$Dict$insert = F3(
	function (key, value, dict) {
		var _v0 = A3($elm$core$Dict$insertHelp, key, value, dict);
		if ((_v0.$ === 'RBNode_elm_builtin') && (_v0.a.$ === 'Red')) {
			var _v1 = _v0.a;
			var k = _v0.b;
			var v = _v0.c;
			var l = _v0.d;
			var r = _v0.e;
			return A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Black, k, v, l, r);
		} else {
			var x = _v0;
			return x;
		}
	});
var $elm$core$Dict$getMin = function (dict) {
	getMin:
	while (true) {
		if ((dict.$ === 'RBNode_elm_builtin') && (dict.d.$ === 'RBNode_elm_builtin')) {
			var left = dict.d;
			var $temp$dict = left;
			dict = $temp$dict;
			continue getMin;
		} else {
			return dict;
		}
	}
};
var $elm$core$Dict$moveRedLeft = function (dict) {
	if (((dict.$ === 'RBNode_elm_builtin') && (dict.d.$ === 'RBNode_elm_builtin')) && (dict.e.$ === 'RBNode_elm_builtin')) {
		if ((dict.e.d.$ === 'RBNode_elm_builtin') && (dict.e.d.a.$ === 'Red')) {
			var clr = dict.a;
			var k = dict.b;
			var v = dict.c;
			var _v1 = dict.d;
			var lClr = _v1.a;
			var lK = _v1.b;
			var lV = _v1.c;
			var lLeft = _v1.d;
			var lRight = _v1.e;
			var _v2 = dict.e;
			var rClr = _v2.a;
			var rK = _v2.b;
			var rV = _v2.c;
			var rLeft = _v2.d;
			var _v3 = rLeft.a;
			var rlK = rLeft.b;
			var rlV = rLeft.c;
			var rlL = rLeft.d;
			var rlR = rLeft.e;
			var rRight = _v2.e;
			return A5(
				$elm$core$Dict$RBNode_elm_builtin,
				$elm$core$Dict$Red,
				rlK,
				rlV,
				A5(
					$elm$core$Dict$RBNode_elm_builtin,
					$elm$core$Dict$Black,
					k,
					v,
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Red, lK, lV, lLeft, lRight),
					rlL),
				A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Black, rK, rV, rlR, rRight));
		} else {
			var clr = dict.a;
			var k = dict.b;
			var v = dict.c;
			var _v4 = dict.d;
			var lClr = _v4.a;
			var lK = _v4.b;
			var lV = _v4.c;
			var lLeft = _v4.d;
			var lRight = _v4.e;
			var _v5 = dict.e;
			var rClr = _v5.a;
			var rK = _v5.b;
			var rV = _v5.c;
			var rLeft = _v5.d;
			var rRight = _v5.e;
			if (clr.$ === 'Black') {
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					$elm$core$Dict$Black,
					k,
					v,
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Red, lK, lV, lLeft, lRight),
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Red, rK, rV, rLeft, rRight));
			} else {
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					$elm$core$Dict$Black,
					k,
					v,
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Red, lK, lV, lLeft, lRight),
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Red, rK, rV, rLeft, rRight));
			}
		}
	} else {
		return dict;
	}
};
var $elm$core$Dict$moveRedRight = function (dict) {
	if (((dict.$ === 'RBNode_elm_builtin') && (dict.d.$ === 'RBNode_elm_builtin')) && (dict.e.$ === 'RBNode_elm_builtin')) {
		if ((dict.d.d.$ === 'RBNode_elm_builtin') && (dict.d.d.a.$ === 'Red')) {
			var clr = dict.a;
			var k = dict.b;
			var v = dict.c;
			var _v1 = dict.d;
			var lClr = _v1.a;
			var lK = _v1.b;
			var lV = _v1.c;
			var _v2 = _v1.d;
			var _v3 = _v2.a;
			var llK = _v2.b;
			var llV = _v2.c;
			var llLeft = _v2.d;
			var llRight = _v2.e;
			var lRight = _v1.e;
			var _v4 = dict.e;
			var rClr = _v4.a;
			var rK = _v4.b;
			var rV = _v4.c;
			var rLeft = _v4.d;
			var rRight = _v4.e;
			return A5(
				$elm$core$Dict$RBNode_elm_builtin,
				$elm$core$Dict$Red,
				lK,
				lV,
				A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Black, llK, llV, llLeft, llRight),
				A5(
					$elm$core$Dict$RBNode_elm_builtin,
					$elm$core$Dict$Black,
					k,
					v,
					lRight,
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Red, rK, rV, rLeft, rRight)));
		} else {
			var clr = dict.a;
			var k = dict.b;
			var v = dict.c;
			var _v5 = dict.d;
			var lClr = _v5.a;
			var lK = _v5.b;
			var lV = _v5.c;
			var lLeft = _v5.d;
			var lRight = _v5.e;
			var _v6 = dict.e;
			var rClr = _v6.a;
			var rK = _v6.b;
			var rV = _v6.c;
			var rLeft = _v6.d;
			var rRight = _v6.e;
			if (clr.$ === 'Black') {
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					$elm$core$Dict$Black,
					k,
					v,
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Red, lK, lV, lLeft, lRight),
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Red, rK, rV, rLeft, rRight));
			} else {
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					$elm$core$Dict$Black,
					k,
					v,
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Red, lK, lV, lLeft, lRight),
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Red, rK, rV, rLeft, rRight));
			}
		}
	} else {
		return dict;
	}
};
var $elm$core$Dict$removeHelpPrepEQGT = F7(
	function (targetKey, dict, color, key, value, left, right) {
		if ((left.$ === 'RBNode_elm_builtin') && (left.a.$ === 'Red')) {
			var _v1 = left.a;
			var lK = left.b;
			var lV = left.c;
			var lLeft = left.d;
			var lRight = left.e;
			return A5(
				$elm$core$Dict$RBNode_elm_builtin,
				color,
				lK,
				lV,
				lLeft,
				A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Red, key, value, lRight, right));
		} else {
			_v2$2:
			while (true) {
				if ((right.$ === 'RBNode_elm_builtin') && (right.a.$ === 'Black')) {
					if (right.d.$ === 'RBNode_elm_builtin') {
						if (right.d.a.$ === 'Black') {
							var _v3 = right.a;
							var _v4 = right.d;
							var _v5 = _v4.a;
							return $elm$core$Dict$moveRedRight(dict);
						} else {
							break _v2$2;
						}
					} else {
						var _v6 = right.a;
						var _v7 = right.d;
						return $elm$core$Dict$moveRedRight(dict);
					}
				} else {
					break _v2$2;
				}
			}
			return dict;
		}
	});
var $elm$core$Dict$removeMin = function (dict) {
	if ((dict.$ === 'RBNode_elm_builtin') && (dict.d.$ === 'RBNode_elm_builtin')) {
		var color = dict.a;
		var key = dict.b;
		var value = dict.c;
		var left = dict.d;
		var lColor = left.a;
		var lLeft = left.d;
		var right = dict.e;
		if (lColor.$ === 'Black') {
			if ((lLeft.$ === 'RBNode_elm_builtin') && (lLeft.a.$ === 'Red')) {
				var _v3 = lLeft.a;
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					color,
					key,
					value,
					$elm$core$Dict$removeMin(left),
					right);
			} else {
				var _v4 = $elm$core$Dict$moveRedLeft(dict);
				if (_v4.$ === 'RBNode_elm_builtin') {
					var nColor = _v4.a;
					var nKey = _v4.b;
					var nValue = _v4.c;
					var nLeft = _v4.d;
					var nRight = _v4.e;
					return A5(
						$elm$core$Dict$balance,
						nColor,
						nKey,
						nValue,
						$elm$core$Dict$removeMin(nLeft),
						nRight);
				} else {
					return $elm$core$Dict$RBEmpty_elm_builtin;
				}
			}
		} else {
			return A5(
				$elm$core$Dict$RBNode_elm_builtin,
				color,
				key,
				value,
				$elm$core$Dict$removeMin(left),
				right);
		}
	} else {
		return $elm$core$Dict$RBEmpty_elm_builtin;
	}
};
var $elm$core$Dict$removeHelp = F2(
	function (targetKey, dict) {
		if (dict.$ === 'RBEmpty_elm_builtin') {
			return $elm$core$Dict$RBEmpty_elm_builtin;
		} else {
			var color = dict.a;
			var key = dict.b;
			var value = dict.c;
			var left = dict.d;
			var right = dict.e;
			if (_Utils_cmp(targetKey, key) < 0) {
				if ((left.$ === 'RBNode_elm_builtin') && (left.a.$ === 'Black')) {
					var _v4 = left.a;
					var lLeft = left.d;
					if ((lLeft.$ === 'RBNode_elm_builtin') && (lLeft.a.$ === 'Red')) {
						var _v6 = lLeft.a;
						return A5(
							$elm$core$Dict$RBNode_elm_builtin,
							color,
							key,
							value,
							A2($elm$core$Dict$removeHelp, targetKey, left),
							right);
					} else {
						var _v7 = $elm$core$Dict$moveRedLeft(dict);
						if (_v7.$ === 'RBNode_elm_builtin') {
							var nColor = _v7.a;
							var nKey = _v7.b;
							var nValue = _v7.c;
							var nLeft = _v7.d;
							var nRight = _v7.e;
							return A5(
								$elm$core$Dict$balance,
								nColor,
								nKey,
								nValue,
								A2($elm$core$Dict$removeHelp, targetKey, nLeft),
								nRight);
						} else {
							return $elm$core$Dict$RBEmpty_elm_builtin;
						}
					}
				} else {
					return A5(
						$elm$core$Dict$RBNode_elm_builtin,
						color,
						key,
						value,
						A2($elm$core$Dict$removeHelp, targetKey, left),
						right);
				}
			} else {
				return A2(
					$elm$core$Dict$removeHelpEQGT,
					targetKey,
					A7($elm$core$Dict$removeHelpPrepEQGT, targetKey, dict, color, key, value, left, right));
			}
		}
	});
var $elm$core$Dict$removeHelpEQGT = F2(
	function (targetKey, dict) {
		if (dict.$ === 'RBNode_elm_builtin') {
			var color = dict.a;
			var key = dict.b;
			var value = dict.c;
			var left = dict.d;
			var right = dict.e;
			if (_Utils_eq(targetKey, key)) {
				var _v1 = $elm$core$Dict$getMin(right);
				if (_v1.$ === 'RBNode_elm_builtin') {
					var minKey = _v1.b;
					var minValue = _v1.c;
					return A5(
						$elm$core$Dict$balance,
						color,
						minKey,
						minValue,
						left,
						$elm$core$Dict$removeMin(right));
				} else {
					return $elm$core$Dict$RBEmpty_elm_builtin;
				}
			} else {
				return A5(
					$elm$core$Dict$balance,
					color,
					key,
					value,
					left,
					A2($elm$core$Dict$removeHelp, targetKey, right));
			}
		} else {
			return $elm$core$Dict$RBEmpty_elm_builtin;
		}
	});
var $elm$core$Dict$remove = F2(
	function (key, dict) {
		var _v0 = A2($elm$core$Dict$removeHelp, key, dict);
		if ((_v0.$ === 'RBNode_elm_builtin') && (_v0.a.$ === 'Red')) {
			var _v1 = _v0.a;
			var k = _v0.b;
			var v = _v0.c;
			var l = _v0.d;
			var r = _v0.e;
			return A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Black, k, v, l, r);
		} else {
			var x = _v0;
			return x;
		}
	});
var $elm$core$Dict$update = F3(
	function (targetKey, alter, dictionary) {
		var _v0 = alter(
			A2($elm$core$Dict$get, targetKey, dictionary));
		if (_v0.$ === 'Just') {
			var value = _v0.a;
			return A3($elm$core$Dict$insert, targetKey, value, dictionary);
		} else {
			return A2($elm$core$Dict$remove, targetKey, dictionary);
		}
	});
var $author$project$Odds$countsOf = function (names) {
	return A3(
		$elm$core$List$foldl,
		F2(
			function (name, acc) {
				return A3(
					$elm$core$Dict$update,
					$author$project$Odds$nameKey(name),
					function (n) {
						return $elm$core$Maybe$Just(
							A2($elm$core$Maybe$withDefault, 0, n) + 1);
					},
					acc);
			}),
		$elm$core$Dict$empty,
		names);
};
var $elm$core$List$drop = F2(
	function (n, list) {
		drop:
		while (true) {
			if (n <= 0) {
				return list;
			} else {
				if (!list.b) {
					return list;
				} else {
					var x = list.a;
					var xs = list.b;
					var $temp$n = n - 1,
						$temp$list = xs;
					n = $temp$n;
					list = $temp$list;
					continue drop;
				}
			}
		}
	});
var $elm$core$Dict$foldl = F3(
	function (func, acc, dict) {
		foldl:
		while (true) {
			if (dict.$ === 'RBEmpty_elm_builtin') {
				return acc;
			} else {
				var key = dict.b;
				var value = dict.c;
				var left = dict.d;
				var right = dict.e;
				var $temp$func = func,
					$temp$acc = A3(
					func,
					key,
					value,
					A3($elm$core$Dict$foldl, func, acc, left)),
					$temp$dict = right;
				func = $temp$func;
				acc = $temp$acc;
				dict = $temp$dict;
				continue foldl;
			}
		}
	});
var $elm$core$List$head = function (list) {
	if (list.b) {
		var x = list.a;
		var xs = list.b;
		return $elm$core$Maybe$Just(x);
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $elm$json$Json$Encode$int = _Json_wrap;
var $elm$core$List$isEmpty = function (xs) {
	if (!xs.b) {
		return true;
	} else {
		return false;
	}
};
var $author$project$Position$listPokemon = function (side) {
	return _Utils_ap(
		function () {
			var _v0 = side.active;
			if (_v0.$ === 'Just') {
				var p = _v0.a;
				return _List_fromArray(
					[
						_Utils_Tuple2('active', p)
					]);
			} else {
				return _List_Nil;
			}
		}(),
		A2(
			$elm$core$List$indexedMap,
			F2(
				function (i, p) {
					return _Utils_Tuple2(
						'bench ' + $elm$core$String$fromInt(i + 1),
						p);
				}),
			side.bench));
};
var $elm$core$Dict$map = F2(
	function (func, dict) {
		if (dict.$ === 'RBEmpty_elm_builtin') {
			return $elm$core$Dict$RBEmpty_elm_builtin;
		} else {
			var color = dict.a;
			var key = dict.b;
			var value = dict.c;
			var left = dict.d;
			var right = dict.e;
			return A5(
				$elm$core$Dict$RBNode_elm_builtin,
				color,
				key,
				A2(func, key, value),
				A2($elm$core$Dict$map, func, left),
				A2($elm$core$Dict$map, func, right));
		}
	});
var $elm$core$Result$map = F2(
	function (func, ra) {
		if (ra.$ === 'Ok') {
			var a = ra.a;
			return $elm$core$Result$Ok(
				func(a));
		} else {
			var e = ra.a;
			return $elm$core$Result$Err(e);
		}
	});
var $elm$core$List$map3 = _List_map3;
var $elm$core$Dict$member = F2(
	function (key, dict) {
		var _v0 = A2($elm$core$Dict$get, key, dict);
		if (_v0.$ === 'Just') {
			return true;
		} else {
			return false;
		}
	});
var $elm$core$List$member = F2(
	function (x, xs) {
		return A2(
			$elm$core$List$any,
			function (a) {
				return _Utils_eq(a, x);
			},
			xs);
	});
var $elm$core$Basics$min = F2(
	function (x, y) {
		return (_Utils_cmp(x, y) < 0) ? x : y;
	});
var $elm$core$Basics$not = _Basics_not;
var $elm$core$Tuple$pair = F2(
	function (a, b) {
		return _Utils_Tuple2(a, b);
	});
var $elm$core$List$maybeCons = F3(
	function (f, mx, xs) {
		var _v0 = f(mx);
		if (_v0.$ === 'Just') {
			var x = _v0.a;
			return A2($elm$core$List$cons, x, xs);
		} else {
			return xs;
		}
	});
var $elm$core$List$filterMap = F2(
	function (f, xs) {
		return A3(
			$elm$core$List$foldr,
			$elm$core$List$maybeCons(f),
			_List_Nil,
			xs);
	});
var $elm$core$Dict$fromList = function (assocs) {
	return A3(
		$elm$core$List$foldl,
		F2(
			function (_v0, dict) {
				var key = _v0.a;
				var value = _v0.b;
				return A3($elm$core$Dict$insert, key, value, dict);
			}),
		$elm$core$Dict$empty,
		assocs);
};
var $elm$core$String$toInt = _String_toInt;
var $author$project$Odds$finish = F2(
	function (digits, name) {
		return (name === '') ? $elm$core$Maybe$Nothing : A2(
			$elm$core$Maybe$map,
			function (n) {
				return _Utils_Tuple2(n, name);
			},
			$elm$core$String$toInt(digits));
	});
var $author$project$Odds$startsWithSpace = function (text) {
	return A2(
		$elm$core$Maybe$withDefault,
		false,
		A2(
			$elm$core$Maybe$map,
			function (_v0) {
				var c = _v0.a;
				return _Utils_eq(
					c,
					_Utils_chr(' ')) || _Utils_eq(
					c,
					_Utils_chr('\t'));
			},
			$elm$core$String$uncons(text)));
};
var $elm$core$String$cons = _String_cons;
var $author$project$Odds$takeDigits = function (text) {
	var _v0 = $elm$core$String$uncons(text);
	if (_v0.$ === 'Just') {
		var _v1 = _v0.a;
		var c = _v1.a;
		var rest = _v1.b;
		return $elm$core$Char$isDigit(c) ? A2(
			$elm$core$String$cons,
			c,
			$author$project$Odds$takeDigits(rest)) : '';
	} else {
		return '';
	}
};
var $elm$core$String$trimLeft = _String_trimLeft;
var $author$project$Odds$countAndName = function (line) {
	var digits = $author$project$Odds$takeDigits(line);
	var rest = A2(
		$elm$core$String$dropLeft,
		$elm$core$String$length(digits),
		line);
	var plain = $author$project$Odds$startsWithSpace(rest) ? $elm$core$Maybe$Just(
		$elm$core$String$trim(rest)) : $elm$core$Maybe$Nothing;
	var afterX = function () {
		var trimmed = $elm$core$String$trimLeft(rest);
		var _v2 = $elm$core$String$uncons(trimmed);
		if (_v2.$ === 'Just') {
			var _v3 = _v2.a;
			var x = _v3.a;
			var more = _v3.b;
			return ((_Utils_eq(
				x,
				_Utils_chr('x')) || _Utils_eq(
				x,
				_Utils_chr('X'))) && $author$project$Odds$startsWithSpace(more)) ? $elm$core$Maybe$Just(
				$elm$core$String$trim(more)) : $elm$core$Maybe$Nothing;
		} else {
			return $elm$core$Maybe$Nothing;
		}
	}();
	if (digits === '') {
		return $elm$core$Maybe$Nothing;
	} else {
		var _v0 = _Utils_Tuple2(afterX, plain);
		if (_v0.a.$ === 'Just') {
			var name = _v0.a.a;
			return A2($author$project$Odds$finish, digits, name);
		} else {
			if (_v0.b.$ === 'Just') {
				var _v1 = _v0.a;
				var name = _v0.b.a;
				return A2($author$project$Odds$finish, digits, name);
			} else {
				return $elm$core$Maybe$Nothing;
			}
		}
	}
};
var $elm$core$String$any = _String_any;
var $elm$core$Basics$ge = _Utils_ge;
var $author$project$Odds$isHeader = function (line) {
	var lower = $elm$core$String$toLower(line);
	var bare = function (rest) {
		return !A2(
			$elm$core$String$any,
			function (c) {
				return (_Utils_cmp(
					c,
					_Utils_chr('a')) > -1) && (_Utils_cmp(
					c,
					_Utils_chr('z')) < 1);
			},
			rest);
	};
	var after = function (word) {
		return A2($elm$core$String$startsWith, word, lower) ? $elm$core$Maybe$Just(
			A2(
				$elm$core$String$dropLeft,
				$elm$core$String$length(word),
				lower)) : $elm$core$Maybe$Nothing;
	};
	return A2(
		$elm$core$List$any,
		function (word) {
			return A2(
				$elm$core$Maybe$withDefault,
				false,
				A2(
					$elm$core$Maybe$map,
					bare,
					after(word)));
		},
		_List_fromArray(
			['pokémon', 'pokemon', 'trainers', 'trainer', 'energy', 'total cards', 'total card']));
};
var $elm$core$String$lines = _String_lines;
var $elm$core$Basics$composeR = F3(
	function (f, g, x) {
		return g(
			f(x));
	});
var $elm$core$Basics$negate = function (n) {
	return -n;
};
var $elm$core$String$dropRight = F2(
	function (n, string) {
		return (n < 1) ? string : A3($elm$core$String$slice, 0, -n, string);
	});
var $elm$core$String$reverse = _String_reverse;
var $elm$core$String$words = _String_words;
var $author$project$Odds$withoutSetAndNumber = function (name) {
	var words = $elm$core$String$words(name);
	var isSetCode = function (w) {
		return ($elm$core$String$length(w) >= 2) && (($elm$core$String$length(w) <= 8) && (A2(
			$elm$core$Maybe$withDefault,
			false,
			A2(
				$elm$core$Maybe$map,
				A2($elm$core$Basics$composeR, $elm$core$Tuple$first, $elm$core$Char$isAlpha),
				$elm$core$String$uncons(w))) && A2(
			$elm$core$String$all,
			function (c) {
				return $elm$core$Char$isAlphaNum(c) || _Utils_eq(
					c,
					_Utils_chr('-'));
			},
			w)));
	};
	var isNumber = function (w) {
		var _v3 = $elm$core$String$uncons(
			$elm$core$String$reverse(w));
		if (_v3.$ === 'Just') {
			var _v4 = _v3.a;
			var last = _v4.a;
			var body = $elm$core$Char$isAlpha(last) ? A2($elm$core$String$dropRight, 1, w) : w;
			return (body !== '') && A2($elm$core$String$all, $elm$core$Char$isDigit, body);
		} else {
			return false;
		}
	};
	var _v0 = $elm$core$List$reverse(words);
	if ((_v0.b && _v0.b.b) && _v0.b.b.b) {
		var number = _v0.a;
		var _v1 = _v0.b;
		var set = _v1.a;
		var _v2 = _v1.b;
		var before = _v2.a;
		var more = _v2.b;
		return (isNumber(number) && isSetCode(set)) ? A2(
			$elm$core$String$join,
			' ',
			$elm$core$List$reverse(
				A2($elm$core$List$cons, before, more))) : name;
	} else {
		return name;
	}
};
var $author$project$Odds$parseDecklist = function (text) {
	var step = F2(
		function (raw, _v3) {
			var entries = _v3.a;
			var unreadable = _v3.b;
			var line = $elm$core$String$trim(raw);
			if ((line === '') || (A2($elm$core$String$startsWith, '#', line) || (A2($elm$core$String$startsWith, '//', line) || $author$project$Odds$isHeader(line)))) {
				return _Utils_Tuple2(entries, unreadable);
			} else {
				var _v1 = $author$project$Odds$countAndName(line);
				if (_v1.$ === 'Just') {
					var _v2 = _v1.a;
					var count = _v2.a;
					var name = _v2.b;
					return _Utils_Tuple2(
						A2(
							$elm$core$List$cons,
							{
								count: count,
								name: $elm$core$String$trim(
									$author$project$Odds$withoutSetAndNumber(name))
							},
							entries),
						unreadable);
				} else {
					return _Utils_Tuple2(
						entries,
						A2($elm$core$List$cons, line, unreadable));
				}
			}
		});
	var merge = F2(
		function (entry, merged) {
			var key = $author$project$Odds$nameKey(entry.name);
			return A2(
				$elm$core$List$any,
				function (c) {
					return _Utils_eq(
						$author$project$Odds$nameKey(c.name),
						key);
				},
				merged) ? A2(
				$elm$core$List$map,
				function (c) {
					return _Utils_eq(
						$author$project$Odds$nameKey(c.name),
						key) ? _Utils_update(
						c,
						{count: c.count + entry.count}) : c;
				},
				merged) : _Utils_ap(
				merged,
				_List_fromArray(
					[entry]));
		});
	var _v0 = A3(
		$elm$core$List$foldl,
		step,
		_Utils_Tuple2(_List_Nil, _List_Nil),
		$elm$core$String$lines(text));
	var reversedEntries = _v0.a;
	var reversedUnreadable = _v0.b;
	var cards = A3(
		$elm$core$List$foldl,
		merge,
		_List_Nil,
		$elm$core$List$reverse(reversedEntries));
	return {
		cards: cards,
		total: $elm$core$List$sum(
			A2(
				$elm$core$List$map,
				function ($) {
					return $.count;
				},
				cards)),
		unreadable: $elm$core$List$reverse(reversedUnreadable)
	};
};
var $author$project$Odds$seenNames = F2(
	function (side, stadium) {
		var pokemonNames = function (_v1) {
			var p = _v1.b;
			return A2(
				$elm$core$List$map,
				function ($) {
					return $.name;
				},
				A2(
					$elm$core$List$cons,
					p.card,
					_Utils_ap(p.evolvedFrom, p.attached)));
		};
		return _Utils_ap(
			A2(
				$elm$core$List$concatMap,
				pokemonNames,
				$author$project$Position$listPokemon(side)),
			_Utils_ap(
				A2(
					$elm$core$List$map,
					function ($) {
						return $.name;
					},
					side.hand.known),
				_Utils_ap(
					A2(
						$elm$core$List$map,
						function ($) {
							return $.name;
						},
						side.discard),
					function () {
						if (stadium.$ === 'Just') {
							var st = stadium.a;
							return _Utils_eq(st.player, side.player) ? A2(
								$elm$core$List$map,
								function ($) {
									return $.name;
								},
								A2($elm$core$List$cons, st.card, st.otherHalves)) : _List_Nil;
						} else {
							return _List_Nil;
						}
					}())));
	});
var $elm$core$Dict$values = function (dict) {
	return A3(
		$elm$core$Dict$foldr,
		F3(
			function (key, value, valueList) {
				return A2($elm$core$List$cons, value, valueList);
			}),
		_List_Nil,
		dict);
};
var $author$project$Odds$poolOf = function (input) {
	var side = function () {
		var _v6 = input.player;
		if (_v6.$ === 'Just') {
			var p = _v6.a;
			return ((p === 'blue') || _Utils_eq(p, input.position.blue.player)) ? input.position.blue : input.position.red;
		} else {
			return input.position.red;
		}
	}();
	var seen = A2($author$project$Odds$seenNames, side, input.position.stadium);
	var prizes = side.prizesLeft;
	var hiddenHand = side.hand.unknown;
	var deckCount = side.deck;
	var pool = (deckCount + prizes) + hiddenHand;
	var deck = $author$project$Odds$parseDecklist(input.decklist);
	var _v0 = A3(
		$elm$core$List$foldl,
		F2(
			function (name, _v1) {
				var counts = _v1.a;
				var missing = _v1.b;
				var _v2 = A2(
					$elm$core$Dict$get,
					$author$project$Odds$nameKey(name),
					counts);
				if (_v2.$ === 'Just') {
					var n = _v2.a;
					return (n > 0) ? _Utils_Tuple2(
						A3(
							$elm$core$Dict$insert,
							$author$project$Odds$nameKey(name),
							n - 1,
							counts),
						missing) : _Utils_Tuple2(
						counts,
						A2($elm$core$List$cons, name, missing));
				} else {
					return _Utils_Tuple2(
						counts,
						A2($elm$core$List$cons, name, missing));
				}
			}),
		_Utils_Tuple2(
			$elm$core$Dict$fromList(
				A2(
					$elm$core$List$map,
					function (c) {
						return _Utils_Tuple2(
							$author$project$Odds$nameKey(c.name),
							c.count);
					},
					deck.cards)),
			_List_Nil),
		seen);
	var unseen = _v0.a;
	var notInList = _v0.b;
	var missingList = A3(
		$elm$core$List$foldl,
		F2(
			function (name, acc) {
				return A2(
					$elm$core$List$any,
					function (_v4) {
						var n = _v4.a;
						return _Utils_eq(n, name);
					},
					acc) ? A2(
					$elm$core$List$map,
					function (_v5) {
						var n = _v5.a;
						var c = _v5.b;
						return _Utils_eq(n, name) ? _Utils_Tuple2(n, c + 1) : _Utils_Tuple2(n, c);
					},
					acc) : _Utils_ap(
					acc,
					_List_fromArray(
						[
							_Utils_Tuple2(name, 1)
						]));
			}),
		_List_Nil,
		$elm$core$List$reverse(notInList));
	var unseenTotal = $elm$core$List$sum(
		$elm$core$Dict$values(unseen));
	var warningsAll = A2(
		$elm$core$List$filterMap,
		$elm$core$Basics$identity,
		_List_fromArray(
			[
				(deck.total !== 60) ? $elm$core$Maybe$Just(
				'The decklist has ' + ($elm$core$String$fromInt(deck.total) + ' cards, not 60.')) : $elm$core$Maybe$Nothing,
				$elm$core$List$isEmpty(deck.unreadable) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
				'Lines that could not be read: ' + A2($elm$core$String$join, ' | ', deck.unreadable)),
				$elm$core$List$isEmpty(missingList) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
				'Seen in the game but not (or not often enough) in the decklist: ' + (A2(
					$elm$core$String$join,
					', ',
					A2(
						$elm$core$List$map,
						function (_v3) {
							var name = _v3.a;
							var n = _v3.b;
							return (n > 1) ? (name + (' ×' + $elm$core$String$fromInt(n))) : name;
						},
						missingList)) + '. Is this the right list?')),
				(!_Utils_eq(unseenTotal, pool)) ? $elm$core$Maybe$Just(
				'The decklist minus the cards seen leaves ' + ($elm$core$String$fromInt(unseenTotal) + (' cards, but the game says deck ' + ($elm$core$String$fromInt(deckCount) + (' + prizes ' + ($elm$core$String$fromInt(prizes) + (' + hidden hand ' + ($elm$core$String$fromInt(hiddenHand) + (' = ' + ($elm$core$String$fromInt(pool) + ('. The odds below use ' + ($elm$core$String$fromInt(pool) + ' as the pool size and the decklist for the copies; they are off if the list or the tracking is wrong (cards in the Lost Zone are not tracked).')))))))))))) : $elm$core$Maybe$Nothing
			]));
	var warnings = ($elm$core$String$trim(input.decklist) === '') ? _List_Nil : warningsAll;
	return {deck: deck, deckCount: deckCount, hiddenHand: hiddenHand, pool: pool, prizes: prizes, seen: seen, side: side, unseen: unseen, warnings: warnings};
};
var $elm$core$List$repeatHelp = F3(
	function (result, n, value) {
		repeatHelp:
		while (true) {
			if (n <= 0) {
				return result;
			} else {
				var $temp$result = A2($elm$core$List$cons, value, result),
					$temp$n = n - 1,
					$temp$value = value;
				result = $temp$result;
				n = $temp$n;
				value = $temp$value;
				continue repeatHelp;
			}
		}
	});
var $elm$core$List$repeat = F2(
	function (n, value) {
		return A3($elm$core$List$repeatHelp, _List_Nil, n, value);
	});
var $author$project$Odds$regionOf = F2(
	function (has, forbid) {
		return {
			forbid: A2(
				$elm$core$List$map,
				function (l) {
					return _Utils_Tuple2(
						$author$project$Odds$nameKey(l.card),
						l.depth);
				},
				forbid),
			has: A2(
				$elm$core$List$concatMap,
				function (l) {
					return A2(
						$elm$core$List$repeat,
						A2($elm$core$Basics$max, 1, l.count),
						_Utils_Tuple2(
							$author$project$Odds$nameKey(l.card),
							l.depth));
				},
				has)
		};
	});
var $elm$core$Basics$round = _Basics_round;
var $author$project$Odds$round4 = function (x) {
	return $elm$core$Basics$round(x * 10000) / 10000;
};
var $author$project$Chain$blockSize = function (b) {
	return ((b.hidden + $elm$core$List$length(b.obls)) + b.other) + A3(
		$elm$core$Dict$foldl,
		F3(
			function (_v0, c, total) {
				return total + c;
			}),
		0,
		b.counts);
};
var $author$project$Chain$get = F2(
	function (key, dict) {
		return A2(
			$elm$core$Maybe$withDefault,
			0,
			A2($elm$core$Dict$get, key, dict));
	});
var $author$project$Chain$bump = F3(
	function (key, by, dict) {
		return A3(
			$elm$core$Dict$insert,
			key,
			A2($author$project$Chain$get, key, dict) + by,
			dict);
	});
var $elm$core$Basics$composeL = F3(
	function (g, f, x) {
		return g(
			f(x));
	});
var $elm$core$List$all = F2(
	function (isOkay, list) {
		return !A2(
			$elm$core$List$any,
			A2($elm$core$Basics$composeL, $elm$core$Basics$not, isOkay),
			list);
	});
var $author$project$Chain$zoneCount = F4(
	function (env, zone, k, s) {
		switch (zone.$) {
			case 'InHand':
				return A2($author$project$Chain$get, k, s.hand);
			case 'OnBoard':
				return A2($author$project$Chain$get, k, s.board);
			case 'MovedIn':
				return A2($author$project$Chain$get, k, s.board) - A2($author$project$Chain$get, k, env.board0);
			case 'Everywhere':
				return (A2($author$project$Chain$get, k, s.hand) + A2($author$project$Chain$get, k, s.board)) - A2($author$project$Chain$get, k, env.board0);
			case 'NotUsed':
				return ((A2($author$project$Chain$get, k, s.hand) + A2($author$project$Chain$get, k, s.board)) - A2($author$project$Chain$get, k, env.board0)) - A2($author$project$Chain$get, k, s.used);
			case 'InDiscard':
				return A2($author$project$Chain$get, k, s.discard);
			case 'Stacked':
				return $elm$core$List$sum(
					A2(
						$elm$core$List$map,
						function (b) {
							return A2($author$project$Chain$get, k, b.counts);
						},
						_Utils_ap(s.top, s.bottom)));
			default:
				return 0;
		}
	});
var $author$project$Chain$amount = F3(
	function (env, c, s) {
		var _v0 = c.zone;
		if (_v0.$ === 'HandSizeZ') {
			return s.handSize;
		} else {
			return $elm$core$List$sum(
				A2(
					$elm$core$List$map,
					function (k) {
						return A4($author$project$Chain$zoneCount, env, c.zone, k, s);
					},
					c.names));
		}
	});
var $author$project$Chain$inRange = F2(
	function (c, n) {
		return (_Utils_cmp(n, c.atLeast) > -1) && A2(
			$elm$core$Maybe$withDefault,
			true,
			A2(
				$elm$core$Maybe$map,
				function (m) {
					return _Utils_cmp(n, m) < 1;
				},
				c.atMost));
	});
var $author$project$Chain$holds = F3(
	function (env, s, c) {
		return A2(
			$author$project$Chain$inRange,
			c,
			A3($author$project$Chain$amount, env, c, s));
	});
var $author$project$Chain$onceKey = function (event) {
	return '#' + event.label;
};
var $author$project$Chain$pickUnused = F3(
	function (env, ks, s) {
		return $elm$core$List$head(
			A2(
				$elm$core$List$filter,
				function (k) {
					return A4($author$project$Chain$zoneCount, env, $author$project$Chain$NotUsed, k, s) >= 1;
				},
				ks));
	});
var $author$project$Chain$canFire = F3(
	function (env, event, s) {
		return A2(
			$elm$core$List$all,
			A2($author$project$Chain$holds, env, s),
			event.when) && (($elm$core$List$isEmpty(event.consumes) || (!_Utils_eq(
			A3($author$project$Chain$pickUnused, env, event.consumes, s),
			$elm$core$Maybe$Nothing))) && ((!event.once) || (!A2(
			$author$project$Chain$get,
			$author$project$Chain$onceKey(event),
			s.used))));
	});
var $elm$core$Dict$filter = F2(
	function (isGood, dict) {
		return A3(
			$elm$core$Dict$foldl,
			F3(
				function (k, v, d) {
					return A2(isGood, k, v) ? A3($elm$core$Dict$insert, k, v, d) : d;
				}),
			$elm$core$Dict$empty,
			dict);
	});
var $author$project$Chain$describe = F2(
	function (env, s) {
		var part = F2(
			function (name, text) {
				return ((text === '') || (text === '[]')) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(name + (' ' + text));
			});
		var moved = A2(
			$elm$core$Dict$map,
			F2(
				function (k, c) {
					return c - A2($author$project$Chain$get, k, env.board0);
				}),
			s.board);
		var label = function (k) {
			return A2(
				$elm$core$Maybe$withDefault,
				k,
				A2($elm$core$Dict$get, k, env.labels));
		};
		var counts = function (dict) {
			return A2(
				$elm$core$String$join,
				', ',
				A2(
					$elm$core$List$map,
					function (k) {
						return label(k) + (' ×' + $elm$core$String$fromInt(
							A2($author$project$Chain$get, k, dict)));
					},
					A2(
						$elm$core$List$filter,
						function (k) {
							return A2($author$project$Chain$get, k, dict) > 0;
						},
						env.tracked)));
		};
		var block = function (b) {
			var shown = counts(b.counts);
			var others = (b.other > 0) ? _List_fromArray(
				[
					$elm$core$String$fromInt(b.other) + ' other'
				]) : _List_Nil;
			return '[' + (A2(
				$elm$core$String$join,
				', ',
				A2(
					$elm$core$List$filter,
					function (x) {
						return x !== '';
					},
					A2($elm$core$List$cons, shown, others))) + ']');
		};
		return function (text) {
			return (text === '') ? 'nothing special known' : text;
		}(
			A2(
				$elm$core$String$join,
				'; ',
				A2(
					$elm$core$List$filterMap,
					$elm$core$Basics$identity,
					_List_fromArray(
						[
							A2(
							part,
							'in hand:',
							counts(s.hand)),
							A2(
							part,
							'put on the board:',
							counts(
								A2(
									$elm$core$Dict$filter,
									F2(
										function (_v0, c) {
											return c > 0;
										}),
									moved))),
							A2(
							part,
							'in discard:',
							counts(s.discard)),
							A2(
							part,
							'known on top:',
							A2(
								$elm$core$String$join,
								' ',
								A2($elm$core$List$map, block, s.top))),
							A2(
							part,
							'known on the bottom:',
							A2(
								$elm$core$String$join,
								' ',
								A2($elm$core$List$map, block, s.bottom)))
						]))));
	});
var $elm$core$Dict$isEmpty = function (dict) {
	if (dict.$ === 'RBEmpty_elm_builtin') {
		return true;
	} else {
		return false;
	}
};
var $author$project$Chain$addCounts = F2(
	function (extra, base) {
		return A3(
			$elm$core$Dict$foldl,
			F3(
				function (k, c, acc) {
					return A3($author$project$Chain$bump, k, c, acc);
				}),
			base,
			extra);
	});
var $author$project$Chain$oblCounts = function (b) {
	return A3(
		$elm$core$List$foldl,
		F2(
			function (_v0, acc) {
				var n = _v0.a;
				return A3($author$project$Chain$bump, n, 1, acc);
			}),
		$elm$core$Dict$empty,
		b.obls);
};
var $author$project$Chain$mergeBlock = F2(
	function (a, b) {
		return {
			counts: function (d) {
				return d;
			}(
				A2(
					$author$project$Chain$addCounts,
					$author$project$Chain$oblCounts(b),
					A2(
						$author$project$Chain$addCounts,
						$author$project$Chain$oblCounts(a),
						A2($author$project$Chain$addCounts, a.counts, b.counts)))),
			forbids: _List_Nil,
			hidden: 0,
			obls: _List_Nil,
			other: a.other + b.other
		};
	});
var $author$project$Chain$place = F3(
	function (to, b, s) {
		switch (to.$) {
			case 'PHand':
				return _Utils_update(
					s,
					{
						hand: A2($author$project$Chain$addCounts, b.counts, s.hand),
						handSize: s.handSize + $author$project$Chain$blockSize(b)
					});
			case 'PBoard':
				return _Utils_update(
					s,
					{
						board: A2($author$project$Chain$addCounts, b.counts, s.board)
					});
			case 'PDiscard':
				return _Utils_update(
					s,
					{
						discard: A2($author$project$Chain$addCounts, b.counts, s.discard)
					});
			case 'PRevealed':
				return _Utils_update(
					s,
					{
						revealed: A2($author$project$Chain$addCounts, b.counts, s.revealed),
						revealedOther: s.revealedOther + b.other
					});
			case 'PTop':
				return ($author$project$Chain$blockSize(b) > 0) ? _Utils_update(
					s,
					{
						top: A2($elm$core$List$cons, b, s.top)
					}) : s;
			case 'PBottom':
				return ($author$project$Chain$blockSize(b) > 0) ? _Utils_update(
					s,
					{
						bottom: _Utils_ap(
							s.bottom,
							_List_fromArray(
								[b]))
					}) : s;
			case 'PDeck':
				return _Utils_update(
					s,
					{
						sure: A2($author$project$Chain$mergeBlock, b, s.sure)
					});
			default:
				return _Utils_update(
					s,
					{
						prized: A2($author$project$Chain$mergeBlock, b, s.prized)
					});
		}
	});
var $author$project$Chain$finish = function (branches) {
	return A2(
		$elm$core$List$map,
		function (_v0) {
			var s = _v0.a;
			var p = _v0.b;
			return ($elm$core$Dict$isEmpty(s.revealed) && (!s.revealedOther)) ? _Utils_Tuple2(s, p) : _Utils_Tuple2(
				A3(
					$author$project$Chain$place,
					$author$project$Chain$PTop,
					{counts: s.revealed, forbids: _List_Nil, hidden: 0, obls: _List_Nil, other: s.revealedOther},
					_Utils_update(
						s,
						{revealed: $elm$core$Dict$empty, revealedOther: 0})),
				p);
		},
		branches);
};
var $author$project$Chain$blockKey = F2(
	function (tracked, b) {
		return A2(
			$elm$core$String$join,
			',',
			A2(
				$elm$core$List$map,
				function (k) {
					return $elm$core$String$fromInt(
						A2($author$project$Chain$get, k, b.counts));
				},
				tracked)) + ('/' + ($elm$core$String$fromInt(b.other) + ('?' + ($elm$core$String$fromInt(b.hidden) + (A2(
			$elm$core$String$join,
			',',
			A2(
				$elm$core$List$map,
				function (_v0) {
					var n = _v0.a;
					var d = _v0.b;
					return n + ('@' + $elm$core$String$fromInt(d));
				},
				b.obls)) + ('!' + A2(
			$elm$core$String$join,
			',',
			A2(
				$elm$core$List$map,
				function (_v1) {
					var n = _v1.a;
					var d = _v1.b;
					return n + ('@' + $elm$core$String$fromInt(d));
				},
				b.forbids))))))));
	});
var $author$project$Chain$onceMarks = function (used) {
	return A2(
		$elm$core$String$join,
		',',
		A2(
			$elm$core$List$map,
			function (_v1) {
				var k = _v1.a;
				var v = _v1.b;
				return _Utils_ap(
					k,
					$elm$core$String$fromInt(v));
			},
			A2(
				$elm$core$List$filter,
				function (_v0) {
					var k = _v0.a;
					return A2($elm$core$String$startsWith, '#', k);
				},
				$elm$core$Dict$toList(used))));
};
var $author$project$Chain$stateKey = F2(
	function (tracked, s) {
		var part = function (dict) {
			return A2(
				$elm$core$String$join,
				',',
				A2(
					$elm$core$List$map,
					function (k) {
						return $elm$core$String$fromInt(
							A2($author$project$Chain$get, k, dict));
					},
					tracked));
		};
		var blocks = function (bs) {
			return A2(
				$elm$core$String$join,
				';',
				A2(
					$elm$core$List$map,
					$author$project$Chain$blockKey(tracked),
					bs));
		};
		return A2(
			$elm$core$String$join,
			'|',
			_List_fromArray(
				[
					part(s.hand),
					part(s.board),
					part(s.discard),
					part(s.gone),
					part(s.used),
					$author$project$Chain$onceMarks(s.used),
					$elm$core$String$fromInt(s.goneTotal),
					$elm$core$String$fromInt(s.handSize),
					A2($author$project$Chain$blockKey, tracked, s.sure),
					$elm$core$String$fromInt(s.prizesTaken),
					A2($author$project$Chain$blockKey, tracked, s.prized),
					blocks(s.top),
					blocks(s.bottom)
				]));
	});
var $author$project$Chain$mergeStates = F2(
	function (env, pairs) {
		return $elm$core$Dict$values(
			A3(
				$elm$core$List$foldl,
				F2(
					function (_v0, acc) {
						var s = _v0.a;
						var p = _v0.b;
						var key = A2($author$project$Chain$stateKey, env.tracked, s);
						var _v1 = A2($elm$core$Dict$get, key, acc);
						if (_v1.$ === 'Just') {
							var _v2 = _v1.a;
							var s0 = _v2.a;
							var p0 = _v2.b;
							return A3(
								$elm$core$Dict$insert,
								key,
								_Utils_Tuple2(s0, p0 + p),
								acc);
						} else {
							return A3(
								$elm$core$Dict$insert,
								key,
								_Utils_Tuple2(s, p),
								acc);
						}
					}),
				$elm$core$Dict$empty,
				pairs));
	});
var $author$project$Chain$choose = F2(
	function (n, k) {
		if ((k < 0) || (_Utils_cmp(k, n) > 0)) {
			return 0;
		} else {
			var small = A2($elm$core$Basics$min, k, n - k);
			return A3(
				$elm$core$List$foldl,
				F2(
					function (i, result) {
						return (result * ((n - small) + i)) / i;
					}),
				1,
				A2($elm$core$List$range, 1, small));
		}
	});
var $author$project$Chain$middle = F2(
	function (env, s) {
		var counts = A3(
			$elm$core$List$foldl,
			F2(
				function (k, d) {
					return A3(
						$elm$core$Dict$insert,
						k,
						A2(
							$elm$core$Basics$max,
							0,
							A2($author$project$Chain$get, k, env.unseen) - A2($author$project$Chain$get, k, s.gone)),
						d);
				}),
			$elm$core$Dict$empty,
			env.tracked);
		return {
			counts: counts,
			forbids: _List_Nil,
			hidden: 0,
			obls: _List_Nil,
			other: A2(
				$elm$core$Basics$max,
				0,
				(env.pool - s.goneTotal) - $elm$core$List$sum(
					$elm$core$Dict$values(counts)))
		};
	});
var $author$project$Chain$InBottom = function (a) {
	return {$: 'InBottom', a: a};
};
var $author$project$Chain$InTop = function (a) {
	return {$: 'InTop', a: a};
};
var $author$project$Chain$nth = F2(
	function (index, list) {
		return $elm$core$List$head(
			A2($elm$core$List$drop, index, list));
	});
var $author$project$Chain$blockAt = F3(
	function (env, s, slot) {
		switch (slot.$) {
			case 'InTop':
				var i = slot.a;
				return A2(
					$elm$core$Maybe$withDefault,
					{counts: $elm$core$Dict$empty, forbids: _List_Nil, hidden: 0, obls: _List_Nil, other: 0},
					A2($author$project$Chain$nth, i, s.top));
			case 'Mid':
				return A2($author$project$Chain$middle, env, s);
			default:
				var i = slot.a;
				return A2(
					$elm$core$Maybe$withDefault,
					{counts: $elm$core$Dict$empty, forbids: _List_Nil, hidden: 0, obls: _List_Nil, other: 0},
					A2($author$project$Chain$nth, i, s.bottom));
		}
	});
var $author$project$Chain$nonEmpty = $elm$core$List$filter(
	function (b) {
		return $author$project$Chain$blockSize(b) > 0;
	});
var $author$project$Chain$removeFirst = F2(
	function (x, list) {
		if (!list.b) {
			return _List_Nil;
		} else {
			var y = list.a;
			var rest = list.b;
			return _Utils_eq(x, y) ? rest : A2(
				$elm$core$List$cons,
				y,
				A2($author$project$Chain$removeFirst, x, rest));
		}
	});
var $author$project$Chain$replaceAt = F3(
	function (index, value, list) {
		return A2(
			$elm$core$List$indexedMap,
			F2(
				function (i, x) {
					return _Utils_eq(i, index) ? value : x;
				}),
			list);
	});
var $author$project$Chain$prizesNow = F2(
	function (env, s) {
		return A2($elm$core$Basics$max, 0, env.prizes - s.prizesTaken);
	});
var $elm$core$Dict$singleton = F2(
	function (key, value) {
		return A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Black, key, value, $elm$core$Dict$RBEmpty_elm_builtin, $elm$core$Dict$RBEmpty_elm_builtin);
	});
var $author$project$Chain$single = function (k) {
	return {
		counts: A2($elm$core$Dict$singleton, k, 1),
		forbids: _List_Nil,
		hidden: 0,
		obls: _List_Nil,
		other: 0
	};
};
var $author$project$Chain$searchMiddle = F4(
	function (env, names, to, _v0) {
		var s = _v0.a;
		var p = _v0.b;
		var poolLeft = env.pool - s.goneTotal;
		var mid = A2($author$project$Chain$middle, env, s);
		var present = A2(
			$elm$core$List$filter,
			function (k) {
				return A2($author$project$Chain$get, k, mid.counts) > 0;
			},
			names);
		var copies = $elm$core$List$sum(
			A2(
				$elm$core$List$map,
				function (k) {
					return A2($author$project$Chain$get, k, mid.counts);
				},
				present));
		var allPrized = (!copies) ? 1 : ((_Utils_cmp(
			copies,
			A2($author$project$Chain$prizesNow, env, s)) > 0) ? 0 : (A2(
			$author$project$Chain$choose,
			A2($author$project$Chain$prizesNow, env, s),
			copies) / A2($author$project$Chain$choose, poolLeft, copies)));
		if (!present.b) {
			return _List_fromArray(
				[
					_Utils_Tuple2(s, p)
				]);
		} else {
			var k = present.a;
			return A2(
				$elm$core$List$filter,
				function (_v2) {
					var q = _v2.b;
					return q > 0;
				},
				_List_fromArray(
					[
						_Utils_Tuple2(
						A3(
							$author$project$Chain$place,
							to,
							$author$project$Chain$single(k),
							_Utils_update(
								s,
								{
									gone: A3($author$project$Chain$bump, k, 1, s.gone),
									goneTotal: s.goneTotal + 1
								})),
						p * (1 - allPrized)),
						_Utils_Tuple2(s, p * allPrized)
					]));
		}
	});
var $author$project$Chain$search = F4(
	function (env, names, to, _v0) {
		var s = _v0.a;
		var p = _v0.b;
		var contains = F2(
			function (block, k) {
				return (A2($author$project$Chain$get, k, block.counts) > 0) || A2(
					$elm$core$List$any,
					function (_v8) {
						var n = _v8.a;
						return _Utils_eq(n, k);
					},
					block.obls);
			});
		var known = $elm$core$List$head(
			A2(
				$elm$core$List$filterMap,
				function (k) {
					var _v6 = A2(
						$elm$core$List$filter,
						function (i) {
							return A2(
								$elm$core$Maybe$withDefault,
								false,
								A2(
									$elm$core$Maybe$map,
									function (b) {
										return A2(contains, b, k);
									},
									A2($author$project$Chain$nth, i, s.top)));
						},
						A2(
							$elm$core$List$range,
							0,
							$elm$core$List$length(s.top) - 1));
					if (_v6.b) {
						var i = _v6.a;
						return $elm$core$Maybe$Just(
							_Utils_Tuple2(
								k,
								$author$project$Chain$InTop(i)));
					} else {
						var _v7 = A2(
							$elm$core$List$filter,
							function (i) {
								return A2(
									$elm$core$Maybe$withDefault,
									false,
									A2(
										$elm$core$Maybe$map,
										function (b) {
											return A2(contains, b, k);
										},
										A2($author$project$Chain$nth, i, s.bottom)));
							},
							A2(
								$elm$core$List$range,
								0,
								$elm$core$List$length(s.bottom) - 1));
						if (_v7.b) {
							var i = _v7.a;
							return $elm$core$Maybe$Just(
								_Utils_Tuple2(
									k,
									$author$project$Chain$InBottom(i)));
						} else {
							return $elm$core$Maybe$Nothing;
						}
					}
				},
				names));
		if (known.$ === 'Just') {
			var _v2 = known.a;
			var k = _v2.a;
			var slot = _v2.b;
			var block = A3($author$project$Chain$blockAt, env, s, slot);
			var shrunk = (A2($author$project$Chain$get, k, block.counts) > 0) ? _Utils_update(
				block,
				{
					counts: A3($author$project$Chain$bump, k, -1, block.counts)
				}) : _Utils_update(
				block,
				{
					obls: A2(
						$author$project$Chain$removeFirst,
						A2(
							$elm$core$Maybe$withDefault,
							_Utils_Tuple2(k, 0),
							$elm$core$List$head(
								A2(
									$elm$core$List$filter,
									function (_v4) {
										var n = _v4.a;
										return _Utils_eq(n, k);
									},
									block.obls))),
						block.obls)
				});
			var without = function () {
				switch (slot.$) {
					case 'InTop':
						var i = slot.a;
						return _Utils_update(
							s,
							{
								top: $author$project$Chain$nonEmpty(
									A3($author$project$Chain$replaceAt, i, shrunk, s.top))
							});
					case 'InBottom':
						var i = slot.a;
						return _Utils_update(
							s,
							{
								bottom: $author$project$Chain$nonEmpty(
									A3($author$project$Chain$replaceAt, i, shrunk, s.bottom))
							});
					default:
						return s;
				}
			}();
			return _List_fromArray(
				[
					_Utils_Tuple2(
					A3(
						$author$project$Chain$place,
						to,
						$author$project$Chain$single(k),
						without),
					p)
				]);
		} else {
			var _v5 = $elm$core$List$head(
				A2(
					$elm$core$List$filter,
					function (k) {
						return A2($author$project$Chain$get, k, s.sure.counts) > 0;
					},
					names));
			if (_v5.$ === 'Just') {
				var k = _v5.a;
				return _List_fromArray(
					[
						_Utils_Tuple2(
						A3(
							$author$project$Chain$place,
							to,
							$author$project$Chain$single(k),
							_Utils_update(
								s,
								{
									sure: {
										counts: A3($author$project$Chain$bump, k, -1, s.sure.counts),
										forbids: _List_Nil,
										hidden: 0,
										obls: _List_Nil,
										other: s.sure.other
									}
								})),
						p)
					]);
			} else {
				return A4(
					$author$project$Chain$searchMiddle,
					env,
					names,
					to,
					_Utils_Tuple2(s, p));
			}
		}
	});
var $author$project$Chain$takeToken = F3(
	function (from, k, s) {
		var less = function (dict) {
			return (A2($author$project$Chain$get, k, dict) > 0) ? $elm$core$Maybe$Just(
				A3($author$project$Chain$bump, k, -1, dict)) : $elm$core$Maybe$Nothing;
		};
		switch (from.$) {
			case 'PHand':
				return A2(
					$elm$core$Maybe$map,
					function (d) {
						return _Utils_update(
							s,
							{hand: d, handSize: s.handSize - 1});
					},
					less(s.hand));
			case 'PBoard':
				return A2(
					$elm$core$Maybe$map,
					function (d) {
						return _Utils_update(
							s,
							{board: d});
					},
					less(s.board));
			case 'PDiscard':
				return A2(
					$elm$core$Maybe$map,
					function (d) {
						return _Utils_update(
							s,
							{discard: d});
					},
					less(s.discard));
			case 'PRevealed':
				return A2(
					$elm$core$Maybe$map,
					function (d) {
						return _Utils_update(
							s,
							{revealed: d});
					},
					less(s.revealed));
			case 'PPrize':
				return A2(
					$elm$core$Maybe$map,
					function (d) {
						return _Utils_update(
							s,
							{
								prized: {counts: d, forbids: _List_Nil, hidden: 0, obls: _List_Nil, other: s.prized.other}
							});
					},
					less(s.prized.counts));
			default:
				return $elm$core$Maybe$Nothing;
		}
	});
var $author$project$Chain$moveOne = F5(
	function (env, names, from, to, _v0) {
		var s = _v0.a;
		var p = _v0.b;
		if (from.$ === 'PDeck') {
			return A4(
				$author$project$Chain$search,
				env,
				names,
				to,
				_Utils_Tuple2(s, p));
		} else {
			var _v2 = $elm$core$List$head(
				A2(
					$elm$core$List$filterMap,
					function (k) {
						return A2(
							$elm$core$Maybe$map,
							function (without) {
								return _Utils_Tuple2(k, without);
							},
							A3($author$project$Chain$takeToken, from, k, s));
					},
					names));
			if (_v2.$ === 'Just') {
				var _v3 = _v2.a;
				var k = _v3.a;
				var without = _v3.b;
				return _List_fromArray(
					[
						_Utils_Tuple2(
						A3(
							$author$project$Chain$place,
							to,
							$author$project$Chain$single(k),
							without),
						p)
					]);
			} else {
				return _List_fromArray(
					[
						_Utils_Tuple2(s, p)
					]);
			}
		}
	});
var $author$project$Chain$hiddenTotal = function (s) {
	return $elm$core$List$sum(
		A2(
			$elm$core$List$map,
			function ($) {
				return $.hidden;
			},
			_Utils_ap(s.top, s.bottom)));
};
var $author$project$Chain$deckOthers = F2(
	function (env, s) {
		return A2(
			$elm$core$Basics$max,
			0,
			((env.pool - s.goneTotal) - A2($author$project$Chain$prizesNow, env, s)) - $author$project$Chain$hiddenTotal(s));
	});
var $author$project$Chain$slotSize = F3(
	function (env, s, slot) {
		if (slot.$ === 'Mid') {
			return A2($author$project$Chain$deckOthers, env, s) + $author$project$Chain$blockSize(s.sure);
		} else {
			return $author$project$Chain$blockSize(
				A3($author$project$Chain$blockAt, env, s, slot));
		}
	});
var $author$project$Chain$Mid = {$: 'Mid'};
var $author$project$Chain$slotsFor = F2(
	function (end, s) {
		var fromTop = _Utils_ap(
			A2(
				$elm$core$List$indexedMap,
				F2(
					function (i, _v1) {
						return $author$project$Chain$InTop(i);
					}),
				s.top),
			_Utils_ap(
				_List_fromArray(
					[$author$project$Chain$Mid]),
				A2(
					$elm$core$List$indexedMap,
					F2(
						function (i, _v2) {
							return $author$project$Chain$InBottom(i);
						}),
					s.bottom)));
		if (end.$ === 'FromTop') {
			return fromTop;
		} else {
			return $elm$core$List$reverse(fromTop);
		}
	});
var $author$project$Chain$takeBlock = F3(
	function (env, block, n) {
		var total = A2(
			$author$project$Chain$choose,
			$author$project$Chain$blockSize(block),
			n);
		var keys = A2(
			$elm$core$List$map,
			function (k) {
				return _Utils_Tuple2(
					k,
					A2($author$project$Chain$get, k, block.counts));
			},
			env.tracked);
		var go = F2(
			function (remaining, left) {
				if (!remaining.b) {
					return (_Utils_cmp(left, block.other) < 1) ? _List_fromArray(
						[
							_Utils_Tuple3(
							$elm$core$Dict$empty,
							left,
							A2($author$project$Chain$choose, block.other, left))
						]) : _List_Nil;
				} else {
					var _v1 = remaining.a;
					var key = _v1.a;
					var have = _v1.b;
					var rest = remaining.b;
					return A2(
						$elm$core$List$concatMap,
						function (c) {
							return A2(
								$elm$core$List$map,
								function (_v2) {
									var d = _v2.a;
									var o = _v2.b;
									var w = _v2.c;
									return _Utils_Tuple3(
										A3($elm$core$Dict$insert, key, c, d),
										o,
										w * A2($author$project$Chain$choose, have, c));
								},
								A2(go, rest, left - c));
						},
						A2(
							$elm$core$List$range,
							0,
							A2($elm$core$Basics$min, left, have)));
				}
			});
		return A2(
			$elm$core$List$map,
			function (_v3) {
				var taken = _v3.a;
				var other = _v3.b;
				var w = _v3.c;
				return _Utils_Tuple3(
					{counts: taken, forbids: _List_Nil, hidden: 0, obls: _List_Nil, other: other},
					{
						counts: A2(
							$elm$core$Dict$map,
							F2(
								function (k, c) {
									return c - A2($author$project$Chain$get, k, taken);
								}),
							block.counts),
						forbids: block.forbids,
						hidden: block.hidden,
						obls: block.obls,
						other: block.other - other
					},
					w / total);
			},
			A2(go, keys, n));
	});
var $author$project$Chain$takeFrom = F4(
	function (slot, taken, remainder, s) {
		var revealedNow = _Utils_update(
			s,
			{
				revealed: A2($author$project$Chain$addCounts, taken.counts, s.revealed),
				revealedOther: s.revealedOther + taken.other
			});
		switch (slot.$) {
			case 'InTop':
				var i = slot.a;
				return _Utils_update(
					revealedNow,
					{
						top: A3($author$project$Chain$replaceAt, i, remainder, s.top)
					});
			case 'Mid':
				return _Utils_update(
					revealedNow,
					{
						gone: A2($author$project$Chain$addCounts, taken.counts, s.gone),
						goneTotal: s.goneTotal + $author$project$Chain$blockSize(taken)
					});
			default:
				var i = slot.a;
				return _Utils_update(
					revealedNow,
					{
						bottom: A3($author$project$Chain$replaceAt, i, remainder, s.bottom)
					});
		}
	});
var $elm$core$List$maximum = function (list) {
	if (list.b) {
		var x = list.a;
		var xs = list.b;
		return $elm$core$Maybe$Just(
			A3($elm$core$List$foldl, $elm$core$Basics$max, x, xs));
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $elm$core$Tuple$second = function (_v0) {
	var y = _v0.b;
	return y;
};
var $author$project$Chain$forbidDepth = F2(
	function (block, k) {
		return A2(
			$elm$core$Maybe$withDefault,
			0,
			$elm$core$List$maximum(
				A2(
					$elm$core$List$map,
					$elm$core$Tuple$second,
					A2(
						$elm$core$List$filter,
						function (_v0) {
							var n = _v0.a;
							return _Utils_eq(n, k);
						},
						block.forbids))));
	});
var $author$project$Chain$placements = F3(
	function (block, size, zones) {
		var clip = function (d) {
			return A2(
				$elm$core$Basics$max,
				0,
				A2($elm$core$Basics$min, size, d));
		};
		var go = F3(
			function (remaining, counts, weight) {
				if (!remaining.b) {
					return _List_fromArray(
						[
							_Utils_Tuple3(_List_Nil, counts, weight)
						]);
				} else {
					var _v1 = remaining.a;
					var k = _v1.a;
					var d = _v1.b;
					var rest = remaining.b;
					return A2(
						$elm$core$List$concatMap,
						function (_v3) {
							var zi = _v3.a;
							var z = _v3.b;
							var used = A2(
								$elm$core$Maybe$withDefault,
								0,
								A2($elm$core$Dict$get, zi, counts));
							var room = (z.high - z.low) - used;
							return (room <= 0) ? _List_Nil : A2(
								$elm$core$List$map,
								function (_v4) {
									var zs = _v4.a;
									var c = _v4.b;
									var w = _v4.c;
									return _Utils_Tuple3(
										A2(
											$elm$core$List$cons,
											_Utils_Tuple2(
												_Utils_Tuple2(k, d),
												zi),
											zs),
										c,
										w);
								},
								A3(
									go,
									rest,
									A3($elm$core$Dict$insert, zi, used + 1, counts),
									weight * room));
						},
						A2(
							$elm$core$List$filter,
							function (_v2) {
								var z = _v2.b;
								return (_Utils_cmp(
									z.low,
									clip(
										A2($author$project$Chain$forbidDepth, block, k))) > -1) && (_Utils_cmp(
									z.high,
									clip(d)) < 1);
							},
							A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, zones)));
				}
			});
		return A3(go, block.obls, $elm$core$Dict$empty, 1);
	});
var $author$project$Chain$plainBlock = F2(
	function (counts, other) {
		return {counts: counts, forbids: _List_Nil, hidden: 0, obls: _List_Nil, other: other};
	});
var $elm$core$List$sortBy = _List_sortBy;
var $elm$core$List$sort = function (xs) {
	return A2($elm$core$List$sortBy, $elm$core$Basics$identity, xs);
};
var $author$project$Chain$regionZones = F3(
	function (block, size, cut) {
		var clip = function (d) {
			return A2(
				$elm$core$Basics$max,
				0,
				A2($elm$core$Basics$min, size, d));
		};
		var bounds = A3(
			$elm$core$List$foldl,
			F2(
				function (b, acc) {
					return A2($elm$core$List$member, b, acc) ? acc : _Utils_ap(
						acc,
						_List_fromArray(
							[b]));
				}),
			_List_Nil,
			$elm$core$List$sort(
				_Utils_ap(
					_List_fromArray(
						[0, size, cut]),
					_Utils_ap(
						A2(
							$elm$core$List$concatMap,
							function (_v0) {
								var k = _v0.a;
								var d = _v0.b;
								return _List_fromArray(
									[
										clip(
										A2($author$project$Chain$forbidDepth, block, k)),
										clip(d)
									]);
							},
							block.obls),
						A2(
							$elm$core$List$map,
							function (_v1) {
								var d = _v1.b;
								return clip(d);
							},
							block.forbids)))));
		return A3(
			$elm$core$List$map2,
			F2(
				function (lo, hi) {
					return {high: hi, low: lo};
				}),
			bounds,
			A2($elm$core$List$drop, 1, bounds));
	});
var $author$project$Chain$singleOrOther = F2(
	function (env, k) {
		return A2($elm$core$List$member, k, env.tracked) ? {
			counts: A2($elm$core$Dict$singleton, k, 1),
			forbids: _List_Nil,
			hidden: 0,
			obls: _List_Nil,
			other: 0
		} : {counts: $elm$core$Dict$empty, forbids: _List_Nil, hidden: 0, obls: _List_Nil, other: 1};
	});
var $author$project$Chain$takeRegion = F5(
	function (env, near, block, m0, s) {
		var zonesForbid = function (upper) {
			return A2(
				$elm$core$List$map,
				$elm$core$Tuple$first,
				A2(
					$elm$core$List$filter,
					function (_v14) {
						var d = _v14.b;
						return _Utils_cmp(upper, d) < 1;
					},
					block.forbids));
		};
		var size = $author$project$Chain$blockSize(block);
		var resolve = F4(
			function (zonesLeft, got, st, p) {
				resolve:
				while (true) {
					if (!zonesLeft.b) {
						return _List_fromArray(
							[
								_Utils_Tuple3(got, st, p)
							]);
					} else {
						var _v1 = zonesLeft.a;
						var count = _v1.a;
						var upper = _v1.b;
						var rest = zonesLeft.b;
						if (count <= 0) {
							var $temp$zonesLeft = rest,
								$temp$got = got,
								$temp$st = st,
								$temp$p = p;
							zonesLeft = $temp$zonesLeft;
							got = $temp$got;
							st = $temp$st;
							p = $temp$p;
							continue resolve;
						} else {
							var mid = A2($author$project$Chain$middle, env, st);
							var free = _Utils_update(
								mid,
								{
									counts: A2(
										$elm$core$Dict$filter,
										F2(
											function (k, _v3) {
												return !A2(
													$elm$core$List$member,
													k,
													zonesForbid(upper));
											}),
										mid.counts)
								});
							return A2(
								$elm$core$List$concatMap,
								function (_v2) {
									var fromPool = _v2.a;
									var w2 = _v2.c;
									return A4(
										resolve,
										rest,
										A2($author$project$Chain$mergeBlock, got, fromPool),
										_Utils_update(
											st,
											{
												gone: A2($author$project$Chain$addCounts, fromPool.counts, st.gone),
												goneTotal: st.goneTotal + $author$project$Chain$blockSize(fromPool)
											}),
										p * w2);
								},
								A3($author$project$Chain$takeBlock, env, free, count));
						}
					}
				}
			});
		var m = A2($elm$core$Basics$min, m0, size);
		var shift = function (d) {
			return near ? (d - m) : A2($elm$core$Basics$min, d, size - m);
		};
		var cut = near ? m : (size - m);
		var inDrawZone = function (z) {
			return near ? (_Utils_cmp(z.high, cut) < 1) : (_Utils_cmp(z.low, cut) > -1);
		};
		var zones = A3($author$project$Chain$regionZones, block, size, cut);
		var all = A3($author$project$Chain$placements, block, size, zones);
		var merged = A3(
			$elm$core$List$foldl,
			F2(
				function (o, acc) {
					var same = function (x) {
						return _Utils_eq(
							$elm$core$List$sort(x.taken),
							$elm$core$List$sort(o.taken)) && _Utils_eq(x.free, o.free);
					};
					return A2($elm$core$List$any, same, acc) ? A2(
						$elm$core$List$map,
						function (x) {
							return same(x) ? _Utils_update(
								x,
								{weight: x.weight + o.weight}) : x;
						},
						acc) : _Utils_ap(
						acc,
						_List_fromArray(
							[o]));
				}),
			_List_Nil,
			A2(
				$elm$core$List$map,
				function (_v10) {
					var placed = _v10.a;
					var counts = _v10.b;
					var weight = _v10.c;
					return {
						free: A2(
							$elm$core$List$map,
							function (_v12) {
								var zi = _v12.a;
								var z = _v12.b;
								return _Utils_Tuple2(
									(z.high - z.low) - A2(
										$elm$core$Maybe$withDefault,
										0,
										A2($elm$core$Dict$get, zi, counts)),
									z.high);
							},
							A2(
								$elm$core$List$filter,
								function (_v11) {
									var z = _v11.b;
									return inDrawZone(z);
								},
								A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, zones))),
						taken: A2(
							$elm$core$List$map,
							$elm$core$Tuple$first,
							A2(
								$elm$core$List$filter,
								function (_v13) {
									var zi = _v13.b;
									return A2(
										$elm$core$Maybe$withDefault,
										false,
										A2(
											$elm$core$Maybe$map,
											inDrawZone,
											$elm$core$List$head(
												A2($elm$core$List$drop, zi, zones))));
								},
								placed)),
						weight: weight
					};
				},
				all));
		var total = $elm$core$List$sum(
			A2(
				$elm$core$List$map,
				function (_v9) {
					var w = _v9.c;
					return w;
				},
				all));
		return ((total <= 0) || (m <= 0)) ? _List_Nil : A2(
			$elm$core$List$concatMap,
			function (o) {
				var left = A3($elm$core$List$foldl, $author$project$Chain$removeFirst, block.obls, o.taken);
				var remainder = _Utils_update(
					block,
					{
						forbids: A2(
							$elm$core$List$filter,
							function (_v7) {
								var d = _v7.b;
								return d > 0;
							},
							A2(
								$elm$core$List$map,
								function (_v6) {
									var k = _v6.a;
									var d = _v6.b;
									return _Utils_Tuple2(
										k,
										shift(d));
								},
								block.forbids)),
						hidden: block.hidden - $elm$core$List$sum(
							A2($elm$core$List$map, $elm$core$Tuple$first, o.free)),
						obls: A2(
							$elm$core$List$map,
							function (_v8) {
								var k = _v8.a;
								var d = _v8.b;
								return _Utils_Tuple2(
									k,
									A2(
										$elm$core$Basics$max,
										1,
										shift(d)));
							},
							left)
					});
				var known = A3(
					$elm$core$List$foldl,
					F2(
						function (_v5, acc) {
							var k = _v5.a;
							return A2(
								$author$project$Chain$mergeBlock,
								acc,
								A2($author$project$Chain$singleOrOther, env, k));
						}),
					A2($author$project$Chain$plainBlock, $elm$core$Dict$empty, 0),
					o.taken);
				return A2(
					$elm$core$List$map,
					function (_v4) {
						var got = _v4.a;
						var st = _v4.b;
						var p = _v4.c;
						return {got: got, remainder: remainder, state: st, weight: p};
					},
					A4(resolve, o.free, known, s, o.weight / total));
			},
			merged);
	});
var $author$project$Chain$takeSlot = F5(
	function (env, end, slot, m, s) {
		if (slot.$ === 'Mid') {
			var sureSize = $author$project$Chain$blockSize(s.sure);
			var others = A2($author$project$Chain$deckOthers, env, s);
			var total = A2($author$project$Chain$choose, others + sureSize, m);
			return A2(
				$elm$core$List$concatMap,
				function (j) {
					var weight = (A2($author$project$Chain$choose, sureSize, j) * A2($author$project$Chain$choose, others, m - j)) / total;
					return ((weight <= 0) || (_Utils_cmp(m - j, others) > 0)) ? _List_Nil : A2(
						$elm$core$List$concatMap,
						function (_v1) {
							var fromSure = _v1.a;
							var sureLeft = _v1.b;
							var w1 = _v1.c;
							return A2(
								$elm$core$List$map,
								function (_v2) {
									var fromPool = _v2.a;
									var w2 = _v2.c;
									return _Utils_Tuple2(
										_Utils_update(
											s,
											{
												gone: A2($author$project$Chain$addCounts, fromPool.counts, s.gone),
												goneTotal: s.goneTotal + $author$project$Chain$blockSize(fromPool),
												revealed: A2(
													$author$project$Chain$addCounts,
													fromPool.counts,
													A2($author$project$Chain$addCounts, fromSure.counts, s.revealed)),
												revealedOther: (s.revealedOther + fromSure.other) + fromPool.other,
												sure: sureLeft
											}),
										(weight * w1) * w2);
								},
								A3(
									$author$project$Chain$takeBlock,
									env,
									A2($author$project$Chain$middle, env, s),
									m - j));
						},
						A3($author$project$Chain$takeBlock, env, s.sure, j));
				},
				A2(
					$elm$core$List$range,
					0,
					A2($elm$core$Basics$min, m, sureSize)));
		} else {
			var near = function () {
				if (slot.$ === 'InBottom') {
					return _Utils_eq(end, $author$project$Chain$FromBottom);
				} else {
					return _Utils_eq(end, $author$project$Chain$FromTop);
				}
			}();
			var block = A3($author$project$Chain$blockAt, env, s, slot);
			if ((!$elm$core$List$isEmpty(block.obls)) || (!$elm$core$List$isEmpty(block.forbids))) {
				return A2(
					$elm$core$List$map,
					function (t) {
						return _Utils_Tuple2(
							A4($author$project$Chain$takeFrom, slot, t.got, t.remainder, t.state),
							t.weight);
					},
					A5($author$project$Chain$takeRegion, env, near, block, m, s));
			} else {
				if (!block.hidden) {
					return A2(
						$elm$core$List$map,
						function (_v3) {
							var taken = _v3.a;
							var remainder = _v3.b;
							var w = _v3.c;
							return _Utils_Tuple2(
								A4($author$project$Chain$takeFrom, slot, taken, remainder, s),
								w);
						},
						A3($author$project$Chain$takeBlock, env, block, m));
				} else {
					var knownBlock = _Utils_update(
						block,
						{hidden: 0});
					var knownSize = $author$project$Chain$blockSize(knownBlock);
					var total = A2($author$project$Chain$choose, knownSize + block.hidden, m);
					return A2(
						$elm$core$List$concatMap,
						function (j) {
							var weight = (A2($author$project$Chain$choose, block.hidden, j) * A2($author$project$Chain$choose, knownSize, m - j)) / total;
							return ((weight <= 0) || (_Utils_cmp(m - j, knownSize) > 0)) ? _List_Nil : A2(
								$elm$core$List$concatMap,
								function (_v4) {
									var fromKnown = _v4.a;
									var knownRest = _v4.b;
									var w1 = _v4.c;
									return A2(
										$elm$core$List$map,
										function (_v5) {
											var fromPool = _v5.a;
											var w2 = _v5.c;
											var opened = A4(
												$author$project$Chain$takeFrom,
												slot,
												A2($author$project$Chain$mergeBlock, fromKnown, fromPool),
												_Utils_update(
													knownRest,
													{hidden: block.hidden - j}),
												s);
											return _Utils_Tuple2(
												_Utils_update(
													opened,
													{
														gone: A2($author$project$Chain$addCounts, fromPool.counts, opened.gone),
														goneTotal: opened.goneTotal + $author$project$Chain$blockSize(fromPool)
													}),
												(weight * w1) * w2);
										},
										A3(
											$author$project$Chain$takeBlock,
											env,
											A2($author$project$Chain$middle, env, s),
											j));
								},
								A3($author$project$Chain$takeBlock, env, knownBlock, m - j));
						},
						A2(
							$elm$core$List$range,
							0,
							A2($elm$core$Basics$min, m, block.hidden)));
				}
			}
		}
	});
var $author$project$Chain$reveal = F4(
	function (env, end, n, start) {
		var go = F3(
			function (slots, left, _v0) {
				go:
				while (true) {
					var s = _v0.a;
					var p = _v0.b;
					if (slots.b) {
						if (left <= 0) {
							return _List_fromArray(
								[
									_Utils_Tuple2(s, p)
								]);
						} else {
							if (slots.b) {
								var slot = slots.a;
								var rest = slots.b;
								var m = A2(
									$elm$core$Basics$min,
									left,
									A3($author$project$Chain$slotSize, env, s, slot));
								if (m <= 0) {
									var $temp$slots = rest,
										$temp$left = left,
										$temp$_v0 = _Utils_Tuple2(s, p);
									slots = $temp$slots;
									left = $temp$left;
									_v0 = $temp$_v0;
									continue go;
								} else {
									return A2(
										$elm$core$List$concatMap,
										function (_v3) {
											var s2 = _v3.a;
											var w = _v3.b;
											return A3(
												go,
												rest,
												left - m,
												_Utils_Tuple2(s2, p * w));
										},
										A5($author$project$Chain$takeSlot, env, end, slot, m, s));
								}
							} else {
								return _List_fromArray(
									[
										_Utils_Tuple2(s, p)
									]);
							}
						}
					} else {
						return _List_fromArray(
							[
								_Utils_Tuple2(s, p)
							]);
					}
				}
			});
		return A2(
			$elm$core$List$map,
			function (_v4) {
				var s = _v4.a;
				var p = _v4.b;
				return _Utils_Tuple2(
					_Utils_update(
						s,
						{
							bottom: $author$project$Chain$nonEmpty(s.bottom),
							top: $author$project$Chain$nonEmpty(s.top)
						}),
					p);
			},
			A3(
				go,
				A2($author$project$Chain$slotsFor, end, start),
				n,
				_Utils_Tuple2(start, 1)));
	});
var $author$project$Chain$runAction = F3(
	function (env, action, branches) {
		switch (action.$) {
			case 'Reveal':
				var end = action.a;
				var n = action.b;
				return A2(
					$elm$core$List$concatMap,
					function (_v1) {
						var s = _v1.a;
						var p = _v1.b;
						return A2(
							$elm$core$List$map,
							function (_v2) {
								var s2 = _v2.a;
								var w = _v2.b;
								return _Utils_Tuple2(s2, p * w);
							},
							A4($author$project$Chain$reveal, env, end, n, s));
					},
					branches);
			case 'Move':
				var m = action.a;
				return A3(
					$elm$core$List$foldl,
					F2(
						function (_v3, acc) {
							return A2(
								$elm$core$List$concatMap,
								A4($author$project$Chain$moveOne, env, m.names, m.from, m.to),
								acc);
						}),
					branches,
					A2(
						$elm$core$List$range,
						1,
						A2($elm$core$Basics$max, 1, m.count)));
			case 'Rest':
				var to = action.a;
				return A2(
					$elm$core$List$map,
					function (_v4) {
						var s = _v4.a;
						var p = _v4.b;
						return _Utils_Tuple2(
							A3(
								$author$project$Chain$place,
								to,
								{counts: s.revealed, forbids: _List_Nil, hidden: 0, obls: _List_Nil, other: s.revealedOther},
								_Utils_update(
									s,
									{revealed: $elm$core$Dict$empty, revealedOther: 0})),
							p);
					},
					branches);
			case 'Shuffle':
				return A2(
					$elm$core$List$map,
					function (_v5) {
						var s = _v5.a;
						var p = _v5.b;
						var blocks = _Utils_ap(s.top, s.bottom);
						return _Utils_Tuple2(
							_Utils_update(
								s,
								{
									bottom: _List_Nil,
									sure: A3($elm$core$List$foldl, $author$project$Chain$mergeBlock, s.sure, blocks),
									top: _List_Nil
								}),
							p);
					},
					branches);
			case 'Prize':
				var n = action.a;
				return A2(
					$elm$core$List$concatMap,
					function (_v6) {
						var s = _v6.a;
						var p = _v6.b;
						var unknownLeft = A2(
							$elm$core$Basics$min,
							A2($author$project$Chain$prizesNow, env, s),
							$author$project$Chain$blockSize(
								A2($author$project$Chain$middle, env, s)));
						var knownSize = $author$project$Chain$blockSize(s.prized);
						var m = A2($elm$core$Basics$min, n, unknownLeft + knownSize);
						var total = A2($author$project$Chain$choose, unknownLeft + knownSize, m);
						return (m <= 0) ? _List_fromArray(
							[
								_Utils_Tuple2(s, p)
							]) : A2(
							$elm$core$List$concatMap,
							function (j) {
								var weight = (A2($author$project$Chain$choose, knownSize, j) * A2($author$project$Chain$choose, unknownLeft, m - j)) / total;
								return (weight <= 0) ? _List_Nil : A2(
									$elm$core$List$concatMap,
									function (_v7) {
										var fromKnown = _v7.a;
										var knownRest = _v7.b;
										var w1 = _v7.c;
										return A2(
											$elm$core$List$map,
											function (_v8) {
												var fromPool = _v8.a;
												var w2 = _v8.c;
												return _Utils_Tuple2(
													_Utils_update(
														s,
														{
															gone: A2($author$project$Chain$addCounts, fromPool.counts, s.gone),
															goneTotal: s.goneTotal + $author$project$Chain$blockSize(fromPool),
															prized: knownRest,
															prizesTaken: s.prizesTaken + (m - j),
															revealed: A2(
																$author$project$Chain$addCounts,
																fromPool.counts,
																A2($author$project$Chain$addCounts, fromKnown.counts, s.revealed)),
															revealedOther: (s.revealedOther + fromKnown.other) + fromPool.other
														}),
													((p * weight) * w1) * w2);
											},
											A3(
												$author$project$Chain$takeBlock,
												env,
												A2($author$project$Chain$middle, env, s),
												m - j));
									},
									A3($author$project$Chain$takeBlock, env, s.prized, j));
							},
							A2(
								$elm$core$List$range,
								0,
								A2($elm$core$Basics$min, m, knownSize)));
					},
					branches);
			default:
				var n = action.a;
				return A2(
					$elm$core$List$map,
					function (_v9) {
						var s = _v9.a;
						var p = _v9.b;
						return _Utils_Tuple2(
							_Utils_update(
								s,
								{
									handSize: A2($elm$core$Basics$max, 0, s.handSize - n)
								}),
							p);
					},
					branches);
		}
	});
var $author$project$Chain$spend = F3(
	function (env, event, s) {
		var marked = event.once ? _Utils_update(
			s,
			{
				used: A3(
					$author$project$Chain$bump,
					$author$project$Chain$onceKey(event),
					1,
					s.used)
			}) : s;
		var _v0 = A3($author$project$Chain$pickUnused, env, event.consumes, marked);
		if (_v0.$ === 'Just') {
			var k = _v0.a;
			return _Utils_update(
				marked,
				{
					used: A3($author$project$Chain$bump, k, 1, marked.used)
				});
		} else {
			return marked;
		}
	});
var $author$project$Chain$fireOutcomes = F3(
	function (env, event, s) {
		return A2(
			$author$project$Chain$mergeStates,
			env,
			$author$project$Chain$finish(
				function (begun) {
					return A3(
						$elm$core$List$foldl,
						$author$project$Chain$runAction(env),
						begun,
						event.actions);
				}(
					_List_fromArray(
						[
							_Utils_Tuple2(
							A3($author$project$Chain$spend, env, event, s),
							1)
						]))));
	});
var $author$project$Chain$isDeckZone = function (zone) {
	return _Utils_eq(zone, $author$project$Chain$TopOf) || _Utils_eq(zone, $author$project$Chain$BottomOf);
};
var $author$project$Chain$goalIn = F3(
	function (env, c, s) {
		if ($author$project$Chain$isDeckZone(c.zone)) {
			var end = _Utils_eq(c.zone, $author$project$Chain$TopOf) ? $author$project$Chain$FromTop : $author$project$Chain$FromBottom;
			return A3(
				$elm$core$List$foldl,
				F2(
					function (_v0, _v1) {
						var looked = _v0.a;
						var w = _v0.b;
						var prob = _v1.a;
						var exp = _v1.b;
						var n = $elm$core$List$sum(
							A2(
								$elm$core$List$map,
								function (k) {
									return A2($author$project$Chain$get, k, looked.revealed);
								},
								c.names));
						return _Utils_Tuple2(
							prob + (A2($author$project$Chain$inRange, c, n) ? w : 0),
							exp + (w * n));
					}),
				_Utils_Tuple2(0, 0),
				A4(
					$author$project$Chain$reveal,
					env,
					end,
					c.depth,
					_Utils_update(
						s,
						{revealed: $elm$core$Dict$empty, revealedOther: 0})));
		} else {
			var v = A3($author$project$Chain$amount, env, c, s);
			return _Utils_Tuple2(
				A2($author$project$Chain$inRange, c, v) ? 1 : 0,
				v);
		}
	});
var $elm$core$List$partition = F2(
	function (pred, list) {
		var step = F2(
			function (x, _v0) {
				var trues = _v0.a;
				var falses = _v0.b;
				return pred(x) ? _Utils_Tuple2(
					A2($elm$core$List$cons, x, trues),
					falses) : _Utils_Tuple2(
					trues,
					A2($elm$core$List$cons, x, falses));
			});
		return A3(
			$elm$core$List$foldr,
			step,
			_Utils_Tuple2(_List_Nil, _List_Nil),
			list);
	});
var $elm$core$Dict$sizeHelp = F2(
	function (n, dict) {
		sizeHelp:
		while (true) {
			if (dict.$ === 'RBEmpty_elm_builtin') {
				return n;
			} else {
				var left = dict.d;
				var right = dict.e;
				var $temp$n = A2($elm$core$Dict$sizeHelp, n + 1, right),
					$temp$dict = left;
				n = $temp$n;
				dict = $temp$dict;
				continue sizeHelp;
			}
		}
	});
var $elm$core$Dict$size = function (dict) {
	return A2($elm$core$Dict$sizeHelp, 0, dict);
};
var $elm$core$List$takeReverse = F3(
	function (n, list, kept) {
		takeReverse:
		while (true) {
			if (n <= 0) {
				return kept;
			} else {
				if (!list.b) {
					return kept;
				} else {
					var x = list.a;
					var xs = list.b;
					var $temp$n = n - 1,
						$temp$list = xs,
						$temp$kept = A2($elm$core$List$cons, x, kept);
					n = $temp$n;
					list = $temp$list;
					kept = $temp$kept;
					continue takeReverse;
				}
			}
		}
	});
var $elm$core$List$takeTailRec = F2(
	function (n, list) {
		return $elm$core$List$reverse(
			A3($elm$core$List$takeReverse, n, list, _List_Nil));
	});
var $elm$core$List$takeFast = F3(
	function (ctr, n, list) {
		if (n <= 0) {
			return _List_Nil;
		} else {
			var _v0 = _Utils_Tuple2(n, list);
			_v0$1:
			while (true) {
				_v0$5:
				while (true) {
					if (!_v0.b.b) {
						return list;
					} else {
						if (_v0.b.b.b) {
							switch (_v0.a) {
								case 1:
									break _v0$1;
								case 2:
									var _v2 = _v0.b;
									var x = _v2.a;
									var _v3 = _v2.b;
									var y = _v3.a;
									return _List_fromArray(
										[x, y]);
								case 3:
									if (_v0.b.b.b.b) {
										var _v4 = _v0.b;
										var x = _v4.a;
										var _v5 = _v4.b;
										var y = _v5.a;
										var _v6 = _v5.b;
										var z = _v6.a;
										return _List_fromArray(
											[x, y, z]);
									} else {
										break _v0$5;
									}
								default:
									if (_v0.b.b.b.b && _v0.b.b.b.b.b) {
										var _v7 = _v0.b;
										var x = _v7.a;
										var _v8 = _v7.b;
										var y = _v8.a;
										var _v9 = _v8.b;
										var z = _v9.a;
										var _v10 = _v9.b;
										var w = _v10.a;
										var tl = _v10.b;
										return (ctr > 1000) ? A2(
											$elm$core$List$cons,
											x,
											A2(
												$elm$core$List$cons,
												y,
												A2(
													$elm$core$List$cons,
													z,
													A2(
														$elm$core$List$cons,
														w,
														A2($elm$core$List$takeTailRec, n - 4, tl))))) : A2(
											$elm$core$List$cons,
											x,
											A2(
												$elm$core$List$cons,
												y,
												A2(
													$elm$core$List$cons,
													z,
													A2(
														$elm$core$List$cons,
														w,
														A3($elm$core$List$takeFast, ctr + 1, n - 4, tl)))));
									} else {
										break _v0$5;
									}
							}
						} else {
							if (_v0.a === 1) {
								break _v0$1;
							} else {
								break _v0$5;
							}
						}
					}
				}
				return list;
			}
			var _v1 = _v0.b;
			var x = _v1.a;
			return _List_fromArray(
				[x]);
		}
	});
var $elm$core$List$take = F2(
	function (n, list) {
		return A3($elm$core$List$takeFast, 0, n, list);
	});
var $author$project$Chain$run = function (input) {
	var sureTotal = $elm$core$List$sum(
		$elm$core$Dict$values(input.sure));
	var regionBlock = F2(
		function (exactCount, r) {
			var obls = A2(
				$elm$core$List$map,
				function (_v37) {
					var k = _v37.a;
					var d = _v37.b;
					return _Utils_Tuple2(
						k,
						A2($elm$core$Basics$max, 1, d - exactCount));
				},
				r.has);
			var depths = A2(
				$elm$core$List$map,
				$elm$core$Tuple$second,
				_Utils_ap(r.has, r.forbid));
			var size = A2(
				$elm$core$Maybe$withDefault,
				0,
				$elm$core$List$maximum(depths)) - exactCount;
			return (size <= 0) ? _List_Nil : _List_fromArray(
				[
					{
					counts: $elm$core$Dict$empty,
					forbids: A2(
						$elm$core$List$filter,
						function (_v36) {
							var d = _v36.b;
							return d > 0;
						},
						A2(
							$elm$core$List$map,
							function (_v35) {
								var k = _v35.a;
								var d = _v35.b;
								return _Utils_Tuple2(k, d - exactCount);
							},
							r.forbid)),
					hidden: A2(
						$elm$core$Basics$max,
						0,
						size - $elm$core$List$length(obls)),
					obls: obls,
					other: 0
				}
				]);
		});
	var topRegionBlocks = A2(
		regionBlock,
		$elm$core$List$length(input.top),
		input.topRegion);
	var placedNames = _Utils_ap(input.top, input.bottom);
	var placedCounts = A3(
		$elm$core$List$foldl,
		F2(
			function (k, acc) {
				return A3($author$project$Chain$bump, k, 1, acc);
			}),
		$elm$core$Dict$empty,
		placedNames);
	var objective = $elm$core$List$head(input.goals);
	var names = function (action) {
		if (action.$ === 'Move') {
			var m = action.a;
			return m.names;
		} else {
			return _List_Nil;
		}
	};
	var groupNames = function (g) {
		return _Utils_ap(
			A2($elm$core$List$map, $elm$core$Tuple$first, g.has),
			A2($elm$core$List$map, $elm$core$Tuple$first, g.forbid));
	};
	var tracked = A3(
		$elm$core$List$foldl,
		F2(
			function (k, acc) {
				return A2($elm$core$List$member, k, acc) ? acc : _Utils_ap(
					acc,
					_List_fromArray(
						[k]));
			}),
		_List_Nil,
		_Utils_ap(
			A2(
				$elm$core$List$concatMap,
				function (c) {
					return _Utils_eq(c.zone, $author$project$Chain$HandSizeZ) ? _List_Nil : c.names;
				},
				_Utils_ap(
					A2(
						$elm$core$List$concatMap,
						function ($) {
							return $.when;
						},
						input.events),
					input.goals)),
			_Utils_ap(
				A2(
					$elm$core$List$concatMap,
					function ($) {
						return $.consumes;
					},
					input.events),
				_Utils_ap(
					A2(
						$elm$core$List$concatMap,
						function (e) {
							return A2($elm$core$List$concatMap, names, e.actions);
						},
						input.events),
					A2(
						$elm$core$List$concatMap,
						groupNames,
						_List_fromArray(
							[input.topRegion, input.bottomRegion]))))));
	var prizedTracked = A2(
		$elm$core$Dict$filter,
		F2(
			function (k, _v33) {
				return A2($elm$core$List$member, k, tracked);
			}),
		input.prized);
	var prizedOther = $elm$core$List$sum(
		$elm$core$Dict$values(input.prized)) - $elm$core$List$sum(
		$elm$core$Dict$values(prizedTracked));
	var sureTracked = A2(
		$elm$core$Dict$filter,
		F2(
			function (k, _v32) {
				return A2($elm$core$List$member, k, tracked);
			}),
		input.sure);
	var groupKnown = $elm$core$List$length(input.topRegion.has) + $elm$core$List$length(input.bottomRegion.has);
	var groupCounts = A3(
		$elm$core$List$foldl,
		F2(
			function (_v31, acc) {
				var k = _v31.a;
				return A3($author$project$Chain$bump, k, 1, acc);
			}),
		$elm$core$Dict$empty,
		_Utils_ap(input.topRegion.has, input.bottomRegion.has));
	var env = {
		board0: input.board,
		labels: input.labels,
		pool: ((input.pool - sureTotal) - $elm$core$List$length(placedNames)) - groupKnown,
		prizes: input.prizes,
		tracked: tracked,
		unseen: A2(
			$elm$core$Dict$map,
			F2(
				function (k, c) {
					return A2(
						$elm$core$Basics$max,
						0,
						((c - A2($author$project$Chain$get, k, input.sure)) - A2($author$project$Chain$get, k, placedCounts)) - A2($author$project$Chain$get, k, groupCounts));
				}),
			input.unseen)
	};
	var valueAtEnd = function (s) {
		return A2(
			$elm$core$Maybe$withDefault,
			0,
			A2(
				$elm$core$Maybe$map,
				function (g) {
					return A3($author$project$Chain$goalIn, env, g, s).a;
				},
				objective));
	};
	var build = F4(
		function (events, layer, layers, transitions) {
			build:
			while (true) {
				if (!events.b) {
					return _Utils_Tuple2(
						$elm$core$List$reverse(
							A2($elm$core$List$cons, layer, layers)),
						$elm$core$List$reverse(transitions));
				} else {
					var event = events.a;
					var rest = events.b;
					var perState = A2(
						$elm$core$List$map,
						function (_v1) {
							var key = _v1.a;
							var s = _v1.b;
							if (A3($author$project$Chain$canFire, env, event, s)) {
								var outcomes = A3($author$project$Chain$fireOutcomes, env, event, s);
								return {
									fired: A2($elm$core$List$map, $elm$core$Tuple$first, outcomes),
									key: key,
									s: s,
									t: {
										canFire: true,
										eager: event.once,
										optional: event.optional,
										outcomes: A2(
											$elm$core$List$map,
											function (_v2) {
												var s2 = _v2.a;
												var p = _v2.b;
												return _Utils_Tuple2(
													A2($author$project$Chain$stateKey, tracked, s2),
													p);
											},
											outcomes)
									}
								};
							} else {
								return {
									fired: _List_Nil,
									key: key,
									s: s,
									t: {canFire: false, eager: false, optional: false, outcomes: _List_Nil}
								};
							}
						},
						$elm$core$Dict$toList(layer));
					var nextLayer = A3(
						$elm$core$List$foldl,
						F2(
							function (e, acc) {
								var kept = ((!e.t.canFire) || e.t.optional) ? A3($elm$core$Dict$insert, e.key, e.s, acc) : acc;
								return A3(
									$elm$core$List$foldl,
									F2(
										function (s2, inner) {
											return A3(
												$elm$core$Dict$insert,
												A2($author$project$Chain$stateKey, tracked, s2),
												s2,
												inner);
										}),
									kept,
									e.fired);
							}),
						$elm$core$Dict$empty,
						perState);
					var $temp$events = rest,
						$temp$layer = nextLayer,
						$temp$layers = A2($elm$core$List$cons, layer, layers),
						$temp$transitions = A2(
						$elm$core$List$cons,
						$elm$core$Dict$fromList(
							A2(
								$elm$core$List$map,
								function (e) {
									return _Utils_Tuple2(e.key, e.t);
								},
								perState)),
						transitions);
					events = $temp$events;
					layer = $temp$layer;
					layers = $temp$layers;
					transitions = $temp$transitions;
					continue build;
				}
			}
		});
	var bottomRegionBlocks = A2(
		regionBlock,
		$elm$core$List$length(input.bottom),
		input.bottomRegion);
	var impossibleRegion = A2(
		$elm$core$List$any,
		function (b) {
			var size = $author$project$Chain$blockSize(b);
			return $elm$core$List$sum(
				A2(
					$elm$core$List$map,
					function (_v30) {
						var w = _v30.c;
						return w;
					},
					A3(
						$author$project$Chain$placements,
						b,
						size,
						A3($author$project$Chain$regionZones, b, size, 0)))) <= 0;
		},
		_Utils_ap(topRegionBlocks, bottomRegionBlocks));
	var blockOf = function (k) {
		return A2($elm$core$List$member, k, tracked) ? {
			counts: A2($elm$core$Dict$singleton, k, 1),
			forbids: _List_Nil,
			hidden: 0,
			obls: _List_Nil,
			other: 0
		} : {counts: $elm$core$Dict$empty, forbids: _List_Nil, hidden: 0, obls: _List_Nil, other: 1};
	};
	var start = {
		board: input.board,
		bottom: _Utils_ap(
			bottomRegionBlocks,
			A2($elm$core$List$map, blockOf, input.bottom)),
		discard: input.discard,
		gone: $elm$core$Dict$empty,
		goneTotal: 0,
		hand: input.hand,
		handSize: input.handSize,
		prized: {counts: prizedTracked, forbids: _List_Nil, hidden: 0, obls: _List_Nil, other: prizedOther},
		prizesTaken: 0,
		revealed: $elm$core$Dict$empty,
		revealedOther: 0,
		sure: {
			counts: sureTracked,
			forbids: _List_Nil,
			hidden: 0,
			obls: _List_Nil,
			other: sureTotal - $elm$core$List$sum(
				$elm$core$Dict$values(sureTracked))
		},
		top: _Utils_ap(
			A2($elm$core$List$map, blockOf, input.top),
			topRegionBlocks),
		used: $elm$core$Dict$empty
	};
	var startKey = A2($author$project$Chain$stateKey, tracked, start);
	if (input.pool <= 0) {
		return $elm$core$Result$Err('The pool of unseen cards is empty.');
	} else {
		if (impossibleRegion) {
			return $elm$core$Result$Err('The facts about the top or the bottom of the deck cannot all hold (more copies than places, or a card both required and forbidden in the same place).');
		} else {
			if ($elm$core$List$length(tracked) > 6) {
				return $elm$core$Result$Err('The chain mentions more than 6 different cards (names): split the question.');
			} else {
				if (A2(
					$elm$core$List$any,
					function (c) {
						return $author$project$Chain$isDeckZone(c.zone);
					},
					A2(
						$elm$core$List$concatMap,
						function ($) {
							return $.when;
						},
						input.events))) {
					return $elm$core$Result$Err('Conditions on the top or bottom of the deck are for goals only.');
				} else {
					var optionalEvents = A2(
						$elm$core$List$map,
						function ($) {
							return $.optional;
						},
						input.events);
					var _v3 = A4(
						build,
						input.events,
						A2($elm$core$Dict$singleton, startKey, start),
						_List_Nil,
						_List_Nil);
					var layers = _v3.a;
					var transitions = _v3.b;
					var lastLayer = A2(
						$elm$core$Maybe$withDefault,
						$elm$core$Dict$empty,
						$elm$core$List$head(
							$elm$core$List$reverse(layers)));
					var _v4 = A3(
						$elm$core$List$foldr,
						F2(
							function (trans, _v5) {
								var below = _v5.a;
								var chosen = _v5.b;
								var here = A2(
									$elm$core$Dict$map,
									F2(
										function (key, t) {
											var skip = A2(
												$elm$core$Maybe$withDefault,
												0,
												A2($elm$core$Dict$get, key, below));
											var fire = $elm$core$List$sum(
												A2(
													$elm$core$List$map,
													function (_v7) {
														var k = _v7.a;
														var p = _v7.b;
														return p * A2(
															$elm$core$Maybe$withDefault,
															0,
															A2($elm$core$Dict$get, k, below));
													},
													t.outcomes));
											return (!t.canFire) ? {can: false, fire: false, ifPlayed: skip, ifSkipped: skip, value: skip} : (t.optional ? {
												can: true,
												fire: (_Utils_cmp(fire, skip + 1.0e-12) > 0) || (t.eager && (_Utils_cmp(fire, skip - 1.0e-12) > -1)),
												ifPlayed: fire,
												ifSkipped: skip,
												value: A2($elm$core$Basics$max, fire, skip)
											} : {can: true, fire: true, ifPlayed: fire, ifSkipped: skip, value: fire});
										}),
									trans);
								return _Utils_Tuple2(
									A2(
										$elm$core$Dict$map,
										F2(
											function (_v6, d) {
												return d.value;
											}),
										here),
									A2($elm$core$List$cons, here, chosen));
							}),
						_Utils_Tuple2(
							A2(
								$elm$core$Dict$map,
								F2(
									function (_v8, s) {
										return valueAtEnd(s);
									}),
								lastLayer),
							_List_Nil),
						transitions);
					var policy = _v4.b;
					var optionsAt = F2(
						function (layerIndex, key) {
							var go = F2(
								function (j, acc) {
									go:
									while (true) {
										var _v28 = _Utils_Tuple2(
											$elm$core$List$head(
												A2($elm$core$List$drop, j, input.events)),
											$elm$core$List$head(
												A2($elm$core$List$drop, j, policy)));
										if ((_v28.a.$ === 'Just') && (_v28.b.$ === 'Just')) {
											var event = _v28.a.a;
											var layer = _v28.b.a;
											var here = A2($elm$core$Dict$get, key, layer);
											var acc2 = function () {
												if (here.$ === 'Just') {
													var d = here.a;
													return (d.can && event.optional) ? _Utils_ap(
														acc,
														_List_fromArray(
															[
																_Utils_Tuple2(event.label, d.ifPlayed)
															])) : acc;
												} else {
													return acc;
												}
											}();
											if (event.optional) {
												var $temp$j = j + 1,
													$temp$acc = acc2;
												j = $temp$j;
												acc = $temp$acc;
												continue go;
											} else {
												return acc2;
											}
										} else {
											return acc;
										}
									}
								});
							return A2(go, layerIndex, _List_Nil);
						});
					var situationsOf = F2(
						function (layerIndex, rows) {
							var layerStates = A2(
								$elm$core$Maybe$withDefault,
								$elm$core$Dict$empty,
								$elm$core$List$head(
									A2($elm$core$List$drop, layerIndex, layers)));
							return A2(
								$elm$core$List$take,
								5000,
								A2(
									$elm$core$List$sortBy,
									function (x) {
										return -x.probability;
									},
									A3(
										$elm$core$List$foldl,
										F2(
											function (sit, acc) {
												var _v26 = A2(
													$elm$core$List$partition,
													function (x) {
														return _Utils_eq(x.text, sit.text);
													},
													acc);
												if (_v26.a.b) {
													var _v27 = _v26.a;
													var found = _v27.a;
													var others = _v26.b;
													return _Utils_ap(
														others,
														_List_fromArray(
															[
																_Utils_update(
																found,
																{probability: found.probability + sit.probability})
															]));
												} else {
													return _Utils_ap(
														acc,
														_List_fromArray(
															[sit]));
												}
											}),
										_List_Nil,
										A2(
											$elm$core$List$filterMap,
											function (_v25) {
												var key = _v25.a;
												var m = _v25.b;
												var c = _v25.c;
												return A2(
													$elm$core$Maybe$map,
													function (s) {
														return {
															ifPlayed: c.ifPlayed,
															ifSkipped: c.ifSkipped,
															options: A2(optionsAt, layerIndex, key),
															play: c.fire,
															probability: m,
															text: A2($author$project$Chain$describe, env, s)
														};
													},
													A2($elm$core$Dict$get, key, layerStates));
											},
											rows))));
						});
					var _v9 = A3(
						$elm$core$List$foldl,
						F2(
							function (_v10, _v11) {
								var trans = _v10.a;
								var choice = _v10.b;
								var mass = _v11.a;
								var firedSoFar = _v11.b;
								var rows = _v11.c;
								var moved = A3(
									$elm$core$List$foldl,
									F2(
										function (_v13, _v14) {
											var key = _v13.a;
											var m = _v13.b;
											var next = _v14.a;
											var firedMass = _v14.b;
											var seen = _v14.c;
											var _v15 = _Utils_Tuple2(
												A2($elm$core$Dict$get, key, trans),
												A2($elm$core$Dict$get, key, choice));
											if ((_v15.a.$ === 'Just') && (_v15.b.$ === 'Just')) {
												var t = _v15.a.a;
												var c = _v15.b.a;
												return (t.canFire && c.fire) ? _Utils_Tuple3(
													A3(
														$elm$core$List$foldl,
														F2(
															function (_v16, acc) {
																var k2 = _v16.a;
																var p = _v16.b;
																return A3(
																	$elm$core$Dict$insert,
																	k2,
																	A2(
																		$elm$core$Maybe$withDefault,
																		0,
																		A2($elm$core$Dict$get, k2, acc)) + (m * p),
																	acc);
															}),
														next,
														t.outcomes),
													firedMass + m,
													t.optional ? A2(
														$elm$core$List$cons,
														_Utils_Tuple3(key, m, c),
														seen) : seen) : _Utils_Tuple3(
													A3(
														$elm$core$Dict$insert,
														key,
														A2(
															$elm$core$Maybe$withDefault,
															0,
															A2($elm$core$Dict$get, key, next)) + m,
														next),
													firedMass,
													(t.canFire && t.optional) ? A2(
														$elm$core$List$cons,
														_Utils_Tuple3(key, m, c),
														seen) : seen);
											} else {
												return _Utils_Tuple3(
													A3(
														$elm$core$Dict$insert,
														key,
														A2(
															$elm$core$Maybe$withDefault,
															0,
															A2($elm$core$Dict$get, key, next)) + m,
														next),
													firedMass,
													seen);
											}
										}),
									_Utils_Tuple3($elm$core$Dict$empty, 0, _List_Nil),
									$elm$core$Dict$toList(mass));
								var next = moved.a;
								var firedMass = moved.b;
								var seen = moved.c;
								return _Utils_Tuple3(
									next,
									_Utils_ap(
										firedSoFar,
										_List_fromArray(
											[firedMass])),
									_Utils_ap(
										rows,
										_List_fromArray(
											[seen])));
							}),
						_Utils_Tuple3(
							A2($elm$core$Dict$singleton, startKey, 1),
							_List_Nil,
							_List_Nil),
						A3($elm$core$List$map2, $elm$core$Tuple$pair, transitions, policy));
					var endMass = _v9.a;
					var firedMasses = _v9.b;
					var decisionRows = _v9.c;
					var decisions = A2(
						$elm$core$List$indexedMap,
						F2(
							function (_v24, d) {
								return d;
							}),
						A2(
							$elm$core$List$filter,
							function (d) {
								return !$elm$core$List$isEmpty(d.situations);
							},
							A2(
								$elm$core$List$indexedMap,
								F2(
									function (i, _v23) {
										var event = _v23.a;
										var rows = _v23.b;
										return {
											event: i + 1,
											label: event.label,
											situations: A2(situationsOf, i, rows)
										};
									}),
								A3($elm$core$List$map2, $elm$core$Tuple$pair, input.events, decisionRows))));
					var finalStates = A2(
						$elm$core$List$filterMap,
						function (_v22) {
							var key = _v22.a;
							var m = _v22.b;
							return A2(
								$elm$core$Maybe$map,
								function (s) {
									return _Utils_Tuple2(s, m);
								},
								A2($elm$core$Dict$get, key, lastLayer));
						},
						$elm$core$Dict$toList(endMass));
					var over = function (g) {
						return A2(
							$elm$core$List$map,
							function (_v21) {
								var s = _v21.a;
								var m = _v21.b;
								return _Utils_Tuple2(
									m,
									A3($author$project$Chain$goalIn, env, g, s));
							},
							finalStates);
					};
					return $elm$core$Result$Ok(
						{
							decisions: A2(
								$elm$core$List$filter,
								function (d) {
									return A2(
										$elm$core$List$member,
										true,
										A2(
											$elm$core$List$take,
											1,
											A2($elm$core$List$drop, d.event - 1, optionalEvents)));
								},
								decisions),
							expected: A2(
								$elm$core$List$map,
								function (g) {
									return $elm$core$List$sum(
										A2(
											$elm$core$List$map,
											function (_v17) {
												var m = _v17.a;
												var _v18 = _v17.b;
												var exp = _v18.b;
												return m * exp;
											},
											over(g)));
								},
								input.goals),
							fired: firedMasses,
							goals: A2(
								$elm$core$List$map,
								function (g) {
									return $elm$core$List$sum(
										A2(
											$elm$core$List$map,
											function (_v19) {
												var m = _v19.a;
												var _v20 = _v19.b;
												var prob = _v20.a;
												return m * prob;
											},
											over(g)));
								},
								input.goals),
							states: $elm$core$Dict$size(lastLayer)
						});
				}
			}
		}
	}
};
var $elm$core$List$singleton = function (value) {
	return _List_fromArray(
		[value]);
};
var $author$project$Odds$chainOdds = function (input) {
	var topRegion = A2($author$project$Odds$regionOf, input.facts.inTop, input.facts.notInTop);
	var p00 = $author$project$Odds$poolOf(input);
	var namedInActions = function (e) {
		return _Utils_ap(
			A2(
				$elm$core$List$map,
				function ($) {
					return $.card;
				},
				A2(
					$elm$core$List$map,
					function (x) {
						return {card: x.card};
					},
					_Utils_ap(
						e.search,
						_Utils_ap(
							e.discards,
							_Utils_ap(
								e.moves,
								A2(
									$elm$core$Maybe$withDefault,
									_List_Nil,
									A2(
										$elm$core$Maybe$map,
										function ($) {
											return $.take;
										},
										e.look))))))),
			A2(
				$elm$core$List$map,
				function ($) {
					return $.card;
				},
				A2(
					$elm$core$List$map,
					function (a) {
						return {card: a.card};
					},
					A2(
						$elm$core$List$filter,
						function (a) {
							return a.card !== '';
						},
						e.actions))));
	};
	var listed = p00.unseen;
	var labels = A3(
		$elm$core$List$foldl,
		F2(
			function (name, acc) {
				return A2(
					$elm$core$Dict$member,
					$author$project$Odds$nameKey(name),
					acc) ? acc : A3(
					$elm$core$Dict$insert,
					$author$project$Odds$nameKey(name),
					name,
					acc);
			}),
		$elm$core$Dict$empty,
		A2(
			$elm$core$List$filter,
			function (name) {
				return name !== '';
			},
			A2(
				$elm$core$List$map,
				$elm$core$String$trim,
				A2(
					$elm$core$List$concatMap,
					$elm$core$String$split('|'),
					_Utils_ap(
						A2(
							$elm$core$List$map,
							function ($) {
								return $.card;
							},
							input.goals),
						A2(
							$elm$core$List$concatMap,
							function (e) {
								return _Utils_ap(
									A2(
										$elm$core$List$map,
										function ($) {
											return $.card;
										},
										e.when),
									_Utils_ap(
										namedInActions(e),
										A2(
											$elm$core$Maybe$withDefault,
											_List_Nil,
											A2($elm$core$Maybe$map, $elm$core$List$singleton, e.consumes))));
							},
							input.events))))));
	var hiddenMoveAt = $elm$core$List$head(
		A2(
			$elm$core$List$map,
			$elm$core$Tuple$first,
			A2(
				$elm$core$List$filter,
				function (_v7) {
					var e = _v7.b;
					return A2(
						$elm$core$List$any,
						function (x) {
							return ($elm$core$String$toLower(x.kind) === 'prize') || ($elm$core$String$toLower(x.to) === 'prize');
						},
						e.actions);
				},
				A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, input.events))));
	var peeking = function () {
		if (hiddenMoveAt.$ === 'Just') {
			var i = hiddenMoveAt.a;
			return A2(
				$elm$core$List$any,
				function ($) {
					return $.optional;
				},
				A2($elm$core$List$drop, i + 1, input.events));
		} else {
			return false;
		}
	}();
	var goals = A2(
		$elm$core$List$map,
		function (n) {
			return {
				atLeast: n.atLeast,
				atMost: n.atMost,
				depth: n.depth,
				names: $author$project$Odds$keysOf(n.card),
				zone: $author$project$Odds$zoneOf(
					(n.zone === '') ? 'total' : n.zone)
			};
		},
		input.goals);
	var factCounts = function (list) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (f, acc) {
					return A3(
						$elm$core$Dict$insert,
						$author$project$Odds$nameKey(f.card),
						f.count + A2(
							$elm$core$Maybe$withDefault,
							0,
							A2(
								$elm$core$Dict$get,
								$author$project$Odds$nameKey(f.card),
								acc)),
						acc);
				}),
			$elm$core$Dict$empty,
			list);
	};
	var prizedWanted = factCounts(input.facts.prized);
	var sureWanted = factCounts(
		_Utils_ap(
			input.facts.inDeck,
			A2(
				$elm$core$List$map,
				function (name) {
					return {card: name, count: 1000};
				},
				input.facts.notPrized)));
	var expanded = A2(
		$elm$core$List$concatMap,
		function (e) {
			return A2(
				$elm$core$List$repeat,
				A2($elm$core$Basics$max, 1, e.repeat),
				$author$project$Odds$compileEvent(e));
		},
		input.events);
	var decklistGiven = $elm$core$String$trim(input.decklist) !== '';
	var bottomRegion = A2($author$project$Odds$regionOf, input.facts.inBottom, input.facts.notInBottom);
	var placedCopies = A3(
		$elm$core$List$foldl,
		F2(
			function (k, acc) {
				return A3(
					$elm$core$Dict$insert,
					k,
					1 + A2(
						$elm$core$Maybe$withDefault,
						0,
						A2($elm$core$Dict$get, k, acc)),
					acc);
			}),
		$elm$core$Dict$empty,
		_Utils_ap(
			A2(
				$elm$core$List$map,
				$author$project$Odds$nameKey,
				_Utils_ap(input.facts.top, input.facts.bottom)),
			A2(
				$elm$core$List$map,
				$elm$core$Tuple$first,
				_Utils_ap(topRegion.has, bottomRegion.has))));
	var needed = A3(
		$elm$core$List$foldl,
		F2(
			function (_v5, acc) {
				var k = _v5.a;
				var c = _v5.b;
				return A3(
					$elm$core$Dict$insert,
					k,
					c + A2(
						$elm$core$Maybe$withDefault,
						0,
						A2($elm$core$Dict$get, k, placedCopies)),
					acc);
			}),
		placedCopies,
		$elm$core$Dict$toList(
			factCounts(
				_Utils_ap(input.facts.prized, input.facts.inDeck))));
	var withNeeded = A3(
		$elm$core$Dict$foldl,
		F3(
			function (k, c, acc) {
				return A3(
					$elm$core$Dict$insert,
					k,
					A2(
						$elm$core$Basics$max,
						c,
						A2(
							$elm$core$Maybe$withDefault,
							0,
							A2($elm$core$Dict$get, k, acc))),
					acc);
			}),
		listed,
		needed);
	var withCopies = A3(
		$elm$core$List$foldl,
		F2(
			function (f, acc) {
				return A3(
					$elm$core$Dict$insert,
					$author$project$Odds$nameKey(f.card),
					A2($elm$core$Basics$max, 0, f.count),
					acc);
			}),
		withNeeded,
		input.facts.copies);
	var awayKeys = A2($elm$core$List$map, $author$project$Odds$nameKey, input.facts.notInDeck);
	var unseenAll = A2(
		$elm$core$Dict$map,
		F2(
			function (k, c) {
				return A2($elm$core$List$member, k, awayKeys) ? 0 : c;
			}),
		withCopies);
	var p0 = _Utils_update(
		p00,
		{unseen: unseenAll});
	var prizedCounts = A2(
		$elm$core$Dict$map,
		F2(
			function (k, c) {
				return A2(
					$elm$core$Basics$min,
					c,
					A2(
						$elm$core$Maybe$withDefault,
						0,
						A2($elm$core$Dict$get, k, p0.unseen)));
			}),
		prizedWanted);
	var factWarnings0 = _Utils_ap(
		(!_Utils_eq(
			$elm$core$Dict$toList(prizedWanted),
			$elm$core$Dict$toList(prizedCounts))) ? _List_fromArray(
			['Some cards said to be prized are not left in the unseen cards: counted as many as are left.']) : _List_Nil,
		(decklistGiven && A3(
			$elm$core$Dict$foldl,
			F3(
				function (k, c, bad) {
					return bad || (_Utils_cmp(
						c,
						A2(
							$elm$core$Maybe$withDefault,
							0,
							A2($elm$core$Dict$get, k, listed))) > 0);
				}),
			false,
			needed)) ? _List_fromArray(
			['The facts need more copies of some card than the decklist leaves after what was seen: the facts were believed.']) : _List_Nil);
	var factWarnings = _Utils_ap(
		factWarnings0,
		peeking ? _List_fromArray(
			['A choice (optional event) comes after cards moved to or from the Prize zone. Those cards are face down, but the chain knows what they are, so the best choice found may be slightly better than a player could really make (it can peek).']) : _List_Nil);
	var prizedTotal = $elm$core$List$sum(
		$elm$core$Dict$values(prizedCounts));
	var unknownPrizes = function () {
		var _v4 = input.facts.prizes;
		if (_v4.$ === 'Just') {
			var n = _v4.a;
			return A2($elm$core$Basics$max, 0, n);
		} else {
			return A2($elm$core$Basics$max, 0, p0.prizes - prizedTotal);
		}
	}();
	var p = _Utils_update(
		p0,
		{
			pool: (p0.deckCount + unknownPrizes) + p0.hiddenHand,
			prizes: unknownPrizes,
			unseen: A2(
				$elm$core$Dict$map,
				F2(
					function (k, c) {
						return c - A2(
							$elm$core$Maybe$withDefault,
							0,
							A2($elm$core$Dict$get, k, prizedCounts));
					}),
				p0.unseen)
		});
	var boardCounts = $author$project$Odds$countsOf(
		A2(
			$elm$core$List$concatMap,
			function (_v3) {
				var pk = _v3.b;
				return A2(
					$elm$core$List$map,
					function ($) {
						return $.name;
					},
					A2(
						$elm$core$List$cons,
						pk.card,
						_Utils_ap(pk.evolvedFrom, pk.attached)));
			},
			$author$project$Position$listPokemon(p.side)));
	var handCounts = input.includeHand ? $author$project$Odds$countsOf(
		A2(
			$elm$core$List$map,
			function ($) {
				return $.name;
			},
			p.side.hand.known)) : $elm$core$Dict$empty;
	var presentKeys = A2(
		$elm$core$List$map,
		function (c) {
			return $author$project$Odds$nameKey(c.name);
		},
		_Utils_ap(
			p.side.hand.known,
			_Utils_ap(
				p.side.discard,
				A2(
					$elm$core$List$concatMap,
					function (_v2) {
						var pk = _v2.b;
						return A2(
							$elm$core$List$cons,
							pk.card,
							_Utils_ap(pk.evolvedFrom, pk.attached));
					},
					$author$project$Position$listPokemon(p.side)))));
	var room = function (k) {
		return A2(
			$elm$core$Basics$max,
			0,
			A2(
				$elm$core$Maybe$withDefault,
				0,
				A2($elm$core$Dict$get, k, p.unseen)) - A2(
				$elm$core$Maybe$withDefault,
				0,
				A2($elm$core$Dict$get, k, placedCopies)));
	};
	var sureCounts = A2(
		$elm$core$Dict$map,
		F2(
			function (k, c) {
				return A2(
					$elm$core$Basics$min,
					c,
					room(k));
			}),
		sureWanted);
	var unknown = A2(
		$elm$core$List$filter,
		function (name) {
			return (name !== '') && ((!A2(
				$elm$core$List$member,
				$author$project$Odds$nameKey(name),
				presentKeys)) && (decklistGiven ? (!A2(
				$elm$core$List$any,
				function (c) {
					return _Utils_eq(
						$author$project$Odds$nameKey(c.name),
						$author$project$Odds$nameKey(name));
				},
				p.deck.cards)) : (!A2(
				$elm$core$Dict$member,
				$author$project$Odds$nameKey(name),
				unseenAll))));
		},
		A2(
			$elm$core$List$map,
			$elm$core$String$trim,
			A2(
				$elm$core$List$concatMap,
				$elm$core$String$split('|'),
				_Utils_ap(
					A2(
						$elm$core$List$map,
						function ($) {
							return $.card;
						},
						input.goals),
					A2(
						$elm$core$List$concatMap,
						function (e) {
							return _Utils_ap(
								A2(
									$elm$core$List$map,
									function ($) {
										return $.card;
									},
									e.when),
								_Utils_ap(
									namedInActions(e),
									A2(
										$elm$core$Maybe$withDefault,
										_List_Nil,
										A2($elm$core$Maybe$map, $elm$core$List$singleton, e.consumes))));
						},
						input.events)))));
	return (decklistGiven && $elm$core$List$isEmpty(p.deck.cards)) ? $elm$core$Result$Err('The decklist has no card lines (expected lines like `4 Boss\'s Orders`).') : ($elm$core$List$isEmpty(input.events) ? $elm$core$Result$Err('The chain has no events.') : A2(
		$elm$core$Result$andThen,
		function (_v0) {
			return A2(
				$elm$core$Result$map,
				function (r) {
					return {
						fields: _Utils_ap(
							_List_fromArray(
								[
									_Utils_Tuple2(
									'player',
									$elm$json$Json$Encode$string(p.side.player)),
									_Utils_Tuple2(
									'pool',
									$elm$json$Json$Encode$object(
										_List_fromArray(
											[
												_Utils_Tuple2(
												'size',
												$elm$json$Json$Encode$int(p.pool)),
												_Utils_Tuple2(
												'deck',
												$elm$json$Json$Encode$int(p.deckCount)),
												_Utils_Tuple2(
												'prizes',
												$elm$json$Json$Encode$int(p.prizes)),
												_Utils_Tuple2(
												'knownPrized',
												$elm$json$Json$Encode$int(prizedTotal)),
												_Utils_Tuple2(
												'knownInDeck',
												$elm$json$Json$Encode$int(
													$elm$core$List$sum(
														$elm$core$Dict$values(sureCounts)))),
												_Utils_Tuple2(
												'hiddenHand',
												$elm$json$Json$Encode$int(p.hiddenHand))
											]))),
									_Utils_Tuple2(
									'events',
									A2(
										$elm$json$Json$Encode$list,
										$elm$core$Basics$identity,
										A4(
											$elm$core$List$map3,
											F3(
												function (i, e, f) {
													return $elm$json$Json$Encode$object(
														_List_fromArray(
															[
																_Utils_Tuple2(
																'n',
																$elm$json$Json$Encode$int(i)),
																_Utils_Tuple2(
																'label',
																$elm$json$Json$Encode$string(e.label)),
																_Utils_Tuple2(
																'probabilityItHappens',
																$elm$json$Json$Encode$float(
																	$author$project$Odds$round4(f)))
															]));
												}),
											A2(
												$elm$core$List$range,
												1,
												$elm$core$List$length(expanded)),
											expanded,
											r.fired))),
									_Utils_Tuple2(
									'goals',
									A2(
										$elm$json$Json$Encode$list,
										$elm$core$Basics$identity,
										A4(
											$elm$core$List$map3,
											F3(
												function (g, prob, exp) {
													return $elm$json$Json$Encode$object(
														_List_fromArray(
															[
																_Utils_Tuple2(
																'card',
																$elm$json$Json$Encode$string(g.card)),
																_Utils_Tuple2(
																'atLeast',
																$elm$json$Json$Encode$int(g.atLeast)),
																_Utils_Tuple2(
																'zone',
																$elm$json$Json$Encode$string(
																	(g.zone === '') ? 'total' : g.zone)),
																_Utils_Tuple2(
																'probability',
																$elm$json$Json$Encode$float(
																	$author$project$Odds$round4(prob))),
																_Utils_Tuple2(
																'expectedCopies',
																$elm$json$Json$Encode$float(
																	$author$project$Odds$round4(exp)))
															]));
												}),
											input.goals,
											r.goals,
											r.expected))),
									_Utils_Tuple2(
									'method',
									$elm$json$Json$Encode$string('Exact: every way the cards can fall is followed, over the cards named in the chain. The deck is a stack: the unseen cards in random order (deck + prizes + hidden hand), except the blocks the chain put on its top or bottom, which later draws reach in order; a shuffle forgets them. An event happens only when its conditions hold; an optional event is played when that gives the first goal the better chance, given what the player knows at that point. Cards matched by name.'))
								]),
							_Utils_ap(
								$elm$core$List$isEmpty(r.decisions) ? _List_Nil : _List_fromArray(
									[
										_Utils_Tuple2(
										'decisions',
										A2(
											$elm$json$Json$Encode$list,
											function (d) {
												return $elm$json$Json$Encode$object(
													_List_fromArray(
														[
															_Utils_Tuple2(
															'event',
															$elm$json$Json$Encode$int(d.event)),
															_Utils_Tuple2(
															'label',
															$elm$json$Json$Encode$string(d.label)),
															_Utils_Tuple2(
															'situations',
															A2(
																$elm$json$Json$Encode$list,
																function (x) {
																	return $elm$json$Json$Encode$object(
																		_List_fromArray(
																			[
																				_Utils_Tuple2(
																				'situation',
																				$elm$json$Json$Encode$string(x.text)),
																				_Utils_Tuple2(
																				'probability',
																				$elm$json$Json$Encode$float(
																					$author$project$Odds$round4(x.probability))),
																				_Utils_Tuple2(
																				'bestToPlay',
																				$elm$json$Json$Encode$bool(x.play)),
																				_Utils_Tuple2(
																				'chanceIfPlayed',
																				$elm$json$Json$Encode$float(
																					$author$project$Odds$round4(x.ifPlayed))),
																				_Utils_Tuple2(
																				'chanceIfSkipped',
																				$elm$json$Json$Encode$float(
																					$author$project$Odds$round4(x.ifSkipped))),
																				_Utils_Tuple2(
																				'options',
																				A2(
																					$elm$json$Json$Encode$list,
																					function (_v1) {
																						var label = _v1.a;
																						var chance = _v1.b;
																						return $elm$json$Json$Encode$object(
																							_List_fromArray(
																								[
																									_Utils_Tuple2(
																									'action',
																									$elm$json$Json$Encode$string(label)),
																									_Utils_Tuple2(
																									'chance',
																									$elm$json$Json$Encode$float(
																										$author$project$Odds$round4(chance)))
																								]));
																					},
																					x.options))
																			]));
																},
																d.situations))
														]));
											},
											r.decisions))
									]),
								($elm$core$List$isEmpty(
									_Utils_ap(p.warnings, factWarnings)) && $elm$core$List$isEmpty(unknown)) ? _List_Nil : _List_fromArray(
									[
										_Utils_Tuple2(
										'warnings',
										A2(
											$elm$json$Json$Encode$list,
											$elm$json$Json$Encode$string,
											_Utils_ap(
												p.warnings,
												_Utils_ap(
													factWarnings,
													$elm$core$List$isEmpty(unknown) ? _List_Nil : _List_fromArray(
														[
															(decklistGiven ? 'Not in the decklist (0 copies assumed): ' : 'No copy of these is anywhere in the situation (0 copies assumed), so searches for them find nothing and events or goals that need them never happen: ') + (A2(
															$elm$core$String$join,
															', ',
															A3(
																$elm$core$List$foldl,
																F2(
																	function (n, acc) {
																		return A2(
																			$elm$core$List$member,
																			$author$project$Odds$nameKey(n),
																			A2($elm$core$List$map, $author$project$Odds$nameKey, acc)) ? acc : _Utils_ap(
																			acc,
																			_List_fromArray(
																				[n]));
																	}),
																_List_Nil,
																unknown)) + '. If a copy exists (in the deck or the Prize cards), say so with `copies`, `in_deck`, `prized` or a decklist and run it again; do not drop the tool or simulate by hand.')
														])))))
									]))),
						objective: A2(
							$elm$core$Maybe$withDefault,
							0,
							$elm$core$List$head(r.goals))
					};
				},
				$author$project$Chain$run(
					{
						board: boardCounts,
						bottom: A2($elm$core$List$map, $author$project$Odds$nameKey, input.facts.bottom),
						bottomRegion: bottomRegion,
						discard: $author$project$Odds$countsOf(
							A2(
								$elm$core$List$map,
								function ($) {
									return $.name;
								},
								p.side.discard)),
						events: expanded,
						goals: goals,
						hand: handCounts,
						handSize: $elm$core$List$length(p.side.hand.known) + p.side.hand.unknown,
						labels: labels,
						pool: p.pool,
						prized: prizedCounts,
						prizes: p.prizes,
						sure: sureCounts,
						top: A2($elm$core$List$map, $author$project$Odds$nameKey, input.facts.top),
						topRegion: topRegion,
						unseen: p.unseen
					}));
		},
		$elm$core$Result$Ok(
			_Utils_Tuple2(topRegion, bottomRegion))));
};
var $elm$json$Json$Decode$field = _Json_decodeField;
var $elm$json$Json$Decode$int = _Json_decodeInt;
var $elm$json$Json$Decode$list = _Json_decodeList;
var $elm$json$Json$Decode$map3 = _Json_map3;
var $elm$json$Json$Decode$oneOf = _Json_oneOf;
var $elm$json$Json$Decode$decodeValue = _Json_run;
var $elm$core$Result$toMaybe = function (result) {
	if (result.$ === 'Ok') {
		var v = result.a;
		return $elm$core$Maybe$Just(v);
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$StateExport$optionalParam = F3(
	function (req, name, decoder) {
		return $elm$core$Result$toMaybe(
			A2(
				$elm$json$Json$Decode$decodeValue,
				A2($elm$json$Json$Decode$field, name, decoder),
				req.params));
	});
var $elm$core$Result$withDefault = F2(
	function (def, result) {
		if (result.$ === 'Ok') {
			var a = result.a;
			return a;
		} else {
			return def;
		}
	});
var $author$project$StateExport$param = F4(
	function (req, name, decoder, fallback) {
		return A2(
			$elm$core$Result$withDefault,
			fallback,
			A2(
				$elm$json$Json$Decode$decodeValue,
				A2($elm$json$Json$Decode$field, name, decoder),
				req.params));
	});
var $elm$json$Json$Decode$string = _Json_decodeString;
var $author$project$StateExport$factsOf = function (req) {
	var located = A4(
		$elm$json$Json$Decode$map3,
		F3(
			function (card, count, depth) {
				return {card: card, count: count, depth: depth};
			}),
		A2($elm$json$Json$Decode$field, 'card', $elm$json$Json$Decode$string),
		$elm$json$Json$Decode$oneOf(
			_List_fromArray(
				[
					A2($elm$json$Json$Decode$field, 'count', $elm$json$Json$Decode$int),
					$elm$json$Json$Decode$succeed(1)
				])),
		A2($elm$json$Json$Decode$field, 'depth', $elm$json$Json$Decode$int));
	var fetch = A3(
		$elm$json$Json$Decode$map2,
		F2(
			function (card, count) {
				return {card: card, count: count};
			}),
		A2($elm$json$Json$Decode$field, 'card', $elm$json$Json$Decode$string),
		$elm$json$Json$Decode$oneOf(
			_List_fromArray(
				[
					A2($elm$json$Json$Decode$field, 'count', $elm$json$Json$Decode$int),
					$elm$json$Json$Decode$succeed(1)
				])));
	return {
		bottom: A4(
			$author$project$StateExport$param,
			req,
			'knownBottom',
			$elm$json$Json$Decode$list($elm$json$Json$Decode$string),
			_List_Nil),
		copies: A4(
			$author$project$StateExport$param,
			req,
			'copies',
			$elm$json$Json$Decode$list(fetch),
			_List_Nil),
		inBottom: A4(
			$author$project$StateExport$param,
			req,
			'inBottom',
			$elm$json$Json$Decode$list(located),
			_List_Nil),
		inDeck: A4(
			$author$project$StateExport$param,
			req,
			'inDeck',
			$elm$json$Json$Decode$list(fetch),
			_List_Nil),
		inTop: A4(
			$author$project$StateExport$param,
			req,
			'inTop',
			$elm$json$Json$Decode$list(located),
			_List_Nil),
		notInBottom: A4(
			$author$project$StateExport$param,
			req,
			'notInBottom',
			$elm$json$Json$Decode$list(located),
			_List_Nil),
		notInDeck: A4(
			$author$project$StateExport$param,
			req,
			'notInDeck',
			$elm$json$Json$Decode$list($elm$json$Json$Decode$string),
			_List_Nil),
		notInTop: A4(
			$author$project$StateExport$param,
			req,
			'notInTop',
			$elm$json$Json$Decode$list(located),
			_List_Nil),
		notPrized: A4(
			$author$project$StateExport$param,
			req,
			'notPrized',
			$elm$json$Json$Decode$list($elm$json$Json$Decode$string),
			_List_Nil),
		prized: A4(
			$author$project$StateExport$param,
			req,
			'prized',
			$elm$json$Json$Decode$list(fetch),
			_List_Nil),
		prizes: A3($author$project$StateExport$optionalParam, req, 'prizes', $elm$json$Json$Decode$int),
		top: A4(
			$author$project$StateExport$param,
			req,
			'knownTop',
			$elm$json$Json$Decode$list($elm$json$Json$Decode$string),
			_List_Nil)
	};
};
var $elm$core$Result$map2 = F3(
	function (func, ra, rb) {
		if (ra.$ === 'Err') {
			var x = ra.a;
			return $elm$core$Result$Err(x);
		} else {
			var a = ra.a;
			if (rb.$ === 'Err') {
				var x = rb.a;
				return $elm$core$Result$Err(x);
			} else {
				var b = rb.a;
				return $elm$core$Result$Ok(
					A2(func, a, b));
			}
		}
	});
var $elm$json$Json$Decode$map5 = _Json_map5;
var $elm$json$Json$Decode$map = _Json_map1;
var $elm$json$Json$Decode$null = _Json_decodeNull;
var $elm$json$Json$Decode$nullable = function (decoder) {
	return $elm$json$Json$Decode$oneOf(
		_List_fromArray(
			[
				$elm$json$Json$Decode$null($elm$core$Maybe$Nothing),
				A2($elm$json$Json$Decode$map, $elm$core$Maybe$Just, decoder)
			]));
};
var $author$project$StateExport$chain = F2(
	function (scene, req) {
		var or = F3(
			function (name, decoder, fallback) {
				return $elm$json$Json$Decode$oneOf(
					_List_fromArray(
						[
							A2($elm$json$Json$Decode$field, name, decoder),
							$elm$json$Json$Decode$succeed(fallback)
						]));
			});
		var need = A6(
			$elm$json$Json$Decode$map5,
			F5(
				function (card, atLeast, atMost, zone, depth) {
					return {atLeast: atLeast, atMost: atMost, card: card, depth: depth, zone: zone};
				}),
			A3(or, 'card', $elm$json$Json$Decode$string, ''),
			A3(or, 'atLeast', $elm$json$Json$Decode$int, 1),
			A3(
				or,
				'atMost',
				$elm$json$Json$Decode$nullable($elm$json$Json$Decode$int),
				$elm$core$Maybe$Nothing),
			A3(or, 'zone', $elm$json$Json$Decode$string, ''),
			A3(or, 'depth', $elm$json$Json$Decode$int, 1));
		var playerOf = function (moment) {
			return {
				decklist: A4($author$project$StateExport$param, req, 'decklist', $elm$json$Json$Decode$string, ''),
				goals: A4(
					$author$project$StateExport$param,
					req,
					'goals',
					$elm$json$Json$Decode$list(need),
					_List_Nil),
				includeHand: A4($author$project$StateExport$param, req, 'includeHand', $elm$json$Json$Decode$bool, true),
				player: A3($author$project$StateExport$optionalParam, req, 'player', $elm$json$Json$Decode$string),
				position: moment.position
			};
		};
		var fetch = A3(
			$elm$json$Json$Decode$map2,
			F2(
				function (card, count) {
					return {card: card, count: count};
				}),
			A2($elm$json$Json$Decode$field, 'card', $elm$json$Json$Decode$string),
			A3(or, 'count', $elm$json$Json$Decode$int, 1));
		var fetches = function (name) {
			return A3(
				or,
				name,
				$elm$json$Json$Decode$list(fetch),
				_List_Nil);
		};
		var look = A4(
			$elm$json$Json$Decode$map3,
			F3(
				function (count, take, rest) {
					return {count: count, rest: rest, take: take};
				}),
			A2($elm$json$Json$Decode$field, 'count', $elm$json$Json$Decode$int),
			fetches('take'),
			A3(or, 'rest', $elm$json$Json$Decode$string, 'shuffle'));
		var facts = $author$project$StateExport$factsOf(req);
		var action = A6(
			$elm$json$Json$Decode$map5,
			F5(
				function (kind, card, count, from, to) {
					return {card: card, count: count, from: from, kind: kind, to: to};
				}),
			A2($elm$json$Json$Decode$field, 'do', $elm$json$Json$Decode$string),
			A3(or, 'card', $elm$json$Json$Decode$string, ''),
			A3(or, 'count', $elm$json$Json$Decode$int, 1),
			A3(or, 'from', $elm$json$Json$Decode$string, ''),
			A3(or, 'to', $elm$json$Json$Decode$string, ''));
		var event = A2(
			$author$project$StateExport$andMap,
			A3(or, 'once', $elm$json$Json$Decode$bool, false),
			A2(
				$author$project$StateExport$andMap,
				A3(or, 'repeat', $elm$json$Json$Decode$int, 1),
				A2(
					$author$project$StateExport$andMap,
					A3(
						or,
						'consumes',
						$elm$json$Json$Decode$nullable($elm$json$Json$Decode$string),
						$elm$core$Maybe$Nothing),
					A2(
						$author$project$StateExport$andMap,
						A3(
							or,
							'when',
							$elm$json$Json$Decode$list(need),
							_List_Nil),
						A2(
							$author$project$StateExport$andMap,
							A3(or, 'optional', $elm$json$Json$Decode$bool, false),
							A2(
								$author$project$StateExport$andMap,
								A3(
									or,
									'actions',
									$elm$json$Json$Decode$list(action),
									_List_Nil),
								A2(
									$author$project$StateExport$andMap,
									A3(or, 'anyDiscards', $elm$json$Json$Decode$int, 0),
									A2(
										$author$project$StateExport$andMap,
										fetches('moves'),
										A2(
											$author$project$StateExport$andMap,
											fetches('discards'),
											A2(
												$author$project$StateExport$andMap,
												fetches('search'),
												A2(
													$author$project$StateExport$andMap,
													A3(
														or,
														'look',
														$elm$json$Json$Decode$nullable(look),
														$elm$core$Maybe$Nothing),
													A2(
														$author$project$StateExport$andMap,
														A3(or, 'draw', $elm$json$Json$Decode$int, 0),
														A2(
															$author$project$StateExport$andMap,
															A3(or, 'label', $elm$json$Json$Decode$string, ''),
															$elm$json$Json$Decode$succeed(
																function (label) {
																	return function (draw) {
																		return function (look_) {
																			return function (search) {
																				return function (discards) {
																					return function (moves) {
																						return function (anyDiscards) {
																							return function (actions) {
																								return function (optional) {
																									return function (when) {
																										return function (consumes) {
																											return function (repeat) {
																												return function (once) {
																													return {actions: actions, anyDiscards: anyDiscards, consumes: consumes, discards: discards, draw: draw, label: label, look: look_, moves: moves, once: once, optional: optional, repeat: repeat, search: search, when: when};
																												};
																											};
																										};
																									};
																								};
																							};
																						};
																					};
																				};
																			};
																		};
																	};
																}))))))))))))));
		var alternative = A3(
			$elm$json$Json$Decode$map2,
			$elm$core$Tuple$pair,
			A3(or, 'label', $elm$json$Json$Decode$string, ''),
			A2(
				$elm$json$Json$Decode$field,
				'events',
				$elm$json$Json$Decode$list(event)));
		var alternatives = A4(
			$author$project$StateExport$param,
			req,
			'alternatives',
			$elm$json$Json$Decode$list(alternative),
			_List_Nil);
		var chains = $elm$core$List$isEmpty(alternatives) ? _List_fromArray(
			[
				_Utils_Tuple2(
				'',
				A4(
					$author$project$StateExport$param,
					req,
					'events',
					$elm$json$Json$Decode$list(event),
					_List_Nil))
			]) : alternatives;
		return A2(
			$elm$core$Result$andThen,
			function (moment) {
				var positionField = moment.positionField;
				var base = playerOf(moment);
				var results = A2(
					$elm$core$List$map,
					function (_v3) {
						var label = _v3.a;
						var events = _v3.b;
						return A2(
							$elm$core$Result$map,
							function (r) {
								return _Utils_Tuple2(label, r);
							},
							$author$project$Odds$chainOdds(
								{decklist: base.decklist, events: events, facts: facts, goals: base.goals, includeHand: base.includeHand, player: base.player, position: base.position}));
					},
					chains);
				var _v0 = A3(
					$elm$core$List$foldr,
					$elm$core$Result$map2($elm$core$List$cons),
					$elm$core$Result$Ok(_List_Nil),
					results);
				if (_v0.$ === 'Err') {
					var message = _v0.a;
					return $elm$core$Result$Err(message);
				} else {
					if (_v0.a.b && (!_v0.a.b.b)) {
						var _v1 = _v0.a;
						var _v2 = _v1.a;
						var only = _v2.b;
						return $elm$core$List$isEmpty(alternatives) ? $elm$core$Result$Ok(
							$elm$json$Json$Encode$object(
								A2($elm$core$List$cons, positionField, only.fields))) : $elm$core$Result$Ok(
							A2(
								$author$project$StateExport$alternativesAnswer,
								positionField,
								_List_fromArray(
									[
										_Utils_Tuple2('', only)
									])));
					} else {
						var many = _v0.a;
						return $elm$core$Result$Ok(
							A2($author$project$StateExport$alternativesAnswer, positionField, many));
					}
				}
			},
			scene);
	});
var $elm$json$Json$Decode$decodeString = _Json_runOnString;
var $author$project$CardSource$ApiMatchup = F2(
	function (energy, value) {
		return {energy: energy, value: value};
	});
var $author$project$CardSource$andMap = $elm$json$Json$Decode$map2($elm$core$Basics$apR);
var $elm$core$String$replace = F3(
	function (before, after, string) {
		return A2(
			$elm$core$String$join,
			after,
			A2($elm$core$String$split, before, string));
	});
var $elm$core$String$left = F2(
	function (n, string) {
		return (n < 1) ? '' : A3($elm$core$String$slice, 0, n, string);
	});
var $elm$core$String$toUpper = _String_toUpper;
var $author$project$CardSource$capitalise = function (word) {
	return _Utils_ap(
		$elm$core$String$toUpper(
			A2($elm$core$String$left, 1, word)),
		A2($elm$core$String$dropLeft, 1, word));
};
var $author$project$CardSource$typeWordsToTokens = function (text) {
	return A3(
		$elm$core$List$foldl,
		F2(
			function (_v0, acc) {
				var word = _v0.a;
				var token = _v0.b;
				return A3(
					$elm$core$String$replace,
					$author$project$CardSource$capitalise(word) + ' Energy',
					token + ' Energy',
					A3($elm$core$String$replace, word + ' Energy', token + ' Energy', acc));
			}),
		text,
		_List_fromArray(
			[
				_Utils_Tuple2('grass', '{G}'),
				_Utils_Tuple2('fire', '{R}'),
				_Utils_Tuple2('water', '{W}'),
				_Utils_Tuple2('lightning', '{L}'),
				_Utils_Tuple2('psychic', '{P}'),
				_Utils_Tuple2('fighting', '{F}'),
				_Utils_Tuple2('darkness', '{D}'),
				_Utils_Tuple2('metal', '{M}'),
				_Utils_Tuple2('colorless', '{C}')
			]));
};
var $author$project$CardSource$cleanText = function (text) {
	return $author$project$CardSource$typeWordsToTokens(
		A3(
			$elm$core$String$replace,
			'{ex}',
			'ex',
			A3(
				$elm$core$String$replace,
				'v_atk',
				'V',
				A3(
					$elm$core$String$replace,
					'</i>',
					'',
					A3($elm$core$String$replace, '<i>', '', text)))));
};
var $elm$json$Json$Decode$maybe = function (decoder) {
	return $elm$json$Json$Decode$oneOf(
		_List_fromArray(
			[
				A2($elm$json$Json$Decode$map, $elm$core$Maybe$Just, decoder),
				$elm$json$Json$Decode$succeed($elm$core$Maybe$Nothing)
			]));
};
var $elm$json$Json$Decode$map4 = _Json_map4;
var $author$project$CardSource$moveDecoder = A5(
	$elm$json$Json$Decode$map4,
	F4(
		function (name, text, cost, damage) {
			return {
				cost: cost,
				damage: damage,
				name: name,
				text: $author$project$CardSource$cleanText(text)
			};
		}),
	A2($elm$json$Json$Decode$field, 'name', $elm$json$Json$Decode$string),
	$elm$json$Json$Decode$oneOf(
		_List_fromArray(
			[
				A2($elm$json$Json$Decode$field, 'text', $elm$json$Json$Decode$string),
				$elm$json$Json$Decode$succeed('')
			])),
	$elm$json$Json$Decode$oneOf(
		_List_fromArray(
			[
				A2(
				$elm$json$Json$Decode$field,
				'cost',
				$elm$json$Json$Decode$list($elm$json$Json$Decode$string)),
				$elm$json$Json$Decode$succeed(_List_Nil)
			])),
	$elm$json$Json$Decode$oneOf(
		_List_fromArray(
			[
				A2($elm$json$Json$Decode$field, 'damage', $elm$json$Json$Decode$string),
				A2(
				$elm$json$Json$Decode$map,
				$elm$core$String$fromInt,
				A2($elm$json$Json$Decode$field, 'damage', $elm$json$Json$Decode$int)),
				$elm$json$Json$Decode$succeed('')
			])));
var $author$project$CardSource$replaceTypeTokens = function (text) {
	return A3(
		$elm$core$List$foldl,
		F2(
			function (_v0, acc) {
				var token = _v0.a;
				var word = _v0.b;
				return A3($elm$core$String$replace, token, word, acc);
			}),
		text,
		_List_fromArray(
			[
				_Utils_Tuple2('{G}', 'Grass'),
				_Utils_Tuple2('{R}', 'Fire'),
				_Utils_Tuple2('{W}', 'Water'),
				_Utils_Tuple2('{L}', 'Lightning'),
				_Utils_Tuple2('{P}', 'Psychic'),
				_Utils_Tuple2('{F}', 'Fighting'),
				_Utils_Tuple2('{D}', 'Darkness'),
				_Utils_Tuple2('{M}', 'Metal'),
				_Utils_Tuple2('{C}', 'Colorless'),
				_Utils_Tuple2('{N}', 'Dragon'),
				_Utils_Tuple2('{Y}', 'Fairy')
			]));
};
var $author$project$CardSource$sanitiseText = function (text) {
	return A3(
		$elm$core$String$replace,
		'}',
		'',
		A3(
			$elm$core$String$replace,
			'{',
			'',
			A3(
				$elm$core$String$replace,
				'{ex}',
				'ex',
				$author$project$CardSource$replaceTypeTokens(
					A3(
						$elm$core$String$replace,
						'v_atk',
						'V',
						A3(
							$elm$core$String$replace,
							'</i>',
							'',
							A3($elm$core$String$replace, '<i>', '', text)))))));
};
var $author$project$CardSource$sanitiseName = $author$project$CardSource$sanitiseText;
var $author$project$CardSource$cardDecoder = function (category) {
	var matchup = function (field) {
		return $elm$json$Json$Decode$maybe(
			A2(
				$elm$json$Json$Decode$field,
				field,
				A3(
					$elm$json$Json$Decode$map2,
					$author$project$CardSource$ApiMatchup,
					A2($elm$json$Json$Decode$field, 'type', $elm$json$Json$Decode$string),
					A2($elm$json$Json$Decode$field, 'value', $elm$json$Json$Decode$string))));
	};
	var listOf = F2(
		function (field, decoder) {
			return $elm$json$Json$Decode$oneOf(
				_List_fromArray(
					[
						A2(
						$elm$json$Json$Decode$field,
						field,
						$elm$json$Json$Decode$list(decoder)),
						$elm$json$Json$Decode$succeed(_List_Nil)
					]));
		});
	return A2(
		$author$project$CardSource$andMap,
		$elm$json$Json$Decode$maybe(
			A2($elm$json$Json$Decode$field, 'Evolves From', $elm$json$Json$Decode$string)),
		A2(
			$author$project$CardSource$andMap,
			A2(listOf, 'retreatCost', $elm$json$Json$Decode$string),
			A2(
				$author$project$CardSource$andMap,
				matchup('resistance'),
				A2(
					$author$project$CardSource$andMap,
					matchup('weakness'),
					A2(
						$author$project$CardSource$andMap,
						A2(listOf, 'types', $elm$json$Json$Decode$string),
						A2(
							$author$project$CardSource$andMap,
							$elm$json$Json$Decode$maybe(
								A2($elm$json$Json$Decode$field, 'HP', $elm$json$Json$Decode$string)),
							A2(
								$author$project$CardSource$andMap,
								A2(listOf, 'abilities', $author$project$CardSource$moveDecoder),
								A2(
									$author$project$CardSource$andMap,
									A2(listOf, 'attacks', $author$project$CardSource$moveDecoder),
									A2(
										$author$project$CardSource$andMap,
										$elm$json$Json$Decode$maybe(
											A2($elm$json$Json$Decode$field, 'rule', $elm$json$Json$Decode$string)),
										A2(
											$author$project$CardSource$andMap,
											$elm$json$Json$Decode$maybe(
												A2($elm$json$Json$Decode$field, 'rarity', $elm$json$Json$Decode$string)),
											A2(
												$author$project$CardSource$andMap,
												A2(listOf, 'subtypes', $elm$json$Json$Decode$string),
												A2(
													$author$project$CardSource$andMap,
													$elm$json$Json$Decode$maybe(
														A2($elm$json$Json$Decode$field, 'regulation', $elm$json$Json$Decode$string)),
													A2(
														$author$project$CardSource$andMap,
														A2($elm$json$Json$Decode$field, 'image', $elm$json$Json$Decode$string),
														A2(
															$author$project$CardSource$andMap,
															A2($elm$json$Json$Decode$field, 'name', $elm$json$Json$Decode$string),
															A2(
																$author$project$CardSource$andMap,
																A2($elm$json$Json$Decode$field, '#', $elm$json$Json$Decode$string),
																A2(
																	$author$project$CardSource$andMap,
																	A2($elm$json$Json$Decode$field, 'set', $elm$json$Json$Decode$string),
																	$elm$json$Json$Decode$succeed(
																		function (set) {
																			return function (number) {
																				return function (name) {
																					return function (image) {
																						return function (regulation) {
																							return function (subtypes) {
																								return function (rarity) {
																									return function (rule) {
																										return function (attacks) {
																											return function (abilities) {
																												return function (hp) {
																													return function (types) {
																														return function (weakness) {
																															return function (resistance) {
																																return function (retreat) {
																																	return function (evolves) {
																																		return {
																																			abilities: abilities,
																																			attacks: attacks,
																																			category: category,
																																			evolvesFrom: evolves,
																																			hp: hp,
																																			image: image,
																																			key: $elm$core$String$toLower(set) + ('|' + number),
																																			name: $author$project$CardSource$sanitiseName(name),
																																			regulation: regulation,
																																			resistance: resistance,
																																			retreatCost: retreat,
																																			rule: A2($elm$core$Maybe$map, $author$project$CardSource$cleanText, rule),
																																			subtypes: (_Utils_eq(
																																				rarity,
																																				$elm$core$Maybe$Just('Ace')) && (!A2($elm$core$List$member, 'ACE SPEC', subtypes))) ? _Utils_ap(
																																				subtypes,
																																				_List_fromArray(
																																					['ACE SPEC'])) : subtypes,
																																			types: types,
																																			weakness: weakness
																																		};
																																	};
																																};
																															};
																														};
																													};
																												};
																											};
																										};
																									};
																								};
																							};
																						};
																					};
																				};
																			};
																		})))))))))))))))));
};
var $author$project$CardSource$group = F2(
	function (key, category) {
		return $elm$json$Json$Decode$oneOf(
			_List_fromArray(
				[
					A2(
					$elm$json$Json$Decode$field,
					key,
					$elm$json$Json$Decode$list(
						$author$project$CardSource$cardDecoder(category))),
					$elm$json$Json$Decode$succeed(_List_Nil)
				]));
	});
var $author$project$CardSource$decodeResponse = function (body) {
	return $elm$core$Result$toMaybe(
		A2(
			$elm$json$Json$Decode$decodeString,
			$elm$json$Json$Decode$oneOf(
				_List_fromArray(
					[
						A2(
						$elm$json$Json$Decode$field,
						'cards',
						A5(
							$elm$json$Json$Decode$map4,
							F4(
								function (pokemon, trainer, energy, errors) {
									return {
										cards: _Utils_ap(
											pokemon,
											_Utils_ap(trainer, energy)),
										errors: errors
									};
								}),
							A2($author$project$CardSource$group, 'Pokémon', 'pokemon'),
							A2($author$project$CardSource$group, 'Trainer', 'trainer'),
							A2($author$project$CardSource$group, 'Energy', 'energy'),
							$elm$json$Json$Decode$oneOf(
								_List_fromArray(
									[
										A2(
										$elm$json$Json$Decode$field,
										'error',
										$elm$json$Json$Decode$list($elm$json$Json$Decode$string)),
										$elm$json$Json$Decode$succeed(_List_Nil)
									])))),
						$elm$json$Json$Decode$succeed(
						{cards: _List_Nil, errors: _List_Nil})
					])),
			body));
};
var $author$project$CardBrief$encode = function (card) {
	var optional = F2(
		function (name, maybe) {
			return A2(
				$elm$core$Maybe$withDefault,
				_List_Nil,
				A2(
					$elm$core$Maybe$map,
					function (text) {
						return _List_fromArray(
							[
								_Utils_Tuple2(
								name,
								$elm$json$Json$Encode$string(text))
							]);
					},
					maybe));
		});
	var nonEmpty = F2(
		function (name, items) {
			return $elm$core$List$isEmpty(items) ? _List_Nil : _List_fromArray(
				[
					_Utils_Tuple2(
					name,
					A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, items))
				]);
		});
	var move = function (m) {
		return $elm$json$Json$Encode$object(
			A2(
				$elm$core$List$cons,
				_Utils_Tuple2(
					'name',
					$elm$json$Json$Encode$string(m.name)),
				(m.text === '') ? _List_Nil : _List_fromArray(
					[
						_Utils_Tuple2(
						'text',
						$elm$json$Json$Encode$string(m.text))
					])));
	};
	var matchup = function (name) {
		return A2(
			$elm$core$Basics$composeR,
			$elm$core$Maybe$map(
				function (m) {
					return _List_fromArray(
						[
							_Utils_Tuple2(
							name,
							$elm$json$Json$Encode$string(m.energy + (' ' + m.value)))
						]);
				}),
			$elm$core$Maybe$withDefault(_List_Nil));
	};
	var hp = function (text) {
		var _v0 = $elm$core$String$toInt(text);
		if (_v0.$ === 'Just') {
			var n = _v0.a;
			return $elm$json$Json$Encode$int(n);
		} else {
			return $elm$json$Json$Encode$string(text);
		}
	};
	var attack = function (a) {
		return $elm$json$Json$Encode$object(
			A2(
				$elm$core$List$cons,
				_Utils_Tuple2(
					'name',
					$elm$json$Json$Encode$string(a.name)),
				A2(
					$elm$core$List$cons,
					_Utils_Tuple2(
						'cost',
						A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, a.cost)),
					_Utils_ap(
						(a.damage === '') ? _List_Nil : _List_fromArray(
							[
								_Utils_Tuple2(
								'damage',
								$elm$json$Json$Encode$string(a.damage))
							]),
						(a.text === '') ? _List_Nil : _List_fromArray(
							[
								_Utils_Tuple2(
								'text',
								$elm$json$Json$Encode$string(a.text))
							])))));
	};
	return $elm$json$Json$Encode$object(
		$elm$core$List$concat(
			_List_fromArray(
				[
					_List_fromArray(
					[
						_Utils_Tuple2(
						'name',
						$elm$json$Json$Encode$string(card.name)),
						_Utils_Tuple2(
						'category',
						$elm$json$Json$Encode$string(card.category))
					]),
					A2(nonEmpty, 'subtypes', card.subtypes),
					A2(
					$elm$core$Maybe$withDefault,
					_List_Nil,
					A2(
						$elm$core$Maybe$andThen,
						function (text) {
							return (text === '') ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
								_List_fromArray(
									[
										_Utils_Tuple2(
										'hp',
										hp(text))
									]));
						},
						card.hp)),
					A2(nonEmpty, 'types', card.types),
					A2(
					optional,
					'evolvesFrom',
					A2(
						$elm$core$Maybe$andThen,
						function (text) {
							return (text === '') ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(text);
						},
						card.evolvesFrom)),
					A2(
					optional,
					'rule',
					A2(
						$elm$core$Maybe$andThen,
						function (text) {
							return (text === '') ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(text);
						},
						card.rule)),
					$elm$core$List$isEmpty(card.abilities) ? _List_Nil : _List_fromArray(
					[
						_Utils_Tuple2(
						'abilities',
						A2($elm$json$Json$Encode$list, move, card.abilities))
					]),
					$elm$core$List$isEmpty(card.attacks) ? _List_Nil : _List_fromArray(
					[
						_Utils_Tuple2(
						'attacks',
						A2($elm$json$Json$Encode$list, attack, card.attacks))
					]),
					A2(matchup, 'weakness', card.weakness),
					A2(matchup, 'resistance', card.resistance),
					(card.category === 'pokemon') ? _List_fromArray(
					[
						_Utils_Tuple2(
						'retreatCost',
						$elm$json$Json$Encode$int(
							$elm$core$List$length(card.retreatCost)))
					]) : _List_Nil,
					A2(
					optional,
					'regulation',
					A2(
						$elm$core$Maybe$andThen,
						function (text) {
							return (text === '') ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(text);
						},
						card.regulation))
				])));
};
var $author$project$StateExport$encodeApiCard = function (card) {
	var text = A2(
		$elm$core$Basics$composeR,
		$elm$core$Maybe$map($elm$json$Json$Encode$string),
		$elm$core$Maybe$withDefault($elm$json$Json$Encode$null));
	var move = function (m) {
		return $elm$json$Json$Encode$object(
			_List_fromArray(
				[
					_Utils_Tuple2(
					'name',
					$elm$json$Json$Encode$string(m.name)),
					_Utils_Tuple2(
					'cost',
					A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, m.cost)),
					_Utils_Tuple2(
					'damage',
					$elm$json$Json$Encode$string(m.damage)),
					_Utils_Tuple2(
					'text',
					$elm$json$Json$Encode$string(m.text))
				]));
	};
	var matchup = A2(
		$elm$core$Basics$composeR,
		$elm$core$Maybe$map(
			function (m) {
				return $elm$json$Json$Encode$object(
					_List_fromArray(
						[
							_Utils_Tuple2(
							'type',
							$elm$json$Json$Encode$string(m.energy)),
							_Utils_Tuple2(
							'value',
							$elm$json$Json$Encode$string(m.value))
						]));
			}),
		$elm$core$Maybe$withDefault($elm$json$Json$Encode$null));
	return $elm$json$Json$Encode$object(
		_List_fromArray(
			[
				_Utils_Tuple2(
				'key',
				$elm$json$Json$Encode$string(card.key)),
				_Utils_Tuple2(
				'category',
				$elm$json$Json$Encode$string(card.category)),
				_Utils_Tuple2(
				'name',
				$elm$json$Json$Encode$string(card.name)),
				_Utils_Tuple2(
				'image',
				$elm$json$Json$Encode$string(card.image)),
				_Utils_Tuple2(
				'regulation',
				text(card.regulation)),
				_Utils_Tuple2(
				'subtypes',
				A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, card.subtypes)),
				_Utils_Tuple2(
				'rule',
				text(card.rule)),
				_Utils_Tuple2(
				'hp',
				text(card.hp)),
				_Utils_Tuple2(
				'types',
				A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, card.types)),
				_Utils_Tuple2(
				'weakness',
				matchup(card.weakness)),
				_Utils_Tuple2(
				'resistance',
				matchup(card.resistance)),
				_Utils_Tuple2(
				'retreatCost',
				A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, card.retreatCost)),
				_Utils_Tuple2(
				'evolvesFrom',
				text(card.evolvesFrom)),
				_Utils_Tuple2(
				'abilities',
				A2($elm$json$Json$Encode$list, move, card.abilities)),
				_Utils_Tuple2(
				'attacks',
				A2($elm$json$Json$Encode$list, move, card.attacks)),
				_Utils_Tuple2(
				'brief',
				$author$project$CardBrief$encode(card))
			]));
};
var $author$project$CardSource$energyTypeNumber = function (name) {
	var _v0 = A3($elm$core$String$replace, 'Basic ', '', name);
	switch (_v0) {
		case 'Grass Energy':
			return $elm$core$Maybe$Just(1);
		case 'Fire Energy':
			return $elm$core$Maybe$Just(2);
		case 'Water Energy':
			return $elm$core$Maybe$Just(3);
		case 'Lightning Energy':
			return $elm$core$Maybe$Just(4);
		case 'Psychic Energy':
			return $elm$core$Maybe$Just(5);
		case 'Fighting Energy':
			return $elm$core$Maybe$Just(6);
		case 'Darkness Energy':
			return $elm$core$Maybe$Just(7);
		case 'Metal Energy':
			return $elm$core$Maybe$Just(8);
		default:
			return $elm$core$Maybe$Nothing;
	}
};
var $author$project$CardSource$energyLookup = function (card) {
	return A2(
		$elm$core$Maybe$map,
		function (n) {
			return {
				key: 'sve|' + $elm$core$String$fromInt(n),
				line: '1 X SVE ' + $elm$core$String$fromInt(n)
			};
		},
		$author$project$CardSource$energyTypeNumber(card.name));
};
var $author$project$CardIdAliases$table = $elm$core$Dict$fromList(
	_List_fromArray(
		[
			_Utils_Tuple2(
			'mealt_1',
			_Utils_Tuple2('mebsp', '9')),
			_Utils_Tuple2(
			'mealt_2',
			_Utils_Tuple2('mebsp', '10')),
			_Utils_Tuple2(
			'mealt_4',
			_Utils_Tuple2('mebsp', '22')),
			_Utils_Tuple2(
			'mealt_5',
			_Utils_Tuple2('mebsp', '31')),
			_Utils_Tuple2(
			'mealt_7',
			_Utils_Tuple2('mebsp', '70')),
			_Utils_Tuple2(
			'mealt_8',
			_Utils_Tuple2('mebsp', '80')),
			_Utils_Tuple2(
			'mealt_9',
			_Utils_Tuple2('mebsp', '88')),
			_Utils_Tuple2(
			'smalt_154',
			_Utils_Tuple2('sm10', '182')),
			_Utils_Tuple2(
			'svalt_5',
			_Utils_Tuple2('svbsp', '13')),
			_Utils_Tuple2(
			'svalt_6',
			_Utils_Tuple2('svbsp', '14')),
			_Utils_Tuple2(
			'svalt_18',
			_Utils_Tuple2('svbsp', '27')),
			_Utils_Tuple2(
			'svalt_32',
			_Utils_Tuple2('svbsp', '44')),
			_Utils_Tuple2(
			'svalt_34',
			_Utils_Tuple2('svbsp', '51')),
			_Utils_Tuple2(
			'svalt_40',
			_Utils_Tuple2('svbsp', '65')),
			_Utils_Tuple2(
			'svalt_41',
			_Utils_Tuple2('svbsp', '66')),
			_Utils_Tuple2(
			'svalt_54',
			_Utils_Tuple2('svbsp', '75')),
			_Utils_Tuple2(
			'svalt_72',
			_Utils_Tuple2('svbsp', '98')),
			_Utils_Tuple2(
			'svalt_73',
			_Utils_Tuple2('svbsp', '97')),
			_Utils_Tuple2(
			'svalt_85',
			_Utils_Tuple2('svbsp', '123')),
			_Utils_Tuple2(
			'svalt_112',
			_Utils_Tuple2('sve', '1')),
			_Utils_Tuple2(
			'svalt_113',
			_Utils_Tuple2('sve', '2')),
			_Utils_Tuple2(
			'svalt_114',
			_Utils_Tuple2('sve', '3')),
			_Utils_Tuple2(
			'svalt_115',
			_Utils_Tuple2('sve', '4')),
			_Utils_Tuple2(
			'svalt_116',
			_Utils_Tuple2('sve', '5')),
			_Utils_Tuple2(
			'svalt_117',
			_Utils_Tuple2('sve', '6')),
			_Utils_Tuple2(
			'svalt_118',
			_Utils_Tuple2('sve', '7')),
			_Utils_Tuple2(
			'svalt_119',
			_Utils_Tuple2('sve', '8')),
			_Utils_Tuple2(
			'svalt_126',
			_Utils_Tuple2('svbsp', '141')),
			_Utils_Tuple2(
			'svalt_131',
			_Utils_Tuple2('sve', '9')),
			_Utils_Tuple2(
			'svalt_132',
			_Utils_Tuple2('sve', '10')),
			_Utils_Tuple2(
			'svalt_133',
			_Utils_Tuple2('sve', '11')),
			_Utils_Tuple2(
			'svalt_134',
			_Utils_Tuple2('sve', '12')),
			_Utils_Tuple2(
			'svalt_135',
			_Utils_Tuple2('sve', '13')),
			_Utils_Tuple2(
			'svalt_136',
			_Utils_Tuple2('sve', '14')),
			_Utils_Tuple2(
			'svalt_137',
			_Utils_Tuple2('sve', '15')),
			_Utils_Tuple2(
			'svalt_138',
			_Utils_Tuple2('sve', '16')),
			_Utils_Tuple2(
			'svalt_139',
			_Utils_Tuple2('svbsp', '159')),
			_Utils_Tuple2(
			'svalt_151',
			_Utils_Tuple2('svbsp', '173')),
			_Utils_Tuple2(
			'svalt_165',
			_Utils_Tuple2('svbsp', '189')),
			_Utils_Tuple2(
			'svalt_182',
			_Utils_Tuple2('svbsp', '203')),
			_Utils_Tuple2(
			'svalt_189',
			_Utils_Tuple2('svbsp', '210')),
			_Utils_Tuple2(
			'svalt_190',
			_Utils_Tuple2('svbsp', '209')),
			_Utils_Tuple2(
			'svalt_221',
			_Utils_Tuple2('sv8', '76')),
			_Utils_Tuple2(
			'svalt_229',
			_Utils_Tuple2('svbsp', '7'))
		]));
var $author$project$CardIdAliases$alias = F2(
	function (setCode, number) {
		return A2($elm$core$Dict$get, setCode + ('_' + number), $author$project$CardIdAliases$table);
	});
var $author$project$CardIdAliases$setCodes = $elm$core$Dict$fromList(
	_List_fromArray(
		[
			_Utils_Tuple2('bw1', 'BLW'),
			_Utils_Tuple2('bw10', 'PLB'),
			_Utils_Tuple2('bw11', 'LTR'),
			_Utils_Tuple2('bw2', 'EPO'),
			_Utils_Tuple2('bw3', 'NVI'),
			_Utils_Tuple2('bw4', 'NXD'),
			_Utils_Tuple2('bw5', 'DEX'),
			_Utils_Tuple2('bw6', 'DRX'),
			_Utils_Tuple2('bw7', 'BCR'),
			_Utils_Tuple2('bw8', 'PLS'),
			_Utils_Tuple2('bw9', 'PLF'),
			_Utils_Tuple2('gum', 'DET'),
			_Utils_Tuple2('me1', 'MEG'),
			_Utils_Tuple2('me2', 'PFL'),
			_Utils_Tuple2('me2-5', 'ASC'),
			_Utils_Tuple2('me3', 'POR'),
			_Utils_Tuple2('me4', 'CRI'),
			_Utils_Tuple2('me5-5', '30C'),
			_Utils_Tuple2('me6', 'DLR'),
			_Utils_Tuple2('mebsp', 'MEP'),
			_Utils_Tuple2('mee', 'MEE'),
			_Utils_Tuple2('rsv10-5', 'WHT'),
			_Utils_Tuple2('sm1', 'SUM'),
			_Utils_Tuple2('sm10', 'UNB'),
			_Utils_Tuple2('sm11', 'UNM'),
			_Utils_Tuple2('sm11-5', 'HIF'),
			_Utils_Tuple2('sm12', 'CEC'),
			_Utils_Tuple2('sm2', 'GRI'),
			_Utils_Tuple2('sm3', 'BUS'),
			_Utils_Tuple2('sm4', 'CIN'),
			_Utils_Tuple2('sm5', 'UPR'),
			_Utils_Tuple2('sm6', 'FLI'),
			_Utils_Tuple2('sm7', 'CES'),
			_Utils_Tuple2('sm7-5', 'DRM'),
			_Utils_Tuple2('sm8', 'LOT'),
			_Utils_Tuple2('sm9', 'TEU'),
			_Utils_Tuple2('sv1', 'SVI'),
			_Utils_Tuple2('sv10', 'DRI'),
			_Utils_Tuple2('sv2', 'PAL'),
			_Utils_Tuple2('sv3', 'OBF'),
			_Utils_Tuple2('sv3-5', 'MEW'),
			_Utils_Tuple2('sv4', 'PAR'),
			_Utils_Tuple2('sv4-5', 'PAF'),
			_Utils_Tuple2('sv5', 'TEF'),
			_Utils_Tuple2('sv6', 'TWM'),
			_Utils_Tuple2('sv6-5', 'SFA'),
			_Utils_Tuple2('sv7', 'SCR'),
			_Utils_Tuple2('sv8', 'SSP'),
			_Utils_Tuple2('sv8-5', 'PRE'),
			_Utils_Tuple2('sv9', 'JTG'),
			_Utils_Tuple2('sve', 'SVE'),
			_Utils_Tuple2('swsh1', 'SSH'),
			_Utils_Tuple2('swsh10', 'ASR'),
			_Utils_Tuple2('swsh10-5', 'PGO'),
			_Utils_Tuple2('swsh11', 'LOR'),
			_Utils_Tuple2('swsh12', 'SIT'),
			_Utils_Tuple2('swsh12-5', 'CRZ'),
			_Utils_Tuple2('swsh2', 'RCL'),
			_Utils_Tuple2('swsh3', 'DAA'),
			_Utils_Tuple2('swsh3-5', 'CPA'),
			_Utils_Tuple2('swsh4', 'VIV'),
			_Utils_Tuple2('swsh4-5', 'SHF'),
			_Utils_Tuple2('swsh5', 'BST'),
			_Utils_Tuple2('swsh6', 'CRE'),
			_Utils_Tuple2('swsh7', 'EVS'),
			_Utils_Tuple2('swsh7-5', 'CEL'),
			_Utils_Tuple2('swsh8', 'FST'),
			_Utils_Tuple2('swsh9', 'BRS'),
			_Utils_Tuple2('xy1', 'XY'),
			_Utils_Tuple2('xy10', 'FCO'),
			_Utils_Tuple2('xy11', 'STS'),
			_Utils_Tuple2('xy12', 'EVO'),
			_Utils_Tuple2('xy2', 'FLF'),
			_Utils_Tuple2('xy3', 'FFI'),
			_Utils_Tuple2('xy4', 'PHF'),
			_Utils_Tuple2('xy5', 'PRC'),
			_Utils_Tuple2('xy6', 'ROS'),
			_Utils_Tuple2('xy7', 'AOR'),
			_Utils_Tuple2('xy8', 'BKT'),
			_Utils_Tuple2('xy9', 'BKP'),
			_Utils_Tuple2('xy9-5', 'GEN'),
			_Utils_Tuple2('zsv10-5', 'BLK')
		]));
var $author$project$CardIdAliases$setCodeFor = function (logSet) {
	return A2(
		$elm$core$Maybe$withDefault,
		logSet,
		A2($elm$core$Dict$get, logSet, $author$project$CardIdAliases$setCodes));
};
var $elm$core$String$isEmpty = function (string) {
	return string === '';
};
var $author$project$CardSource$splitId = function (id) {
	var _v0 = A2($elm$core$String$split, '_', id);
	if (_v0.b && _v0.b.b) {
		var setCode = _v0.a;
		var _v1 = _v0.b;
		var number = _v1.a;
		return ($elm$core$String$isEmpty(setCode) || $elm$core$String$isEmpty(number)) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
			_Utils_Tuple2(setCode, number));
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$CardSource$lookupFor = function (card) {
	return A2(
		$elm$core$Maybe$map,
		function (_v0) {
			var setCode = _v0.a;
			var number = _v0.b;
			var _v1 = A2(
				$elm$core$Maybe$withDefault,
				_Utils_Tuple2(setCode, number),
				A2($author$project$CardIdAliases$alias, setCode, number));
			var logSet = _v1.a;
			var num = _v1.b;
			var set = $author$project$CardIdAliases$setCodeFor(logSet);
			return {
				key: $elm$core$String$toLower(set) + ('|' + num),
				line: '1 X ' + (set + (' ' + num))
			};
		},
		$author$project$CardSource$splitId(card.id));
};
var $author$project$CardSource$nameKey = function (name) {
	return A2(
		$elm$core$String$filter,
		$elm$core$Char$isAlphaNum,
		$elm$core$String$toLower(name));
};
var $author$project$CardSource$nameLookup = function (card) {
	return {
		key: 'name|' + $elm$core$String$toLower(card.name),
		line: '1 ' + card.name
	};
};
var $author$project$StateExport$encodeCardLines = F2(
	function (lang, cards) {
		var lookup = function (l) {
			return $elm$json$Json$Encode$object(
				_List_fromArray(
					[
						_Utils_Tuple2(
						'key',
						$elm$json$Json$Encode$string(l.key)),
						_Utils_Tuple2(
						'line',
						$elm$json$Json$Encode$string(l.line))
					]));
		};
		var orNull = A2(
			$elm$core$Basics$composeR,
			$elm$core$Maybe$map(lookup),
			$elm$core$Maybe$withDefault($elm$json$Json$Encode$null));
		var fallbackFor = function (card) {
			var _v0 = $author$project$CardSource$energyLookup(card);
			if (_v0.$ === 'Just') {
				var l = _v0.a;
				return $elm$json$Json$Encode$object(
					_List_fromArray(
						[
							_Utils_Tuple2(
							'key',
							$elm$json$Json$Encode$string(l.key)),
							_Utils_Tuple2(
							'line',
							$elm$json$Json$Encode$string(l.line)),
							_Utils_Tuple2(
							'byName',
							$elm$json$Json$Encode$bool(false))
						]));
			} else {
				var l = $author$project$CardSource$nameLookup(card);
				return $elm$json$Json$Encode$object(
					_List_fromArray(
						[
							_Utils_Tuple2(
							'key',
							$elm$json$Json$Encode$string(
								$author$project$CardSource$nameKey(card.name))),
							_Utils_Tuple2(
							'line',
							$elm$json$Json$Encode$string(l.line)),
							_Utils_Tuple2(
							'byName',
							$elm$json$Json$Encode$bool(true))
						]));
			}
		};
		return $elm$json$Json$Encode$object(
			_List_fromArray(
				[
					_Utils_Tuple2(
					'cards',
					A2(
						$elm$json$Json$Encode$list,
						function (card) {
							return $elm$json$Json$Encode$object(
								_List_fromArray(
									[
										_Utils_Tuple2(
										'id',
										$elm$json$Json$Encode$string(card.id)),
										_Utils_Tuple2(
										'name',
										$elm$json$Json$Encode$string(card.name)),
										_Utils_Tuple2(
										'primary',
										orNull(
											$author$project$CardSource$lookupFor(card))),
										_Utils_Tuple2(
										'fallback',
										fallbackFor(card))
									]));
						},
						cards)),
					_Utils_Tuple2(
					'lang',
					$elm$json$Json$Encode$string(lang))
				]));
	});
var $author$project$CardSource$energyIconUrl = function (typeOrLetter) {
	var letter = function () {
		switch (typeOrLetter) {
			case 'Grass':
				return $elm$core$Maybe$Just('G');
			case 'Fire':
				return $elm$core$Maybe$Just('R');
			case 'Water':
				return $elm$core$Maybe$Just('W');
			case 'Lightning':
				return $elm$core$Maybe$Just('L');
			case 'Psychic':
				return $elm$core$Maybe$Just('P');
			case 'Fighting':
				return $elm$core$Maybe$Just('F');
			case 'Darkness':
				return $elm$core$Maybe$Just('D');
			case 'Dark':
				return $elm$core$Maybe$Just('D');
			case 'Metal':
				return $elm$core$Maybe$Just('M');
			case 'Colorless':
				return $elm$core$Maybe$Just('C');
			case 'Dragon':
				return $elm$core$Maybe$Just('N');
			case 'Fairy':
				return $elm$core$Maybe$Just('Y');
			default:
				var other = typeOrLetter;
				return A2(
					$elm$core$List$member,
					other,
					_List_fromArray(
						['G', 'R', 'W', 'L', 'P', 'F', 'D', 'M', 'C', 'N', 'Y'])) ? $elm$core$Maybe$Just(other) : $elm$core$Maybe$Nothing;
		}
	}();
	return A2(
		$elm$core$Maybe$map,
		function (l) {
			return 'https://images.pokedata.ovh/energies/' + (l + '.png');
		},
		letter);
};
var $author$project$BoardImage$energyColors = $elm$core$Dict$fromList(
	_List_fromArray(
		[
			_Utils_Tuple2('grass', '#4caf50'),
			_Utils_Tuple2('fire', '#f2542d'),
			_Utils_Tuple2('water', '#2f9bf0'),
			_Utils_Tuple2('lightning', '#f6d12e'),
			_Utils_Tuple2('psychic', '#a95bd0'),
			_Utils_Tuple2('fighting', '#b5693c'),
			_Utils_Tuple2('darkness', '#3b4a57'),
			_Utils_Tuple2('metal', '#9aa8b3'),
			_Utils_Tuple2('dragon', '#c9a227'),
			_Utils_Tuple2('fairy', '#f08cb8'),
			_Utils_Tuple2('colorless', '#d5dde2')
		]));
var $author$project$BoardImage$energyTypes = $elm$core$Dict$keys($author$project$BoardImage$energyColors);
var $author$project$CardSource$exactImageSets = _List_fromArray(
	['svalt', 'smalt', 'swshalt', 'mealt', 'bwalt', 'xyalt', 'ec', 'swsh12a']);
var $author$project$CardSource$exactImageFor = function (card) {
	return A2(
		$elm$core$Maybe$andThen,
		function (_v0) {
			var setCode = _v0.a;
			var number = _v0.b;
			return A2($elm$core$List$member, setCode, $author$project$CardSource$exactImageSets) ? $elm$core$Maybe$Just('https://images.pokedata.ovh/en/' + (setCode + ('/' + number))) : $elm$core$Maybe$Nothing;
		},
		$author$project$CardSource$splitId(card.id));
};
var $author$project$StateExport$failure = F2(
	function (id, message) {
		return $elm$json$Json$Encode$object(
			_List_fromArray(
				[
					_Utils_Tuple2(
					'id',
					$elm$json$Json$Encode$int(id)),
					_Utils_Tuple2(
					'ok',
					$elm$json$Json$Encode$bool(false)),
					_Utils_Tuple2(
					'error',
					$elm$json$Json$Encode$string(message))
				]));
	});
var $author$project$StateExport$success = F2(
	function (id, result) {
		return $elm$json$Json$Encode$object(
			_List_fromArray(
				[
					_Utils_Tuple2(
					'id',
					$elm$json$Json$Encode$int(id)),
					_Utils_Tuple2(
					'ok',
					$elm$json$Json$Encode$bool(true)),
					_Utils_Tuple2('result', result)
				]));
	});
var $author$project$StateExport$freeRequest = F3(
	function (id, value, run) {
		var req = {categories: $elm$core$Dict$empty, choices: '', group: 0, id: id, images: $elm$core$Dict$empty, kind: '', log: '', params: value, section: 0};
		return $elm$core$Maybe$Just(
			function () {
				var _v0 = run(req);
				if (_v0.$ === 'Ok') {
					var result = _v0.a;
					return A2($author$project$StateExport$success, id, result);
				} else {
					var message = _v0.a;
					return A2($author$project$StateExport$failure, id, message);
				}
			}());
	});
var $author$project$StateExport$hypotheticalScene = function (req) {
	var counted = A3(
		$elm$json$Json$Decode$map2,
		$elm$core$Tuple$pair,
		A2($elm$json$Json$Decode$field, 'card', $elm$json$Json$Decode$string),
		$elm$json$Json$Decode$oneOf(
			_List_fromArray(
				[
					A2($elm$json$Json$Decode$field, 'count', $elm$json$Json$Decode$int),
					$elm$json$Json$Decode$succeed(1)
				])));
	var cardsOf = function (name) {
		return A2(
			$elm$core$List$indexedMap,
			F2(
				function (i, card) {
					return {
						id: _Utils_ap(
							name,
							$elm$core$String$fromInt(i)),
						name: card
					};
				}),
			A2(
				$elm$core$List$concatMap,
				function (_v0) {
					var card = _v0.a;
					var count = _v0.b;
					return A2(
						$elm$core$List$repeat,
						A2($elm$core$Basics$max, 1, count),
						card);
				},
				A4(
					$author$project$StateExport$param,
					req,
					name,
					$elm$json$Json$Decode$list(counted),
					_List_Nil)));
	};
	var inPlay = cardsOf('inPlay');
	var side = function (player) {
		return {
			active: $elm$core$List$isEmpty(inPlay) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
				{
					attached: inPlay,
					card: {id: 'play', name: '(in play)'},
					conditions: _List_Nil,
					damage: 0,
					evolvedFrom: _List_Nil,
					instance: 0
				}),
			bench: _List_Nil,
			buried: 0,
			deck: A4($author$project$StateExport$param, req, 'deckSize', $elm$json$Json$Decode$int, 0),
			discard: cardsOf('discard'),
			discardCount: $elm$core$List$length(
				cardsOf('discard')),
			hand: {
				known: cardsOf('hand'),
				unknown: A4($author$project$StateExport$param, req, 'handUnknown', $elm$json$Json$Decode$int, 0)
			},
			player: player,
			prizesLeft: A4($author$project$StateExport$param, req, 'prizesLeft', $elm$json$Json$Decode$int, 0),
			prizesTaken: _List_Nil
		};
	};
	return {
		position: {
			blue: side('opponent'),
			red: side('you'),
			stadium: $elm$core$Maybe$Nothing
		},
		positionField: _Utils_Tuple2(
			'position',
			$elm$json$Json$Encode$object(
				_List_fromArray(
					[
						_Utils_Tuple2(
						'hypothetical',
						$elm$json$Json$Encode$bool(true))
					])))
	};
};
var $author$project$Position$cardRefs = function (position) {
	var stadiumCards = function () {
		var _v1 = position.stadium;
		if (_v1.$ === 'Just') {
			var st = _v1.a;
			return A2($elm$core$List$cons, st.card, st.otherHalves);
		} else {
			return _List_Nil;
		}
	}();
	var pokemonCards = function (p) {
		return A2(
			$elm$core$List$cons,
			p.card,
			_Utils_ap(p.evolvedFrom, p.attached));
	};
	var sideCards = function (side) {
		return _Utils_ap(
			A2(
				$elm$core$List$concatMap,
				A2($elm$core$Basics$composeR, $elm$core$Tuple$second, pokemonCards),
				$author$project$Position$listPokemon(side)),
			_Utils_ap(
				side.hand.known,
				_Utils_ap(
					side.discard,
					A2($elm$core$List$filterMap, $elm$core$Basics$identity, side.prizesTaken))));
	};
	return $elm$core$List$reverse(
		A3(
			$elm$core$List$foldl,
			F2(
				function (card, _v0) {
					var seen = _v0.a;
					var acc = _v0.b;
					return A2($elm$core$List$member, card.id, seen) ? _Utils_Tuple2(seen, acc) : _Utils_Tuple2(
						A2($elm$core$List$cons, card.id, seen),
						A2($elm$core$List$cons, card, acc));
				}),
			_Utils_Tuple2(_List_Nil, _List_Nil),
			_Utils_ap(
				sideCards(position.red),
				_Utils_ap(
					sideCards(position.blue),
					stadiumCards))).b);
};
var $author$project$StateExport$encodeCard = function (card) {
	return $elm$json$Json$Encode$object(
		_List_fromArray(
			[
				_Utils_Tuple2(
				'id',
				$elm$json$Json$Encode$string(card.id)),
				_Utils_Tuple2(
				'name',
				$elm$json$Json$Encode$string(card.name))
			]));
};
var $author$project$LegalActions$encodeOption = function (o) {
	return $elm$json$Json$Encode$object(
		A2(
			$elm$core$List$filterMap,
			$elm$core$Basics$identity,
			_List_fromArray(
				[
					$elm$core$Maybe$Just(
					_Utils_Tuple2(
						'kind',
						$elm$json$Json$Encode$string(o.kind))),
					$elm$core$Maybe$Just(
					_Utils_Tuple2(
						'text',
						$elm$json$Json$Encode$string(o.text))),
					A2(
					$elm$core$Maybe$map,
					function (c) {
						return _Utils_Tuple2(
							'card',
							$elm$json$Json$Encode$string(c));
					},
					o.card),
					$elm$core$List$isEmpty(o.targets) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
					_Utils_Tuple2(
						'to',
						A2(
							$elm$json$Json$Encode$list,
							function (t) {
								return $elm$json$Json$Encode$string(t.ref + (' (' + (t.name + ')')));
							},
							o.targets))),
					$elm$core$Maybe$Just(
					_Utils_Tuple2(
						'certainty',
						$elm$json$Json$Encode$string(
							function () {
								var _v0 = o.certainty;
								if (_v0.$ === 'Certain') {
									return 'certain';
								} else {
									return 'check-card-text';
								}
							}())))
				])));
};
var $author$project$LegalActions$Facts = F8(
	function (name, category, subtypes, evolvesFrom, retreatCost, attacks, abilities, rule) {
		return {abilities: abilities, attacks: attacks, category: category, evolvesFrom: evolvesFrom, name: name, retreatCost: retreatCost, rule: rule, subtypes: subtypes};
	});
var $elm$json$Json$Decode$keyValuePairs = _Json_decodeKeyValuePairs;
var $elm$json$Json$Decode$dict = function (decoder) {
	return A2(
		$elm$json$Json$Decode$map,
		$elm$core$Dict$fromList,
		$elm$json$Json$Decode$keyValuePairs(decoder));
};
var $elm$json$Json$Decode$map8 = _Json_map8;
var $author$project$LegalActions$factsDecoder = $elm$json$Json$Decode$dict(
	A9(
		$elm$json$Json$Decode$map8,
		$author$project$LegalActions$Facts,
		A2($elm$json$Json$Decode$field, 'name', $elm$json$Json$Decode$string),
		A2($elm$json$Json$Decode$field, 'category', $elm$json$Json$Decode$string),
		A2(
			$elm$json$Json$Decode$field,
			'subtypes',
			$elm$json$Json$Decode$list($elm$json$Json$Decode$string)),
		$elm$json$Json$Decode$oneOf(
			_List_fromArray(
				[
					A2(
					$elm$json$Json$Decode$field,
					'evolvesFrom',
					$elm$json$Json$Decode$nullable($elm$json$Json$Decode$string)),
					$elm$json$Json$Decode$succeed($elm$core$Maybe$Nothing)
				])),
		A2(
			$elm$json$Json$Decode$field,
			'retreatCost',
			$elm$json$Json$Decode$list($elm$json$Json$Decode$string)),
		A2(
			$elm$json$Json$Decode$field,
			'attacks',
			$elm$json$Json$Decode$list(
				A4(
					$elm$json$Json$Decode$map3,
					F3(
						function (n, c, d) {
							return {cost: c, damage: d, name: n};
						}),
					A2($elm$json$Json$Decode$field, 'name', $elm$json$Json$Decode$string),
					A2(
						$elm$json$Json$Decode$field,
						'cost',
						$elm$json$Json$Decode$list($elm$json$Json$Decode$string)),
					$elm$json$Json$Decode$oneOf(
						_List_fromArray(
							[
								A2($elm$json$Json$Decode$field, 'damage', $elm$json$Json$Decode$string),
								$elm$json$Json$Decode$succeed('')
							]))))),
		$elm$json$Json$Decode$oneOf(
			_List_fromArray(
				[
					A2(
					$elm$json$Json$Decode$field,
					'abilities',
					$elm$json$Json$Decode$list(
						A3(
							$elm$json$Json$Decode$map2,
							F2(
								function (n, t) {
									return {name: n, text: t};
								}),
							A2($elm$json$Json$Decode$field, 'name', $elm$json$Json$Decode$string),
							A2($elm$json$Json$Decode$field, 'text', $elm$json$Json$Decode$string)))),
					$elm$json$Json$Decode$succeed(_List_Nil)
				])),
		$elm$json$Json$Decode$oneOf(
			_List_fromArray(
				[
					A2(
					$elm$json$Json$Decode$field,
					'rule',
					$elm$json$Json$Decode$nullable($elm$json$Json$Decode$string)),
					$elm$json$Json$Decode$succeed($elm$core$Maybe$Nothing)
				]))));
var $elm$json$Json$Decode$map6 = _Json_map6;
var $author$project$Situation$fromDescription = function (description) {
	var ref = function (name) {
		return {id: 'name:' + name, name: name};
	};
	var or = F3(
		function (name, decoder, fallback) {
			return $elm$json$Json$Decode$oneOf(
				_List_fromArray(
					[
						A2($elm$json$Json$Decode$field, name, decoder),
						$elm$json$Json$Decode$succeed(fallback)
					]));
		});
	var optionalField = F2(
		function (name, decoder) {
			return $elm$core$Result$toMaybe(
				A2(
					$elm$json$Json$Decode$decodeValue,
					A2($elm$json$Json$Decode$field, name, decoder),
					description));
		});
	var field = F3(
		function (name, decoder, fallback) {
			return A2(
				$elm$core$Result$withDefault,
				fallback,
				A2(
					$elm$json$Json$Decode$decodeValue,
					A2($elm$json$Json$Decode$field, name, decoder),
					description));
		});
	var counted = A3(
		$elm$json$Json$Decode$map2,
		$elm$core$Tuple$pair,
		A2($elm$json$Json$Decode$field, 'card', $elm$json$Json$Decode$string),
		$elm$json$Json$Decode$oneOf(
			_List_fromArray(
				[
					A2($elm$json$Json$Decode$field, 'count', $elm$json$Json$Decode$int),
					$elm$json$Json$Decode$succeed(1)
				])));
	var pokemon = A7(
		$elm$json$Json$Decode$map6,
		F6(
			function (card, attached, damage, evolvedFrom, conditions, fresh) {
				return {attached: attached, card: card, conditions: conditions, damage: damage, evolvedFrom: evolvedFrom, fresh: fresh};
			}),
		A2($elm$json$Json$Decode$field, 'card', $elm$json$Json$Decode$string),
		A3(
			or,
			'attached',
			$elm$json$Json$Decode$list(counted),
			_List_Nil),
		A3(or, 'damage', $elm$json$Json$Decode$int, 0),
		A3(
			or,
			'evolvedFrom',
			$elm$json$Json$Decode$list($elm$json$Json$Decode$string),
			_List_Nil),
		A3(
			or,
			'conditions',
			$elm$json$Json$Decode$list($elm$json$Json$Decode$string),
			_List_Nil),
		A3(or, 'cameThisTurn', $elm$json$Json$Decode$bool, false));
	var cardsOf = function (name) {
		return A2(
			$elm$core$List$concatMap,
			function (_v6) {
				var card = _v6.a;
				var count = _v6.b;
				return A2(
					$elm$core$List$repeat,
					A2($elm$core$Basics$max, 1, count),
					ref(card));
			},
			A3(
				field,
				name,
				$elm$json$Json$Decode$list(counted),
				_List_Nil));
	};
	var build = function (_v5) {
		var i = _v5.a;
		var p = _v5.b;
		return {
			attached: A2(
				$elm$core$List$concatMap,
				function (_v4) {
					var c = _v4.a;
					var n = _v4.b;
					return A2(
						$elm$core$List$repeat,
						A2($elm$core$Basics$max, 1, n),
						ref(c));
				},
				p.attached),
			card: ref(p.card),
			conditions: p.conditions,
			damage: p.damage,
			evolvedFrom: A2($elm$core$List$map, ref, p.evolvedFrom),
			instance: i + 1
		};
	};
	var boolParam = function (name) {
		return A3(field, name, $elm$json$Json$Decode$bool, false);
	};
	var bench = A3(
		field,
		'bench',
		$elm$json$Json$Decode$list(pokemon),
		_List_Nil);
	var active = A3(
		field,
		'active',
		$elm$json$Json$Decode$nullable(pokemon),
		$elm$core$Maybe$Nothing);
	var mine = {
		active: A2(
			$elm$core$Maybe$map,
			function (p) {
				return build(
					_Utils_Tuple2(0, p));
			},
			active),
		bench: A2(
			$elm$core$List$indexedMap,
			F2(
				function (i, p) {
					return build(
						_Utils_Tuple2(
							i + $elm$core$List$length(
								A2(
									$elm$core$List$filterMap,
									$elm$core$Basics$identity,
									_List_fromArray(
										[active]))),
							p));
				}),
			bench),
		buried: 0,
		deck: A3(field, 'deckSize', $elm$json$Json$Decode$int, 0),
		discard: cardsOf('discard'),
		discardCount: $elm$core$List$length(
			cardsOf('discard')),
		hand: {
			known: cardsOf('hand'),
			unknown: A3(field, 'handUnknown', $elm$json$Json$Decode$int, 0)
		},
		player: 'you',
		prizesLeft: A3(field, 'prizesLeft', $elm$json$Json$Decode$int, 6),
		prizesTaken: _List_Nil
	};
	var theirs = _Utils_update(
		mine,
		{
			active: $elm$core$Maybe$Nothing,
			bench: _List_Nil,
			discard: _List_Nil,
			discardCount: 0,
			hand: {known: _List_Nil, unknown: 0},
			player: 'opponent'
		});
	var specs = A2(
		$elm$core$List$indexedMap,
		$elm$core$Tuple$pair,
		_Utils_ap(
			A2(
				$elm$core$List$filterMap,
				$elm$core$Basics$identity,
				_List_fromArray(
					[active])),
			bench));
	var evolved = A2(
		$elm$core$List$map,
		function (_v3) {
			var i = _v3.a;
			return i + 1;
		},
		A2(
			$elm$core$List$filter,
			function (_v2) {
				var p = _v2.b;
				return (!$elm$core$List$isEmpty(p.evolvedFrom)) && p.fresh;
			},
			specs));
	return {
		position: {
			blue: theirs,
			red: mine,
			stadium: A2(
				$elm$core$Maybe$map,
				function (name) {
					return {
						card: ref(name),
						otherHalves: _List_Nil,
						player: 'you'
					};
				},
				A2(optionalField, 'stadium', $elm$json$Json$Decode$string))
		},
		turn: {
			attacked: false,
			energyAttached: A3(field, 'energyAttached', $elm$json$Json$Decode$bool, false),
			evolved: evolved,
			firstPlayer: A3(field, 'goingFirst', $elm$json$Json$Decode$bool, true) ? 'you' : 'opponent',
			inPlayAtStart: A2(
				$elm$core$List$map,
				function (_v1) {
					var i = _v1.a;
					return i + 1;
				},
				A2(
					$elm$core$List$filter,
					function (_v0) {
						var p = _v0.b;
						return !p.fresh;
					},
					specs)),
			number: A3(field, 'turnNumber', $elm$json$Json$Decode$int, 3),
			player: 'you',
			retreated: A3(field, 'retreated', $elm$json$Json$Decode$bool, false),
			stadiumPlayed: A3(field, 'stadiumPlayed', $elm$json$Json$Decode$bool, false),
			supporterPlayed: A3(field, 'supporterPlayed', $elm$json$Json$Decode$bool, false)
		}
	};
};
var $author$project$LegalActions$Certain = {$: 'Certain'};
var $author$project$LegalActions$CheckCardText = {$: 'CheckCardText'};
var $author$project$LegalActions$canonicalType = function (name) {
	var _v0 = $elm$core$String$toLower(name);
	switch (_v0) {
		case 'dark':
			return 'Darkness';
		case 'darkness':
			return 'Darkness';
		case 'steel':
			return 'Metal';
		case 'electric':
			return 'Lightning';
		default:
			return name;
	}
};
var $author$project$LegalActions$energyType = function (name) {
	var lower = function (n) {
		return A2($elm$core$String$endsWith, ' Energy', n) ? A2($elm$core$String$dropRight, 7, n) : n;
	}(
		function (n) {
			return A2($elm$core$String$startsWith, 'Basic ', n) ? A2($elm$core$String$dropLeft, 6, n) : n;
		}(
			$elm$core$String$trim(name)));
	return $author$project$LegalActions$canonicalType(lower);
};
var $author$project$LegalActions$unique = function (items) {
	return A3(
		$elm$core$List$foldl,
		F2(
			function (i, acc) {
				return A2($elm$core$List$member, i, acc) ? acc : _Utils_ap(
					acc,
					_List_fromArray(
						[i]));
			}),
		_List_Nil,
		items);
};
var $author$project$LegalActions$canPay = F3(
	function (factsOf, attached, rawCost) {
		var energies = A2(
			$elm$core$List$filterMap,
			function (c) {
				return A2(
					$elm$core$Maybe$andThen,
					function (f) {
						return (f.category === 'energy') ? $elm$core$Maybe$Just(
							_Utils_Tuple2(c, f)) : $elm$core$Maybe$Nothing;
					},
					factsOf(c));
			},
			attached);
		var cost = A2($elm$core$List$map, $author$project$LegalActions$canonicalType, rawCost);
		var need = function (type_) {
			return $elm$core$List$length(
				A2(
					$elm$core$List$filter,
					function (t) {
						return _Utils_eq(t, type_);
					},
					cost));
		};
		var typed = $author$project$LegalActions$unique(
			A2(
				$elm$core$List$filter,
				function (t) {
					return t !== 'Colorless';
				},
				cost));
		var basics = A2(
			$elm$core$List$map,
			function (_v1) {
				var c = _v1.a;
				return $author$project$LegalActions$energyType(c.name);
			},
			A2(
				$elm$core$List$filter,
				function (_v0) {
					var f = _v0.b;
					return A2($elm$core$List$member, 'Basic Energy', f.subtypes);
				},
				energies));
		var have = function (type_) {
			return $elm$core$List$length(
				A2(
					$elm$core$List$filter,
					function (t) {
						return _Utils_eq(t, type_);
					},
					basics));
		};
		var deficit = $elm$core$List$sum(
			A2(
				$elm$core$List$map,
				function (t) {
					return A2(
						$elm$core$Basics$max,
						0,
						need(t) - have(t));
				},
				typed));
		var spare = $elm$core$List$length(basics) - $elm$core$List$sum(
			A2(
				$elm$core$List$map,
				function (t) {
					return A2(
						$elm$core$Basics$min,
						need(t),
						have(t));
				},
				typed));
		var remaining = deficit + A2(
			$elm$core$Basics$max,
			0,
			need('Colorless') - spare);
		var specials = $elm$core$List$length(energies) - $elm$core$List$length(basics);
		return (!remaining) ? $elm$core$Maybe$Just($author$project$LegalActions$Certain) : (((specials > 0) && (_Utils_cmp(remaining, 2 * specials) < 1)) ? $elm$core$Maybe$Just($author$project$LegalActions$CheckCardText) : $elm$core$Maybe$Nothing);
	});
var $author$project$LegalActions$hasAny = F2(
	function (wanted, have) {
		return A2(
			$elm$core$List$any,
			function (w) {
				return A2($elm$core$List$member, w, have);
			},
			wanted);
	});
var $elm$core$String$contains = _String_contains;
var $author$project$LegalActions$mentionsFirstTurn = function (f) {
	var text = $elm$core$String$toLower(
		A2($elm$core$Maybe$withDefault, '', f.rule));
	return A2(
		$elm$core$List$any,
		function (phrase) {
			return A2($elm$core$String$contains, phrase, text);
		},
		_List_fromArray(
			['first turn', 'going first', 'go first', 'goes first']));
};
var $author$project$LegalActions$legalActions = F3(
	function (facts, turn, position) {
		var target = function (_v24) {
			var ref = _v24.a;
			var p = _v24.b;
			return {name: p.card.name, ref: ref};
		};
		var pass = _List_fromArray(
			[
				{card: $elm$core$Maybe$Nothing, certainty: $author$project$LegalActions$Certain, kind: 'pass', targets: _List_Nil, text: 'End the turn'}
			]);
		var isRecorder = _Utils_eq(turn.player, position.red.player);
		var side = isRecorder ? position.red : position.blue;
		var pokemon = $author$project$Position$listPokemon(side);
		var unknownHand = side.hand.unknown > 0;
		var isFirstTurn = turn.number <= 2;
		var isFirstPlayersFirstTurn = turn.number === 1;
		var has = F2(
			function (subtype, f) {
				return A2($elm$core$List$member, subtype, f.subtypes);
			});
		var hand = A3(
			$elm$core$List$foldl,
			F2(
				function (c, acc) {
					return A2(
						$elm$core$List$any,
						function (k) {
							return _Utils_eq(k.name, c.name);
						},
						acc) ? acc : _Utils_ap(
						acc,
						_List_fromArray(
							[c]));
				}),
			_List_Nil,
			side.hand.known);
		var factsOf = function (card) {
			return A2($elm$core$Dict$get, card.id, facts);
		};
		var handOf = function (test) {
			return A2(
				$elm$core$List$filterMap,
				function (c) {
					return A2(
						$elm$core$Maybe$andThen,
						function (f) {
							return test(f) ? $elm$core$Maybe$Just(
								_Utils_Tuple2(c, f)) : $elm$core$Maybe$Nothing;
						},
						factsOf(c));
				},
				hand);
		};
		var items = handOf(
			has('Item'));
		var playItems = A2(
			$elm$core$List$map,
			function (_v23) {
				var c = _v23.a;
				return {
					card: $elm$core$Maybe$Just(c.name),
					certainty: $author$project$LegalActions$Certain,
					kind: 'item',
					targets: _List_Nil,
					text: 'Play ' + (c.name + ' (Item; its text may need a target)')
				};
			},
			items);
		var stadiums = handOf(
			has('Stadium'));
		var playStadiums = turn.stadiumPlayed ? _List_Nil : A2(
			$elm$core$List$map,
			function (_v22) {
				var c = _v22.a;
				return {
					card: $elm$core$Maybe$Just(c.name),
					certainty: $author$project$LegalActions$Certain,
					kind: 'stadium',
					targets: _List_Nil,
					text: 'Play ' + (c.name + ' (Stadium, once per turn)')
				};
			},
			A2(
				$elm$core$List$filter,
				function (_v21) {
					var c = _v21.a;
					return A2(
						$elm$core$Maybe$withDefault,
						true,
						A2(
							$elm$core$Maybe$map,
							function (st) {
								return !_Utils_eq(st.card.name, c.name);
							},
							position.stadium));
				},
				stadiums));
		var supporters = handOf(
			has('Supporter'));
		var playSupporters = turn.supporterPlayed ? _List_Nil : (isFirstPlayersFirstTurn ? A2(
			$elm$core$List$map,
			function (_v19) {
				var c = _v19.a;
				var f = _v19.b;
				return {
					card: $elm$core$Maybe$Just(c.name),
					certainty: $author$project$LegalActions$CheckCardText,
					kind: 'supporter',
					targets: _List_Nil,
					text: 'Play ' + (c.name + (' (Supporter; its text mentions the first turn: ' + (A2($elm$core$Maybe$withDefault, '', f.rule) + ')')))
				};
			},
			A2(
				$elm$core$List$filter,
				function (_v18) {
					var f = _v18.b;
					return $author$project$LegalActions$mentionsFirstTurn(f);
				},
				supporters)) : A2(
			$elm$core$List$map,
			function (_v20) {
				var c = _v20.a;
				return {
					card: $elm$core$Maybe$Just(c.name),
					certainty: $author$project$LegalActions$Certain,
					kind: 'supporter',
					targets: _List_Nil,
					text: 'Play ' + (c.name + ' (Supporter, once per turn)')
				};
			},
			supporters));
		var tools = handOf(
			has('Tool'));
		var holdsTool = function (_v17) {
			var p = _v17.b;
			return A2(
				$elm$core$List$any,
				function (c) {
					return A2(
						$elm$core$Maybe$withDefault,
						false,
						A2(
							$elm$core$Maybe$map,
							has('Tool'),
							factsOf(c)));
				},
				p.attached);
		};
		var playTools = A2(
			$elm$core$List$filterMap,
			function (_v15) {
				var c = _v15.a;
				var _v16 = A2(
					$elm$core$List$map,
					target,
					A2(
						$elm$core$List$filter,
						A2($elm$core$Basics$composeR, holdsTool, $elm$core$Basics$not),
						pokemon));
				if (!_v16.b) {
					return $elm$core$Maybe$Nothing;
				} else {
					var targets = _v16;
					return $elm$core$Maybe$Just(
						{
							card: $elm$core$Maybe$Just(c.name),
							certainty: $author$project$LegalActions$Certain,
							kind: 'tool',
							targets: targets,
							text: 'Attach ' + (c.name + ' (Pokémon Tool, one per Pokémon)')
						});
				}
			},
			tools);
		var notes = A2(
			$elm$core$List$filterMap,
			$elm$core$Basics$identity,
			_List_fromArray(
				[
					unknownHand ? $elm$core$Maybe$Just(
					side.player + ('\'s hand has ' + ($elm$core$String$fromInt(side.hand.unknown) + ' card(s) the log does not show: options that need one of those are not listed (the known cards of the hand are used).'))) : $elm$core$Maybe$Nothing,
					isFirstPlayersFirstTurn ? $elm$core$Maybe$Just('First player\'s first turn: no Supporter, no attack, no evolving.') : (isFirstTurn ? $elm$core$Maybe$Just('A player\'s first turn: no evolving.') : $elm$core$Maybe$Nothing),
					A2(
					$elm$core$List$any,
					function (c) {
						return _Utils_eq(
							factsOf(c),
							$elm$core$Maybe$Nothing);
					},
					side.hand.known) ? $elm$core$Maybe$Just(
					'No card data for: ' + (A2(
						$elm$core$String$join,
						', ',
						A2(
							$elm$core$List$map,
							function ($) {
								return $.name;
							},
							A2(
								$elm$core$List$filter,
								function (c) {
									return _Utils_eq(
										factsOf(c),
										$elm$core$Maybe$Nothing);
								},
								side.hand.known))) + ' (not listed).')) : $elm$core$Maybe$Nothing,
					$elm$core$Maybe$Just('Options marked check-card-text depend on card text, which is quoted, not executed (Abilities are listed with their text). Not covered: Rare Candy and other effects that change these rules, cost reductions (Energy for attacks), and what an Item or Supporter needs.')
				]));
		var retreat = function () {
			var _v12 = side.active;
			if (_v12.$ === 'Just') {
				var active = _v12.a;
				if (turn.retreated || ($elm$core$List$isEmpty(side.bench) || A2(
					$author$project$LegalActions$hasAny,
					_List_fromArray(
						['Asleep', 'Paralyzed']),
					active.conditions))) {
					return _List_Nil;
				} else {
					var _v13 = A2($elm$core$Dict$get, active.card.id, facts);
					if (_v13.$ === 'Just') {
						var f = _v13.a;
						var option = F2(
							function (certainty, text) {
								return _List_fromArray(
									[
										{
										card: $elm$core$Maybe$Just(active.card.name),
										certainty: certainty,
										kind: 'retreat',
										targets: A2(
											$elm$core$List$indexedMap,
											F2(
												function (i, p) {
													return {
														name: p.card.name,
														ref: 'bench ' + $elm$core$String$fromInt(i + 1)
													};
												}),
											side.bench),
										text: text
									}
									]);
							});
						var cost = $elm$core$String$fromInt(
							$elm$core$List$length(f.retreatCost));
						var _v14 = A3($author$project$LegalActions$canPay, factsOf, active.attached, f.retreatCost);
						if (_v14.$ === 'Just') {
							var certainty = _v14.a;
							return A2(option, certainty, 'Retreat ' + (active.card.name + (' (cost ' + (cost + ')'))));
						} else {
							return A2(option, $author$project$LegalActions$CheckCardText, 'Retreat ' + (active.card.name + (' (cost ' + (cost + ', not enough Energy attached: only if a card effect lowers the cost)'))));
						}
					} else {
						return _List_Nil;
					}
				}
			} else {
				return _List_Nil;
			}
		}();
		var evolutions = handOf(
			function (f) {
				return (f.category === 'pokemon') && (!_Utils_eq(f.evolvesFrom, $elm$core$Maybe$Nothing));
			});
		var evolve = isFirstTurn ? _List_Nil : A2(
			$elm$core$List$filterMap,
			function (_v9) {
				var c = _v9.a;
				var f = _v9.b;
				var named = A2(
					$elm$core$List$filter,
					function (_v11) {
						var p = _v11.b;
						return _Utils_eq(
							$elm$core$Maybe$Just(p.card.name),
							f.evolvesFrom);
					},
					pokemon);
				var allowed = function (_v10) {
					var p = _v10.b;
					return A2($elm$core$List$member, p.instance, turn.inPlayAtStart) && (!A2($elm$core$List$member, p.instance, turn.evolved));
				};
				var restricted = A2(
					$elm$core$List$map,
					target,
					A2(
						$elm$core$List$filter,
						A2($elm$core$Basics$composeR, allowed, $elm$core$Basics$not),
						named));
				var targets = A2(
					$elm$core$List$map,
					target,
					A2($elm$core$List$filter, allowed, named));
				return (!$elm$core$List$isEmpty(targets)) ? $elm$core$Maybe$Just(
					{
						card: $elm$core$Maybe$Just(c.name),
						certainty: $author$project$LegalActions$Certain,
						kind: 'evolve',
						targets: targets,
						text: 'Evolve into ' + c.name
					}) : ((!$elm$core$List$isEmpty(restricted)) ? $elm$core$Maybe$Just(
					{
						card: $elm$core$Maybe$Just(c.name),
						certainty: $author$project$LegalActions$CheckCardText,
						kind: 'evolve',
						targets: restricted,
						text: 'Evolve into ' + (c.name + ' (this Pokémon came into play or evolved this turn: only if a card effect allows it)')
					}) : $elm$core$Maybe$Nothing);
			},
			evolutions);
		var energy = handOf(
			function (f) {
				return f.category === 'energy';
			});
		var effects = function () {
			var quoted = function (c) {
				return A2(
					$elm$core$Maybe$withDefault,
					'',
					A2(
						$elm$core$Maybe$andThen,
						function ($) {
							return $.rule;
						},
						factsOf(c)));
			};
			var fromTool = function (_v8) {
				var ref = _v8.a;
				var p = _v8.b;
				return A2(
					$elm$core$List$map,
					function (c) {
						return {
							card: $elm$core$Maybe$Just(c.name),
							certainty: $author$project$LegalActions$CheckCardText,
							kind: 'effect',
							targets: _List_Nil,
							text: c.name + (' on ' + (ref + (' (' + (p.card.name + (') may add an attack, Ability or effect: ' + quoted(c))))))
						};
					},
					A2(
						$elm$core$List$filter,
						function (c) {
							return A2(
								$elm$core$Maybe$withDefault,
								false,
								A2(
									$elm$core$Maybe$map,
									function (f) {
										return A2($elm$core$List$member, 'Tool', f.subtypes) || A2($elm$core$List$member, 'Special Energy', f.subtypes);
									},
									factsOf(c)));
						},
						p.attached));
			};
			var fromStadium = function () {
				var _v7 = position.stadium;
				if (_v7.$ === 'Just') {
					var st = _v7.a;
					return _List_fromArray(
						[
							{
							card: $elm$core$Maybe$Just(st.card.name),
							certainty: $author$project$LegalActions$CheckCardText,
							kind: 'effect',
							targets: _List_Nil,
							text: 'Stadium ' + (st.card.name + (' may add an effect: ' + quoted(st.card)))
						}
						]);
				} else {
					return _List_Nil;
				}
			}();
			return _Utils_ap(
				A2($elm$core$List$concatMap, fromTool, pokemon),
				fromStadium);
		}();
		var bench = handOf(
			function (f) {
				return (f.category === 'pokemon') && _Utils_eq(f.evolvesFrom, $elm$core$Maybe$Nothing);
			});
		var benchOptions = function () {
			var full = $elm$core$List$length(side.bench) >= 5;
			var certainty = (!full) ? $elm$core$Maybe$Just($author$project$LegalActions$Certain) : ((!_Utils_eq(position.stadium, $elm$core$Maybe$Nothing)) ? $elm$core$Maybe$Just($author$project$LegalActions$CheckCardText) : $elm$core$Maybe$Nothing);
			if (certainty.$ === 'Nothing') {
				return _List_Nil;
			} else {
				var c = certainty.a;
				return A2(
					$elm$core$List$map,
					function (_v6) {
						var card_ = _v6.a;
						return {
							card: $elm$core$Maybe$Just(card_.name),
							certainty: c,
							kind: 'bench',
							targets: _List_Nil,
							text: 'Put ' + (card_.name + (' on the Bench (' + ($elm$core$String$fromInt(
								$elm$core$List$length(side.bench)) + ('/5' + ((full ? ', full: only if the Stadium in play allows more' : '') + ')')))))
						};
					},
					bench);
			}
		}();
		var attack = function () {
			var _v3 = side.active;
			if (_v3.$ === 'Just') {
				var active = _v3.a;
				return (isFirstPlayersFirstTurn || (turn.attacked || A2(
					$author$project$LegalActions$hasAny,
					_List_fromArray(
						['Asleep', 'Paralyzed']),
					active.conditions))) ? _List_Nil : A2(
					$elm$core$List$filterMap,
					function (a) {
						var describe = function (note) {
							return active.card.name + (' attacks with ' + (a.name + (' [' + (A2($elm$core$String$join, ' ', a.cost) + (']' + (((a.damage === '') ? '' : (' ' + a.damage)) + note))))));
						};
						return $elm$core$Maybe$Just(
							function () {
								var _v4 = A3($author$project$LegalActions$canPay, factsOf, active.attached, a.cost);
								if (_v4.$ === 'Just') {
									var certainty = _v4.a;
									return {
										card: $elm$core$Maybe$Just(a.name),
										certainty: certainty,
										kind: 'attack',
										targets: _List_Nil,
										text: describe('')
									};
								} else {
									return {
										card: $elm$core$Maybe$Just(a.name),
										certainty: $author$project$LegalActions$CheckCardText,
										kind: 'attack',
										targets: _List_Nil,
										text: describe(' (Energy attached does not pay the cost: only if a card effect lowers it)')
									};
								}
							}());
					},
					A2(
						$elm$core$Maybe$withDefault,
						_List_Nil,
						A2(
							$elm$core$Maybe$map,
							function ($) {
								return $.attacks;
							},
							A2($elm$core$Dict$get, active.card.id, facts))));
			} else {
				return _List_Nil;
			}
		}();
		var attach = turn.energyAttached ? _List_Nil : A2(
			$elm$core$List$map,
			function (_v2) {
				var c = _v2.a;
				return {
					card: $elm$core$Maybe$Just(c.name),
					certainty: $author$project$LegalActions$Certain,
					kind: 'attach',
					targets: A2($elm$core$List$map, target, pokemon),
					text: 'Attach ' + (c.name + ' (once per turn)')
				};
			},
			energy);
		var abilities = function () {
			var from = F2(
				function (place, _v1) {
					var card = _v1.a;
					var f = _v1.b;
					return A2(
						$elm$core$List$map,
						function (a) {
							return {
								card: $elm$core$Maybe$Just(a.name),
								certainty: $author$project$LegalActions$CheckCardText,
								kind: 'ability',
								targets: _List_Nil,
								text: 'Ability ' + (a.name + (' of ' + (card.name + (' (' + (place + ('): ' + a.text))))))
							};
						},
						f.abilities);
				});
			var inHand = $elm$core$List$concat(
				A2(
					$elm$core$List$filterMap,
					function (c) {
						return A2(
							$elm$core$Maybe$andThen,
							function (f) {
								return (f.category === 'pokemon') ? $elm$core$Maybe$Just(
									A2(
										from,
										'in hand',
										_Utils_Tuple2(c, f))) : $elm$core$Maybe$Nothing;
							},
							factsOf(c));
					},
					hand));
			var inPlay = $elm$core$List$concat(
				A2(
					$elm$core$List$filterMap,
					function (_v0) {
						var ref = _v0.a;
						var p = _v0.b;
						return A2(
							$elm$core$Maybe$map,
							function (f) {
								return A2(
									from,
									ref,
									_Utils_Tuple2(p.card, f));
							},
							factsOf(p.card));
					},
					pokemon));
			return _Utils_ap(inPlay, inHand);
		}();
		return {
			notes: notes,
			options: $elm$core$List$concat(
				_List_fromArray(
					[attach, benchOptions, evolve, retreat, attack, playItems, playSupporters, playTools, playStadiums, abilities, effects, pass]))
		};
	});
var $author$project$StateExport$uniqueCards = function (cards) {
	return $elm$core$List$reverse(
		A3(
			$elm$core$List$foldl,
			F2(
				function (card, _v0) {
					var seen = _v0.a;
					var acc = _v0.b;
					return A2($elm$core$List$member, card.id, seen) ? _Utils_Tuple2(seen, acc) : _Utils_Tuple2(
						A2($elm$core$List$cons, card.id, seen),
						A2($elm$core$List$cons, card, acc));
				}),
			_Utils_Tuple2(_List_Nil, _List_Nil),
			cards).b);
};
var $author$project$StateExport$legalFree = function (req) {
	var scene = $author$project$Situation$fromDescription(req.params);
	var asked = A2(
		$elm$json$Json$Decode$decodeValue,
		A2($elm$json$Json$Decode$field, 'cards', $author$project$LegalActions$factsDecoder),
		req.params);
	if (asked.$ === 'Err') {
		return $elm$core$Result$Ok(
			$elm$json$Json$Encode$object(
				_List_fromArray(
					[
						_Utils_Tuple2(
						'needCards',
						A2(
							$elm$json$Json$Encode$list,
							$author$project$StateExport$encodeCard,
							$author$project$StateExport$uniqueCards(
								$author$project$Position$cardRefs(scene.position))))
					])));
	} else {
		var facts = asked.a;
		var result = A3($author$project$LegalActions$legalActions, facts, scene.turn, scene.position);
		return $elm$core$Result$Ok(
			$elm$json$Json$Encode$object(
				_List_fromArray(
					[
						_Utils_Tuple2(
						'options',
						A2($elm$json$Json$Encode$list, $author$project$LegalActions$encodeOption, result.options)),
						_Utils_Tuple2(
						'notes',
						A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, result.notes))
					])));
	}
};
var $author$project$Odds$choose = F2(
	function (n, k) {
		if ((k < 0) || (_Utils_cmp(k, n) > 0)) {
			return 0;
		} else {
			var small = A2($elm$core$Basics$min, k, n - k);
			return A3(
				$elm$core$List$foldl,
				F2(
					function (i, result) {
						return (result * ((n - small) + i)) / i;
					}),
				1,
				A2(
					$elm$core$List$map,
					$elm$core$Basics$toFloat,
					A2(
						$elm$core$List$range,
						1,
						$elm$core$Basics$round(small))));
		}
	});
var $author$project$Odds$pmf = F4(
	function (m, wanted, n, k) {
		return (A2($author$project$Odds$choose, wanted, k) * A2($author$project$Odds$choose, m - wanted, n - k)) / A2($author$project$Odds$choose, m, n);
	});
var $author$project$Odds$oddsFor = F4(
	function (poolSize, copies, draws, prizes) {
		var wanted = copies;
		var m = poolSize;
		var forDraws = function (n) {
			var drawn = A2($elm$core$Basics$min, n, poolSize);
			return $elm$json$Json$Encode$object(
				_List_fromArray(
					[
						_Utils_Tuple2(
						'draws',
						$elm$json$Json$Encode$int(n)),
						_Utils_Tuple2(
						'atLeastOne',
						$elm$json$Json$Encode$float(
							$author$project$Odds$round4(
								1 - A4($author$project$Odds$pmf, m, wanted, drawn, 0)))),
						_Utils_Tuple2(
						'exactly',
						$elm$json$Json$Encode$object(
							A2(
								$elm$core$List$map,
								function (k) {
									return _Utils_Tuple2(
										$elm$core$String$fromInt(k),
										$elm$json$Json$Encode$float(
											$author$project$Odds$round4(
												A4($author$project$Odds$pmf, m, wanted, drawn, k))));
								},
								A2(
									$elm$core$List$range,
									0,
									A2(
										$elm$core$Basics$min,
										copies,
										A2($elm$core$Basics$min, drawn, 6)))))),
						_Utils_Tuple2(
						'expectedCopies',
						$elm$json$Json$Encode$float(
							$author$project$Odds$round4((drawn * wanted) / m)))
					]));
		};
		return _Utils_ap(
			_List_fromArray(
				[
					_Utils_Tuple2(
					'copiesUnseen',
					$elm$json$Json$Encode$int(copies)),
					_Utils_Tuple2(
					'byDraws',
					A2($elm$json$Json$Encode$list, forDraws, draws))
				]),
			((prizes > 0) && (copies > 0)) ? _List_fromArray(
				[
					_Utils_Tuple2(
					'prizes',
					$elm$json$Json$Encode$object(
						_List_fromArray(
							[
								_Utils_Tuple2(
								'atLeastOneInPrizes',
								$elm$json$Json$Encode$float(
									$author$project$Odds$round4(
										1 - (A2($author$project$Odds$choose, m - wanted, prizes) / A2($author$project$Odds$choose, m, prizes))))),
								_Utils_Tuple2(
								'allCopiesInPrizes',
								$elm$json$Json$Encode$float(
									$author$project$Odds$round4(
										A2($author$project$Odds$choose, prizes, wanted) / A2($author$project$Odds$choose, m, wanted))))
							])))
				]) : _List_Nil);
	});
var $author$project$Odds$drawOdds = function (input) {
	var _v0 = $author$project$Odds$poolOf(input);
	var deck = _v0.deck;
	var side = _v0.side;
	var seen = _v0.seen;
	var unseen = _v0.unseen;
	var deckCount = _v0.deckCount;
	var prizes = _v0.prizes;
	var hiddenHand = _v0.hiddenHand;
	var pool = _v0.pool;
	var warnings = _v0.warnings;
	var resultFor = function (target) {
		var wanted = A2(
			$elm$core$List$filter,
			function (t) {
				return t !== '';
			},
			A2(
				$elm$core$List$map,
				$elm$core$String$trim,
				A2($elm$core$String$split, '|', target)));
		var _v1 = A3(
			$elm$core$List$foldl,
			F2(
				function (name, _v2) {
					var listed = _v2.a;
					var unseenCopies = _v2.b;
					var unknown = _v2.c;
					var key = $author$project$Odds$nameKey(name);
					var _v3 = $elm$core$List$head(
						A2(
							$elm$core$List$filter,
							function (c) {
								return _Utils_eq(
									$author$project$Odds$nameKey(c.name),
									key);
							},
							deck.cards));
					if (_v3.$ === 'Nothing') {
						return _Utils_Tuple3(
							listed,
							unseenCopies,
							_Utils_ap(
								unknown,
								_List_fromArray(
									[name])));
					} else {
						var card = _v3.a;
						return _Utils_Tuple3(
							listed + card.count,
							unseenCopies + A2(
								$elm$core$Maybe$withDefault,
								0,
								A2($elm$core$Dict$get, key, unseen)),
							unknown);
					}
				}),
			_Utils_Tuple3(0, 0, _List_Nil),
			wanted);
		var inList = _v1.a;
		var copiesUnseen = _v1.b;
		var unknownNames = _v1.c;
		return _Utils_Tuple2(
			target,
			$elm$json$Json$Encode$object(
				A2(
					$elm$core$List$cons,
					_Utils_Tuple2(
						'copiesInDeckList',
						$elm$json$Json$Encode$int(inList)),
					_Utils_ap(
						A4(
							$author$project$Odds$oddsFor,
							pool,
							A2($elm$core$Basics$min, copiesUnseen, pool),
							input.draws,
							prizes),
						$elm$core$List$isEmpty(unknownNames) ? _List_Nil : _List_fromArray(
							[
								_Utils_Tuple2(
								'notInDecklist',
								A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, unknownNames))
							])))));
	};
	return $elm$core$List$isEmpty(deck.cards) ? $elm$core$Result$Err('The decklist has no card lines (expected lines like `4 Boss\'s Orders`).') : $elm$core$Result$Ok(
		_Utils_ap(
			_List_fromArray(
				[
					_Utils_Tuple2(
					'player',
					$elm$json$Json$Encode$string(side.player)),
					_Utils_Tuple2(
					'pool',
					$elm$json$Json$Encode$object(
						_List_fromArray(
							[
								_Utils_Tuple2(
								'size',
								$elm$json$Json$Encode$int(pool)),
								_Utils_Tuple2(
								'deck',
								$elm$json$Json$Encode$int(deckCount)),
								_Utils_Tuple2(
								'prizes',
								$elm$json$Json$Encode$int(prizes)),
								_Utils_Tuple2(
								'hiddenHand',
								$elm$json$Json$Encode$int(hiddenHand)),
								_Utils_Tuple2(
								'handKnown',
								$elm$json$Json$Encode$int(
									$elm$core$List$length(side.hand.known)))
							]))),
					_Utils_Tuple2(
					'seenCardCount',
					$elm$json$Json$Encode$int(
						$elm$core$List$length(seen))),
					_Utils_Tuple2(
					'results',
					$elm$json$Json$Encode$object(
						A2($elm$core$List$map, resultFor, input.targets)))
				]),
			_Utils_ap(
				$elm$core$List$isEmpty(warnings) ? _List_Nil : _List_fromArray(
					[
						_Utils_Tuple2(
						'warnings',
						A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, warnings))
					]),
				_List_fromArray(
					[
						_Utils_Tuple2(
						'method',
						$elm$json$Json$Encode$string('Hypergeometric: the top n cards of the deck are a uniform random n-subset of the unseen pool (deck + prizes + hidden hand). Cards matched by name. Ignores any information from earlier searches or shuffles.'))
					]))));
};
var $author$project$Odds$drawOddsWithFacts = function (input) {
	var field = F2(
		function (name, fields) {
			return A2(
				$elm$core$Maybe$map,
				$elm$core$Tuple$second,
				$elm$core$List$head(
					A2(
						$elm$core$List$filter,
						function (_v8) {
							var k = _v8.a;
							return _Utils_eq(k, name);
						},
						fields)));
		});
	var drawEvent = function (n) {
		return {
			actions: _List_Nil,
			anyDiscards: 0,
			consumes: $elm$core$Maybe$Nothing,
			discards: _List_Nil,
			draw: n,
			label: 'draw ' + $elm$core$String$fromInt(n),
			look: $elm$core$Maybe$Nothing,
			moves: _List_Nil,
			once: false,
			optional: false,
			repeat: 1,
			search: _List_Nil,
			when: _List_Nil
		};
	};
	var exactly = F3(
		function (target, n, k) {
			return $author$project$Odds$chainOdds(
				{
					decklist: input.decklist,
					events: _List_fromArray(
						[
							drawEvent(n)
						]),
					facts: input.facts,
					goals: _List_fromArray(
						[
							{
							atLeast: k,
							atMost: $elm$core$Maybe$Just(k),
							card: target,
							depth: 0,
							zone: 'total'
						}
						]),
					includeHand: false,
					player: input.player,
					position: input.position
				});
		});
	var forDraws = F2(
		function (target, n) {
			return A2(
				$elm$core$Result$map,
				function (runs) {
					var reachable = A2(
						$elm$core$List$filter,
						function (_v7) {
							var r = _v7.b;
							return r.objective > 0;
						},
						runs);
					var p = function (k) {
						return A2(
							$elm$core$Maybe$withDefault,
							0,
							A2(
								$elm$core$Maybe$map,
								function (_v6) {
									var r = _v6.b;
									return r.objective;
								},
								$elm$core$List$head(
									A2(
										$elm$core$List$filter,
										function (_v5) {
											var i = _v5.a;
											return _Utils_eq(i, k);
										},
										runs))));
					};
					return _Utils_Tuple2(
						$elm$json$Json$Encode$object(
							_List_fromArray(
								[
									_Utils_Tuple2(
									'draws',
									$elm$json$Json$Encode$int(n)),
									_Utils_Tuple2(
									'atLeastOne',
									$elm$json$Json$Encode$float(
										$author$project$Odds$round4(
											1 - p(0)))),
									_Utils_Tuple2(
									'exactly',
									$elm$json$Json$Encode$object(
										A2(
											$elm$core$List$map,
											function (_v2) {
												var k = _v2.a;
												var r = _v2.b;
												return _Utils_Tuple2(
													$elm$core$String$fromInt(k),
													$elm$json$Json$Encode$float(
														$author$project$Odds$round4(r.objective)));
											},
											reachable))),
									_Utils_Tuple2(
									'expectedCopies',
									$elm$json$Json$Encode$float(
										$author$project$Odds$round4(
											$elm$core$List$sum(
												A2(
													$elm$core$List$map,
													function (_v3) {
														var k = _v3.a;
														var r = _v3.b;
														return k * r.objective;
													},
													runs)))))
								])),
						A2(
							$elm$core$Maybe$withDefault,
							_List_Nil,
							A2(
								$elm$core$Maybe$map,
								function (_v4) {
									var r = _v4.b;
									return r.fields;
								},
								$elm$core$List$head(runs))));
				},
				A3(
					$elm$core$List$foldr,
					$elm$core$Result$map2($elm$core$List$cons),
					$elm$core$Result$Ok(_List_Nil),
					A2(
						$elm$core$List$map,
						function (k) {
							return A2(
								$elm$core$Result$map,
								function (r) {
									return _Utils_Tuple2(k, r);
								},
								A3(exactly, target, n, k));
						},
						A2($elm$core$List$range, 0, 6))));
		});
	var perTarget = function (target) {
		return A2(
			$elm$core$Result$map,
			function (rows) {
				return _Utils_Tuple3(
					target,
					A2($elm$core$List$map, $elm$core$Tuple$first, rows),
					A2(
						$elm$core$Maybe$withDefault,
						_List_Nil,
						A2(
							$elm$core$Maybe$map,
							$elm$core$Tuple$second,
							$elm$core$List$head(rows))));
			},
			A3(
				$elm$core$List$foldr,
				$elm$core$Result$map2($elm$core$List$cons),
				$elm$core$Result$Ok(_List_Nil),
				A2(
					$elm$core$List$map,
					forDraws(target),
					input.draws)));
	};
	return A2(
		$elm$core$Result$map,
		function (all) {
			var shared = A2(
				$elm$core$Maybe$withDefault,
				_List_Nil,
				A2(
					$elm$core$Maybe$map,
					function (_v1) {
						var f = _v1.c;
						return f;
					},
					$elm$core$List$head(all)));
			return _Utils_ap(
				_Utils_ap(
					_List_fromArray(
						[
							_Utils_Tuple2(
							'player',
							A2(
								$elm$core$Maybe$withDefault,
								$elm$json$Json$Encode$null,
								A2(field, 'player', shared))),
							_Utils_Tuple2(
							'pool',
							A2(
								$elm$core$Maybe$withDefault,
								$elm$json$Json$Encode$null,
								A2(field, 'pool', shared))),
							_Utils_Tuple2(
							'results',
							$elm$json$Json$Encode$object(
								A2(
									$elm$core$List$map,
									function (_v0) {
										var t = _v0.a;
										var rows = _v0.b;
										return _Utils_Tuple2(
											t,
											$elm$json$Json$Encode$object(
												_List_fromArray(
													[
														_Utils_Tuple2(
														'byDraws',
														A2($elm$json$Json$Encode$list, $elm$core$Basics$identity, rows))
													])));
									},
									all)))
						]),
					A2(
						$elm$core$Maybe$withDefault,
						_List_Nil,
						A2(
							$elm$core$Maybe$map,
							function (w) {
								return _List_fromArray(
									[
										_Utils_Tuple2('warnings', w)
									]);
							},
							A2(field, 'warnings', shared)))),
				_List_fromArray(
					[
						_Utils_Tuple2(
						'method',
						$elm$json$Json$Encode$string('Exact, with the facts given (see draw_chain): the next n cards are drawn from the deck as the facts describe it. Expected copies are exact up to 6 copies.'))
					]));
		},
		A3(
			$elm$core$List$foldr,
			$elm$core$Result$map2($elm$core$List$cons),
			$elm$core$Result$Ok(_List_Nil),
			A2($elm$core$List$map, perTarget, input.targets)));
};
var $author$project$Odds$hasFacts = function (f) {
	return (!_Utils_eq(f.prizes, $elm$core$Maybe$Nothing)) || ((!$elm$core$List$isEmpty(
		_Utils_ap(
			f.prized,
			_Utils_ap(f.inDeck, f.copies)))) || ((!$elm$core$List$isEmpty(
		_Utils_ap(
			f.top,
			_Utils_ap(
				f.bottom,
				_Utils_ap(f.notInDeck, f.notPrized))))) || (!$elm$core$List$isEmpty(
		_Utils_ap(
			f.inTop,
			_Utils_ap(
				f.inBottom,
				_Utils_ap(f.notInTop, f.notInBottom)))))));
};
var $author$project$StateExport$odds = F2(
	function (scene, req) {
		return A2(
			$elm$core$Result$andThen,
			function (moment) {
				var facts = $author$project$StateExport$factsOf(req);
				var asked = {
					decklist: A4($author$project$StateExport$param, req, 'decklist', $elm$json$Json$Decode$string, ''),
					draws: A4(
						$author$project$StateExport$param,
						req,
						'draws',
						$elm$json$Json$Decode$list($elm$json$Json$Decode$int),
						_List_fromArray(
							[1, 2, 3, 5, 7, 10])),
					player: A3($author$project$StateExport$optionalParam, req, 'player', $elm$json$Json$Decode$string),
					position: moment.position,
					targets: A4(
						$author$project$StateExport$param,
						req,
						'targets',
						$elm$json$Json$Decode$list($elm$json$Json$Decode$string),
						_List_Nil)
				};
				return A2(
					$elm$core$Result$map,
					function (fields) {
						return $elm$json$Json$Encode$object(
							A2($elm$core$List$cons, moment.positionField, fields));
					},
					$author$project$Odds$hasFacts(facts) ? $author$project$Odds$drawOddsWithFacts(
						{decklist: asked.decklist, draws: asked.draws, facts: facts, player: asked.player, position: asked.position, targets: asked.targets}) : $author$project$Odds$drawOdds(asked));
			},
			scene);
	});
var $author$project$WhatIf$Red = {$: 'Red'};
var $elm$core$Basics$abs = function (n) {
	return (n < 0) ? (-n) : n;
};
var $author$project$WhatIf$norm = function (text) {
	return A2(
		$elm$core$String$join,
		' ',
		$elm$core$String$words(
			$elm$core$String$toLower(text)));
};
var $author$project$WhatIf$conditionName = function (text) {
	var _v0 = $author$project$WhatIf$norm(text);
	switch (_v0) {
		case 'asleep':
			return $elm$core$Maybe$Just('Asleep');
		case 'sleep':
			return $elm$core$Maybe$Just('Asleep');
		case 'confused':
			return $elm$core$Maybe$Just('Confused');
		case 'paralyzed':
			return $elm$core$Maybe$Just('Paralyzed');
		case 'paralysed':
			return $elm$core$Maybe$Just('Paralyzed');
		case 'burned':
			return $elm$core$Maybe$Just('Burned');
		case 'burn':
			return $elm$core$Maybe$Just('Burned');
		case 'poisoned':
			return $elm$core$Maybe$Just('Poisoned');
		case 'poison':
			return $elm$core$Maybe$Just('Poisoned');
		default:
			return $elm$core$Maybe$Nothing;
	}
};
var $author$project$WhatIf$findPokemon = F2(
	function (side, ref) {
		var wanted = $author$project$WhatIf$norm(ref);
		var all = $author$project$Position$listPokemon(side);
		var pick = function () {
			var _v2 = A2(
				$elm$core$List$filter,
				function (_v3) {
					var r = _v3.a;
					return _Utils_eq(r, wanted);
				},
				all);
			if (_v2.b) {
				var hit = _v2.a;
				return $elm$core$Maybe$Just(hit);
			} else {
				var _v4 = A2(
					$elm$core$List$filter,
					function (_v5) {
						var p = _v5.b;
						return _Utils_eq(
							$author$project$WhatIf$norm(p.card.name),
							wanted);
					},
					all);
				if (_v4.b) {
					var hit = _v4.a;
					return $elm$core$Maybe$Just(hit);
				} else {
					return $elm$core$List$head(
						A2(
							$elm$core$List$filter,
							function (_v6) {
								var p = _v6.b;
								return A2(
									$elm$core$String$contains,
									wanted,
									$author$project$WhatIf$norm(p.card.name));
							},
							all));
				}
			}
		}();
		if (pick.$ === 'Just') {
			var hit = pick.a;
			return $elm$core$Result$Ok(hit);
		} else {
			return $elm$core$Result$Err(
				side.player + (' has no Pokémon \"' + (ref + ('\". In play: ' + (($elm$core$List$isEmpty(all) ? 'none' : A2(
					$elm$core$String$join,
					', ',
					A2(
						$elm$core$List$map,
						function (_v1) {
							var r = _v1.a;
							var p = _v1.b;
							return r + (' (' + (p.card.name + ')'));
						},
						all))) + '.')))));
		}
	});
var $elm$core$Result$map3 = F4(
	function (func, ra, rb, rc) {
		if (ra.$ === 'Err') {
			var x = ra.a;
			return $elm$core$Result$Err(x);
		} else {
			var a = ra.a;
			if (rb.$ === 'Err') {
				var x = rb.a;
				return $elm$core$Result$Err(x);
			} else {
				var b = rb.a;
				if (rc.$ === 'Err') {
					var x = rc.a;
					return $elm$core$Result$Err(x);
				} else {
					var c = rc.a;
					return $elm$core$Result$Ok(
						A3(func, a, b, c));
				}
			}
		}
	});
var $author$project$WhatIf$missing = F2(
	function (change, field) {
		return $elm$core$Result$Err('The \"' + (change.op + ('\" change needs \"' + (field + '\".'))));
	});
var $author$project$WhatIf$need = F3(
	function (change, field, value) {
		if (value.$ === 'Just') {
			var text = value.a;
			return (text === '') ? A2($author$project$WhatIf$missing, change, field) : $elm$core$Result$Ok(text);
		} else {
			return A2($author$project$WhatIf$missing, change, field);
		}
	});
var $author$project$WhatIf$ops = _List_fromArray(
	['attach', 'discard', 'bench', 'evolve', 'damage', 'switch', 'ko', 'stadium', 'condition', 'prize', 'draw']);
var $author$project$WhatIf$Blue = {$: 'Blue'};
var $author$project$WhatIf$sideOf = F2(
	function (position, spec) {
		var _v0 = A2($elm$core$Maybe$map, $author$project$WhatIf$norm, spec);
		if (_v0.$ === 'Nothing') {
			return $elm$core$Result$Ok(
				_Utils_Tuple2($author$project$WhatIf$Red, position.red));
		} else {
			switch (_v0.a) {
				case 'red':
					return $elm$core$Result$Ok(
						_Utils_Tuple2($author$project$WhatIf$Red, position.red));
				case 'blue':
					return $elm$core$Result$Ok(
						_Utils_Tuple2($author$project$WhatIf$Blue, position.blue));
				default:
					var wanted = _v0.a;
					return _Utils_eq(
						$author$project$WhatIf$norm(position.red.player),
						wanted) ? $elm$core$Result$Ok(
						_Utils_Tuple2($author$project$WhatIf$Red, position.red)) : (_Utils_eq(
						$author$project$WhatIf$norm(position.blue.player),
						wanted) ? $elm$core$Result$Ok(
						_Utils_Tuple2($author$project$WhatIf$Blue, position.blue)) : $elm$core$Result$Err(
						'Unknown player \"' + (A2($elm$core$Maybe$withDefault, '', spec) + ('\". Use \"red\" (' + (position.red.player + ('), \"blue\" (' + (position.blue.player + ') or a name.')))))));
			}
		}
	});
var $author$project$WhatIf$indexOfCard = F2(
	function (cards, name) {
		var wanted = $author$project$WhatIf$norm(name);
		var indexWhere = function (test) {
			return A2(
				$elm$core$Maybe$map,
				$elm$core$Tuple$first,
				$elm$core$List$head(
					A2(
						$elm$core$List$filter,
						function (_v1) {
							var c = _v1.b;
							return test(c);
						},
						A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, cards))));
		};
		var _v0 = indexWhere(
			function (c) {
				return _Utils_eq(
					$author$project$WhatIf$norm(c.name),
					wanted) || _Utils_eq(c.id, name);
			});
		if (_v0.$ === 'Just') {
			var i = _v0.a;
			return $elm$core$Maybe$Just(i);
		} else {
			return indexWhere(
				function (c) {
					return A2(
						$elm$core$String$contains,
						wanted,
						$author$project$WhatIf$norm(c.name));
				});
		}
	});
var $author$project$WhatIf$names = function (cards) {
	return $elm$core$List$isEmpty(cards) ? 'nothing' : A2(
		$elm$core$String$join,
		', ',
		A2(
			$elm$core$List$map,
			function ($) {
				return $.name;
			},
			cards));
};
var $author$project$WhatIf$removeAt = F2(
	function (i, list) {
		var _v0 = A2($elm$core$List$drop, i, list);
		if (_v0.b) {
			var hit = _v0.a;
			return $elm$core$Maybe$Just(
				_Utils_Tuple2(
					hit,
					_Utils_ap(
						A2($elm$core$List$take, i, list),
						A2($elm$core$List$drop, i + 1, list))));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	});
var $author$project$WhatIf$takeFromHand = F3(
	function (side, name, isRecorder) {
		var _v0 = A2(
			$elm$core$Maybe$andThen,
			function (i) {
				return A2($author$project$WhatIf$removeAt, i, side.hand.known);
			},
			A2($author$project$WhatIf$indexOfCard, side.hand.known, name));
		if (_v0.$ === 'Just') {
			var _v1 = _v0.a;
			var card = _v1.a;
			var rest = _v1.b;
			return $elm$core$Result$Ok(
				_Utils_Tuple2(
					card,
					_Utils_update(
						side,
						{
							hand: {known: rest, unknown: side.hand.unknown}
						})));
		} else {
			return ((!isRecorder) && (side.hand.unknown > 0)) ? $elm$core$Result$Ok(
				_Utils_Tuple2(
					{id: name, name: name},
					_Utils_update(
						side,
						{
							hand: {known: side.hand.known, unknown: side.hand.unknown - 1}
						}))) : $elm$core$Result$Err(
				'\"' + (name + ('\" is not in ' + (side.player + ('\'s known hand (' + (($elm$core$List$isEmpty(side.hand.known) ? 'empty' : $author$project$WhatIf$names(side.hand.known)) + ').'))))));
		}
	});
var $author$project$WhatIf$updatePokemon = F3(
	function (ref, f, side) {
		return (ref === 'active') ? _Utils_update(
			side,
			{
				active: A2($elm$core$Maybe$map, f, side.active)
			}) : _Utils_update(
			side,
			{
				bench: A2(
					$elm$core$List$indexedMap,
					F2(
						function (i, p) {
							return _Utils_eq(
								'bench ' + $elm$core$String$fromInt(i + 1),
								ref) ? f(p) : p;
						}),
					side.bench)
			});
	});
var $author$project$WhatIf$takeFromPokemon = F3(
	function (side, ref, name) {
		return A2(
			$elm$core$Result$andThen,
			function (_v0) {
				var found = _v0.a;
				var pokemon = _v0.b;
				var _v1 = A2(
					$elm$core$Maybe$andThen,
					function (i) {
						return A2($author$project$WhatIf$removeAt, i, pokemon.attached);
					},
					A2($author$project$WhatIf$indexOfCard, pokemon.attached, name));
				if (_v1.$ === 'Just') {
					var _v2 = _v1.a;
					var card = _v2.a;
					var rest = _v2.b;
					return $elm$core$Result$Ok(
						_Utils_Tuple2(
							card,
							A3(
								$author$project$WhatIf$updatePokemon,
								found,
								function (p) {
									return _Utils_update(
										p,
										{attached: rest});
								},
								side)));
				} else {
					return $elm$core$Result$Err(
						'\"' + (name + ('\" is not attached to ' + (pokemon.card.name + (' (attached: ' + ($author$project$WhatIf$names(pokemon.attached) + ').'))))));
				}
			},
			A2($author$project$WhatIf$findPokemon, side, ref));
	});
var $author$project$WhatIf$takeCard = F4(
	function (side, from, name, isRecorder) {
		var _v0 = $author$project$WhatIf$norm(
			A2($elm$core$Maybe$withDefault, 'hand', from));
		switch (_v0) {
			case 'hand':
				return A3($author$project$WhatIf$takeFromHand, side, name, isRecorder);
			case 'discard':
				var _v1 = A2(
					$elm$core$Maybe$andThen,
					function (i) {
						return A2($author$project$WhatIf$removeAt, i, side.discard);
					},
					A2($author$project$WhatIf$indexOfCard, side.discard, name));
				if (_v1.$ === 'Just') {
					var _v2 = _v1.a;
					var card = _v2.a;
					var rest = _v2.b;
					return $elm$core$Result$Ok(
						_Utils_Tuple2(
							card,
							_Utils_update(
								side,
								{discard: rest, discardCount: side.discardCount - 1})));
				} else {
					return $elm$core$Result$Err(
						'\"' + (name + ('\" is not in ' + (side.player + ('\'s discard pile (known: ' + ($author$project$WhatIf$names(side.discard) + ').'))))));
				}
			default:
				return A3(
					$author$project$WhatIf$takeFromPokemon,
					side,
					A2($elm$core$Maybe$withDefault, 'hand', from),
					name);
		}
	});
var $author$project$WhatIf$toDiscard = F2(
	function (card, side) {
		return _Utils_update(
			side,
			{
				discard: _Utils_ap(
					side.discard,
					_List_fromArray(
						[card])),
				discardCount: side.discardCount + 1
			});
	});
var $author$project$WhatIf$withSide = F3(
	function (key, side, position) {
		if (key.$ === 'Red') {
			return _Utils_update(
				position,
				{red: side});
		} else {
			return _Utils_update(
				position,
				{blue: side});
		}
	});
var $author$project$WhatIf$applyOne = F2(
	function (change, position) {
		return (!A2($elm$core$List$member, change.op, $author$project$WhatIf$ops)) ? $elm$core$Result$Err(
			'Unknown change \"' + (change.op + ('\". Known: ' + (A2($elm$core$String$join, ', ', $author$project$WhatIf$ops) + '.')))) : A2(
			$elm$core$Result$andThen,
			function (_v0) {
				var key = _v0.a;
				var side = _v0.b;
				var who = side.player;
				var isRecorder = _Utils_eq(key, $author$project$WhatIf$Red);
				var done = F2(
					function (newSide, note) {
						return $elm$core$Result$Ok(
							_Utils_Tuple2(
								A3($author$project$WhatIf$withSide, key, newSide, position),
								note));
					});
				var _v1 = change.op;
				switch (_v1) {
					case 'attach':
						return A2(
							$elm$core$Result$andThen,
							function (_v3) {
								var name = _v3.a;
								var toRef = _v3.b;
								return A2(
									$elm$core$Result$andThen,
									function (_v4) {
										var ref = _v4.a;
										var target = _v4.b;
										return A2(
											$elm$core$Result$andThen,
											function (_v5) {
												var card = _v5.a;
												var taken = _v5.b;
												return A2(
													done,
													A3(
														$author$project$WhatIf$updatePokemon,
														ref,
														function (p) {
															return _Utils_update(
																p,
																{
																	attached: _Utils_ap(
																		p.attached,
																		_List_fromArray(
																			[card]))
																});
														},
														taken),
													who + (' attaches ' + (card.name + (' to ' + target.card.name))));
											},
											A4($author$project$WhatIf$takeCard, side, change.from, name, isRecorder));
									},
									A2($author$project$WhatIf$findPokemon, side, toRef));
							},
							A4(
								$elm$core$Result$map3,
								F3(
									function (name, toRef, _v2) {
										return _Utils_Tuple2(name, toRef);
									}),
								A3($author$project$WhatIf$need, change, 'card', change.card),
								A3($author$project$WhatIf$need, change, 'to', change.to),
								$elm$core$Result$Ok(_Utils_Tuple0)));
					case 'discard':
						return A2(
							$elm$core$Result$andThen,
							function (_v6) {
								var card = _v6.a;
								var taken = _v6.b;
								return A2(
									done,
									A2($author$project$WhatIf$toDiscard, card, taken),
									who + (' discards ' + card.name));
							},
							A2(
								$elm$core$Result$andThen,
								function (name) {
									return A4($author$project$WhatIf$takeCard, side, change.from, name, isRecorder);
								},
								A3($author$project$WhatIf$need, change, 'card', change.card)));
					case 'bench':
						return A2(
							$elm$core$Result$andThen,
							function (_v7) {
								var card = _v7.a;
								var taken = _v7.b;
								return A2(
									done,
									_Utils_update(
										taken,
										{
											bench: _Utils_ap(
												taken.bench,
												_List_fromArray(
													[
														{attached: _List_Nil, card: card, conditions: _List_Nil, damage: 0, evolvedFrom: _List_Nil, instance: -1}
													]))
										}),
									who + (' benches ' + card.name));
							},
							A2(
								$elm$core$Result$andThen,
								function (name) {
									return A3($author$project$WhatIf$takeFromHand, side, name, isRecorder);
								},
								A3($author$project$WhatIf$need, change, 'card', change.card)));
					case 'evolve':
						return A2(
							$elm$core$Result$andThen,
							function (_v8) {
								var ref = _v8.a;
								var target = _v8.b;
								return A2(
									$elm$core$Result$andThen,
									function (_v9) {
										var card = _v9.a;
										var taken = _v9.b;
										return A2(
											done,
											A3(
												$author$project$WhatIf$updatePokemon,
												ref,
												function (p) {
													return _Utils_update(
														p,
														{
															card: card,
															evolvedFrom: _Utils_ap(
																p.evolvedFrom,
																_List_fromArray(
																	[p.card]))
														});
												},
												taken),
											who + (' evolves ' + (target.card.name + (' into ' + card.name))));
									},
									A2(
										$elm$core$Result$andThen,
										function (name) {
											return A3($author$project$WhatIf$takeFromHand, side, name, isRecorder);
										},
										A3($author$project$WhatIf$need, change, 'card', change.card)));
							},
							A2(
								$elm$core$Result$andThen,
								$author$project$WhatIf$findPokemon(side),
								A3($author$project$WhatIf$need, change, 'pokemon', change.pokemon)));
					case 'damage':
						return A2(
							$elm$core$Result$andThen,
							function (_v10) {
								var ref = _v10.a;
								var target = _v10.b;
								var _v11 = change.amount;
								if (_v11.$ === 'Just') {
									var amount = _v11.a;
									var delta = $elm$core$Basics$round(amount);
									var now = A2($elm$core$Basics$max, 0, target.damage + delta);
									return A2(
										done,
										A3(
											$author$project$WhatIf$updatePokemon,
											ref,
											function (p) {
												return _Utils_update(
													p,
													{damage: now});
											},
											side),
										target.card.name + (((delta >= 0) ? ' takes ' : ' heals ') + ($elm$core$String$fromInt(
											$elm$core$Basics$abs(delta)) + (' (now ' + ($elm$core$String$fromInt(now) + ')')))));
								} else {
									return A2($author$project$WhatIf$missing, change, 'amount');
								}
							},
							A2(
								$elm$core$Result$andThen,
								$author$project$WhatIf$findPokemon(side),
								A3($author$project$WhatIf$need, change, 'pokemon', change.pokemon)));
					case 'switch':
						return A2(
							$elm$core$Result$andThen,
							function (_v12) {
								var ref = _v12.a;
								var incoming = _v12.b;
								if (ref === 'active') {
									return $elm$core$Result$Err(incoming.card.name + ' is already Active.');
								} else {
									var outgoing = A2(
										$elm$core$Maybe$map,
										function (p) {
											return _Utils_update(
												p,
												{conditions: _List_Nil});
										},
										side.active);
									var index = function (n) {
										return n - 1;
									}(
										A2(
											$elm$core$Maybe$withDefault,
											1,
											$elm$core$String$toInt(
												A2($elm$core$String$dropLeft, 6, ref))));
									var bench = function () {
										if (outgoing.$ === 'Just') {
											var old = outgoing.a;
											return A2(
												$elm$core$List$indexedMap,
												F2(
													function (i, p) {
														return _Utils_eq(i, index) ? old : p;
													}),
												side.bench);
										} else {
											return _Utils_ap(
												A2($elm$core$List$take, index, side.bench),
												A2($elm$core$List$drop, index + 1, side.bench));
										}
									}();
									return A2(
										done,
										_Utils_update(
											side,
											{
												active: $elm$core$Maybe$Just(incoming),
												bench: bench
											}),
										who + (' switches ' + (incoming.card.name + (' in' + function () {
											if (outgoing.$ === 'Just') {
												var old = outgoing.a;
												return ' for ' + old.card.name;
											} else {
												return '';
											}
										}()))));
								}
							},
							A2(
								$elm$core$Result$andThen,
								$author$project$WhatIf$findPokemon(side),
								A3($author$project$WhatIf$need, change, 'to', change.to)));
					case 'ko':
						return A2(
							$elm$core$Result$andThen,
							function (_v15) {
								var ref = _v15.a;
								var target = _v15.b;
								var without = (ref === 'active') ? _Utils_update(
									side,
									{active: $elm$core$Maybe$Nothing}) : _Utils_update(
									side,
									{
										bench: A2(
											$elm$core$List$map,
											$elm$core$Tuple$second,
											A2(
												$elm$core$List$filter,
												function (_v16) {
													var i = _v16.a;
													return !_Utils_eq(
														'bench ' + $elm$core$String$fromInt(i + 1),
														ref);
												},
												A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, side.bench)))
									});
								return A2(
									done,
									A3(
										$elm$core$List$foldl,
										$author$project$WhatIf$toDiscard,
										without,
										A2(
											$elm$core$List$cons,
											target.card,
											_Utils_ap(target.evolvedFrom, target.attached))),
									target.card.name + ' is Knocked Out');
							},
							A2(
								$elm$core$Result$andThen,
								$author$project$WhatIf$findPokemon(side),
								A3($author$project$WhatIf$need, change, 'pokemon', change.pokemon)));
					case 'stadium':
						return A2(
							$elm$core$Result$andThen,
							function (name) {
								return ($author$project$WhatIf$norm(name) === 'none') ? $elm$core$Result$Ok(
									_Utils_Tuple2(
										_Utils_update(
											position,
											{stadium: $elm$core$Maybe$Nothing}),
										'the Stadium leaves play')) : A2(
									$elm$core$Result$map,
									function (_v17) {
										var card = _v17.a;
										var taken = _v17.b;
										return _Utils_Tuple2(
											A3(
												$author$project$WhatIf$withSide,
												key,
												taken,
												_Utils_update(
													position,
													{
														stadium: $elm$core$Maybe$Just(
															{card: card, otherHalves: _List_Nil, player: who})
													})),
											who + (' plays ' + card.name));
									},
									A3($author$project$WhatIf$takeFromHand, side, name, isRecorder));
							},
							A3($author$project$WhatIf$need, change, 'card', change.card));
					case 'condition':
						return A2(
							$elm$core$Result$andThen,
							function (_v18) {
								var ref = _v18.a;
								var target = _v18.b;
								return A2(
									$elm$core$Result$andThen,
									function (text) {
										var _v19 = $author$project$WhatIf$conditionName(text);
										if (_v19.$ === 'Nothing') {
											return $elm$core$Result$Err('Unknown condition \"' + (text + '\". Use Asleep, Confused, Paralyzed, Burned or Poisoned.'));
										} else {
											var condition = _v19.a;
											var conditions = function (p) {
												return change.remove ? A2(
													$elm$core$List$filter,
													function (c) {
														return !_Utils_eq(c, condition);
													},
													p.conditions) : (A2($elm$core$List$member, condition, p.conditions) ? p.conditions : _Utils_ap(
													p.conditions,
													_List_fromArray(
														[condition])));
											};
											return A2(
												done,
												A3(
													$author$project$WhatIf$updatePokemon,
													ref,
													function (p) {
														return _Utils_update(
															p,
															{
																conditions: conditions(p)
															});
													},
													side),
												target.card.name + (' is ' + ((change.remove ? 'no longer ' : '') + condition)));
										}
									},
									A3($author$project$WhatIf$need, change, 'condition', change.condition));
							},
							A2(
								$elm$core$Result$andThen,
								$author$project$WhatIf$findPokemon(side),
								A3($author$project$WhatIf$need, change, 'pokemon', change.pokemon)));
					case 'prize':
						var count = A2(
							$elm$core$Basics$min,
							A2($elm$core$Maybe$withDefault, 1, change.count),
							side.prizesLeft);
						return A2(
							done,
							_Utils_update(
								side,
								{
									hand: {known: side.hand.known, unknown: side.hand.unknown + count},
									prizesLeft: side.prizesLeft - count
								}),
							who + (' takes ' + ($elm$core$String$fromInt(count) + ' Prize card(s)')));
					default:
						var unseen = A2(
							$elm$core$Maybe$withDefault,
							$elm$core$List$isEmpty(change.cards) ? 1 : 0,
							change.count);
						var named = A2(
							$elm$core$List$map,
							function (name) {
								return {id: name, name: name};
							},
							change.cards);
						return A2(
							done,
							_Utils_update(
								side,
								{
									deck: A2(
										$elm$core$Basics$max,
										0,
										(side.deck - $elm$core$List$length(named)) - unseen),
									hand: {
										known: _Utils_ap(side.hand.known, named),
										unknown: side.hand.unknown + unseen
									}
								}),
							who + (' draws ' + ($elm$core$List$isEmpty(change.cards) ? ($elm$core$String$fromInt(unseen) + ' card(s)') : A2($elm$core$String$join, ', ', change.cards))));
				}
			},
			A2($author$project$WhatIf$sideOf, position, change.player));
	});
var $elm$core$Result$mapError = F2(
	function (f, result) {
		if (result.$ === 'Ok') {
			var v = result.a;
			return $elm$core$Result$Ok(v);
		} else {
			var e = result.a;
			return $elm$core$Result$Err(
				f(e));
		}
	});
var $author$project$WhatIf$apply = F2(
	function (changes, position) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (_v0, acc) {
					var i = _v0.a;
					var change = _v0.b;
					return A2(
						$elm$core$Result$andThen,
						function (_v1) {
							var current = _v1.a;
							var notes = _v1.b;
							return A2(
								$elm$core$Result$mapError,
								function (message) {
									return 'Change ' + ($elm$core$String$fromInt(i + 1) + (' (' + (change.op + ('): ' + message))));
								},
								A2(
									$elm$core$Result$map,
									function (_v2) {
										var next = _v2.a;
										var note = _v2.b;
										return _Utils_Tuple2(
											next,
											_Utils_ap(
												notes,
												_List_fromArray(
													[note])));
									},
									A2($author$project$WhatIf$applyOne, change, current)));
						},
						acc);
				}),
			$elm$core$Result$Ok(
				_Utils_Tuple2(position, _List_Nil)),
			A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, changes));
	});
var $author$project$PlanCheck$side = F2(
	function (turn, position) {
		return _Utils_eq(turn.player, position.red.player) ? position.red : position.blue;
	});
var $author$project$PlanCheck$advanceMove = F4(
	function (turn, position, move, found) {
		var targetRef = A2(
			$elm$core$Maybe$map,
			function ($) {
				return $.ref;
			},
			$elm$core$List$head(
				A2(
					$elm$core$List$filter,
					function (t) {
						return _Utils_eq(
							$elm$core$Maybe$Just(t.name),
							move.target);
					},
					A2(
						$elm$core$List$concatMap,
						function ($) {
							return $.targets;
						},
						found))));
		var instanceAt = function (ref) {
			var s = A2($author$project$PlanCheck$side, turn, position);
			var _v11 = $elm$core$String$words(
				A2($elm$core$Maybe$withDefault, '', ref));
			_v11$2:
			while (true) {
				if (_v11.b) {
					if (!_v11.b.b) {
						if (_v11.a === 'active') {
							return A2(
								$elm$core$Maybe$map,
								function ($) {
									return $.instance;
								},
								s.active);
						} else {
							break _v11$2;
						}
					} else {
						if ((_v11.a === 'bench') && (!_v11.b.b.b)) {
							var _v12 = _v11.b;
							var n = _v12.a;
							return A2(
								$elm$core$Maybe$map,
								function ($) {
									return $.instance;
								},
								A2(
									$elm$core$Maybe$andThen,
									function (i) {
										return $elm$core$List$head(
											A2($elm$core$List$drop, i - 1, s.bench));
									},
									$elm$core$String$toInt(n)));
						} else {
							break _v11$2;
						}
					}
				} else {
					break _v11$2;
				}
			}
			return $elm$core$Maybe$Nothing;
		};
		var effectsNote = 'the card\'s own effect is not simulated: the hand and board may differ from here';
		var change = function (op) {
			return {
				amount: $elm$core$Maybe$Nothing,
				card: move.card,
				cards: _List_Nil,
				condition: $elm$core$Maybe$Nothing,
				count: $elm$core$Maybe$Nothing,
				from: $elm$core$Maybe$Nothing,
				op: op,
				player: $elm$core$Maybe$Just(turn.player),
				pokemon: $elm$core$Maybe$Nothing,
				remove: false,
				to: targetRef
			};
		};
		var applied = function (changes) {
			var _v9 = A2($author$project$WhatIf$apply, changes, position);
			if (_v9.$ === 'Ok') {
				var _v10 = _v9.a;
				var moved = _v10.a;
				return _Utils_Tuple2(moved, _List_Nil);
			} else {
				var message = _v9.a;
				return _Utils_Tuple2(
					position,
					_List_fromArray(
						['board not updated: ' + message]));
			}
		};
		var _v0 = move.kind;
		switch (_v0) {
			case 'attach':
				return function (_v1) {
					var p = _v1.a;
					var n = _v1.b;
					return _Utils_Tuple3(
						_Utils_update(
							turn,
							{energyAttached: true}),
						p,
						n);
				}(
					applied(
						_List_fromArray(
							[
								change('attach')
							])));
			case 'tool':
				return function (_v2) {
					var p = _v2.a;
					var n = _v2.b;
					return _Utils_Tuple3(turn, p, n);
				}(
					applied(
						_List_fromArray(
							[
								change('attach')
							])));
			case 'bench':
				return function (_v3) {
					var p = _v3.a;
					var n = _v3.b;
					return _Utils_Tuple3(turn, p, n);
				}(
					applied(
						_List_fromArray(
							[
								change('bench')
							])));
			case 'evolve':
				var evolve = change('evolve');
				return function (_v4) {
					var p = _v4.a;
					var n = _v4.b;
					return _Utils_Tuple3(
						_Utils_update(
							turn,
							{
								evolved: _Utils_ap(
									A2(
										$elm$core$Maybe$withDefault,
										_List_Nil,
										A2(
											$elm$core$Maybe$map,
											$elm$core$List$singleton,
											instanceAt(targetRef))),
									turn.evolved)
							}),
						p,
						n);
				}(
					applied(
						_List_fromArray(
							[
								_Utils_update(
								evolve,
								{pokemon: targetRef, to: $elm$core$Maybe$Nothing})
							])));
			case 'retreat':
				return function (_v5) {
					var p = _v5.a;
					var n = _v5.b;
					return _Utils_Tuple3(
						_Utils_update(
							turn,
							{retreated: true}),
						p,
						n);
				}(
					applied(
						_List_fromArray(
							[
								change('switch')
							])));
			case 'stadium':
				return function (_v6) {
					var p = _v6.a;
					var n = _v6.b;
					return _Utils_Tuple3(
						_Utils_update(
							turn,
							{stadiumPlayed: true}),
						p,
						n);
				}(
					applied(
						_List_fromArray(
							[
								change('stadium')
							])));
			case 'supporter':
				return function (_v7) {
					var p = _v7.a;
					var n = _v7.b;
					return _Utils_Tuple3(
						_Utils_update(
							turn,
							{supporterPlayed: true}),
						p,
						_Utils_ap(
							n,
							_List_fromArray(
								[effectsNote])));
				}(
					applied(
						_List_fromArray(
							[
								change('discard')
							])));
			case 'item':
				return function (_v8) {
					var p = _v8.a;
					var n = _v8.b;
					return _Utils_Tuple3(
						turn,
						p,
						_Utils_ap(
							n,
							_List_fromArray(
								[effectsNote])));
				}(
					applied(
						_List_fromArray(
							[
								change('discard')
							])));
			case 'attack':
				return _Utils_Tuple3(
					_Utils_update(
						turn,
						{attacked: true}),
					position,
					_List_fromArray(
						['damage and effects are not simulated']));
			case 'ability':
				return _Utils_Tuple3(
					turn,
					position,
					_List_fromArray(
						[effectsNote]));
			default:
				return _Utils_Tuple3(turn, position, _List_Nil);
		}
	});
var $author$project$PlanCheck$advance = F4(
	function (turn, position, planStep, found) {
		var change = F2(
			function (op, names) {
				return {
					amount: $elm$core$Maybe$Nothing,
					card: $elm$core$Maybe$Nothing,
					cards: names,
					condition: $elm$core$Maybe$Nothing,
					count: $elm$core$Maybe$Nothing,
					from: $elm$core$Maybe$Nothing,
					op: op,
					player: $elm$core$Maybe$Just(turn.player),
					pokemon: $elm$core$Maybe$Nothing,
					remove: false,
					to: $elm$core$Maybe$Nothing
				};
			});
		var edits = _Utils_ap(
			$elm$core$List$isEmpty(planStep.gains) ? _List_Nil : _List_fromArray(
				[
					A2(change, 'draw', planStep.gains)
				]),
			A2(
				$elm$core$List$map,
				function (name) {
					var c = A2(change, 'discard', _List_Nil);
					return _Utils_update(
						c,
						{
							card: $elm$core$Maybe$Just(name)
						});
				},
				planStep.discards));
		var _v0 = A4($author$project$PlanCheck$advanceMove, turn, position, planStep.move, found);
		var nextTurn = _v0.a;
		var moved = _v0.b;
		var notes = _v0.c;
		if ($elm$core$List$isEmpty(edits)) {
			return _Utils_Tuple3(nextTurn, moved, notes);
		} else {
			var _v1 = A2($author$project$WhatIf$apply, edits, moved);
			if (_v1.$ === 'Ok') {
				var _v2 = _v1.a;
				var edited = _v2.a;
				return _Utils_Tuple3(
					nextTurn,
					edited,
					_Utils_ap(
						A2(
							$elm$core$List$filter,
							function (n) {
								return !A2($elm$core$String$contains, 'not simulated', n);
							},
							notes),
						_List_fromArray(
							[
								'hand updated as declared: +' + (A2($elm$core$String$join, ', ', planStep.gains) + ($elm$core$List$isEmpty(planStep.discards) ? '' : ('; -' + A2($elm$core$String$join, ', ', planStep.discards))))
							])));
			} else {
				var message = _v1.a;
				return _Utils_Tuple3(
					nextTurn,
					moved,
					_Utils_ap(
						notes,
						_List_fromArray(
							['declared hand changes not applied: ' + message])));
			}
		}
	});
var $author$project$PlanCheck$remaining = function (turn) {
	var firstOfGame = turn.number === 1;
	return turn.attacked ? _List_fromArray(
		['nothing: an attack ends the turn']) : A2(
		$elm$core$List$filterMap,
		$elm$core$Basics$identity,
		_List_fromArray(
			[
				turn.energyAttached ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just('1 Energy attachment'),
				(turn.supporterPlayed || firstOfGame) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just('1 Supporter'),
				turn.stadiumPlayed ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just('1 Stadium'),
				turn.retreated ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just('1 retreat'),
				$elm$core$Maybe$Just('any number of Items, Tools and Basics (Bench room), evolutions'),
				firstOfGame ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just('1 attack (ends the turn)')
			]));
};
var $author$project$PlanCheck$notChecked = F3(
	function (index, move, turn) {
		return {
			certainty: $author$project$LegalActions$Certain,
			index: index,
			move: move,
			notes: _List_Nil,
			ok: false,
			problem: $elm$core$Maybe$Just('not checked: an earlier move of the plan is not allowed'),
			remaining: $author$project$PlanCheck$remaining(turn)
		};
	});
var $author$project$PlanCheck$stopped = F4(
	function (index, move, why, turn) {
		return {
			certainty: $author$project$LegalActions$Certain,
			index: index,
			move: move,
			notes: _List_Nil,
			ok: false,
			problem: $elm$core$Maybe$Just(why),
			remaining: $author$project$PlanCheck$remaining(turn)
		};
	});
var $author$project$PlanCheck$whyNot = F4(
	function (_v0, turn, position, move) {
		var inHand = function () {
			var _v1 = move.card;
			if (_v1.$ === 'Just') {
				var name = _v1.a;
				return A2(
					$elm$core$List$any,
					function (c) {
						return _Utils_eq(c.name, name);
					},
					A2($author$project$PlanCheck$side, turn, position).hand.known);
			} else {
				return true;
			}
		}();
		return turn.attacked ? 'an attack already ended the turn' : (((move.kind === 'attach') && turn.energyAttached) ? 'an Energy was already attached this turn' : (((move.kind === 'supporter') && turn.supporterPlayed) ? 'a Supporter was already played this turn (one per turn)' : (((move.kind === 'supporter') && (turn.number === 1)) ? 'no Supporter on the first player\'s first turn' : (((move.kind === 'stadium') && turn.stadiumPlayed) ? 'a Stadium was already played this turn' : (((move.kind === 'retreat') && turn.retreated) ? 'already retreated this turn' : (((move.kind === 'attack') && (turn.number === 1)) ? 'no attack on the first player\'s first turn' : (((!inHand) && A2(
			$elm$core$List$member,
			move.kind,
			_List_fromArray(
				['attach', 'bench', 'evolve', 'item', 'supporter', 'tool', 'stadium']))) ? 'that card is not in the known hand at this point of the plan' : 'not among the legal options at this point of the plan (target, Energy cost, Bench room or a condition)')))))));
	});
var $author$project$PlanCheck$check = F4(
	function (facts, turn, position, planned) {
		var go = F6(
			function (index, remainingMoves, currentTurn, currentPosition, ended, acc) {
				go:
				while (true) {
					if (!remainingMoves.b) {
						return $elm$core$List$reverse(acc);
					} else {
						var planStep = remainingMoves.a;
						var rest = remainingMoves.b;
						var options = A3($author$project$LegalActions$legalActions, facts, currentTurn, currentPosition).options;
						var move = planStep.move;
						var found = A2(
							$elm$core$List$filter,
							function (o) {
								return _Utils_eq(o.kind, move.kind) && ((_Utils_eq(move.card, $elm$core$Maybe$Nothing) || _Utils_eq(o.card, move.card)) && function () {
									var _v3 = move.target;
									if (_v3.$ === 'Just') {
										var name = _v3.a;
										return A2(
											$elm$core$List$any,
											function (t) {
												return _Utils_eq(t.name, name);
											},
											o.targets);
									} else {
										return true;
									}
								}());
							},
							options);
						var certainty = (A2(
							$elm$core$List$all,
							function (o) {
								return _Utils_eq(o.certainty, $author$project$LegalActions$CheckCardText);
							},
							found) && (!$elm$core$List$isEmpty(found))) ? $author$project$LegalActions$CheckCardText : $author$project$LegalActions$Certain;
						if (ended.$ === 'Just') {
							var why = ended.a;
							return _Utils_ap(
								$elm$core$List$reverse(acc),
								_Utils_ap(
									_List_fromArray(
										[
											A4($author$project$PlanCheck$stopped, index, move, why, currentTurn)
										]),
									A2(
										$elm$core$List$indexedMap,
										F2(
											function (i, m) {
												return A3($author$project$PlanCheck$notChecked, (index + 1) + i, m.move, currentTurn);
											}),
										rest)));
						} else {
							if ($elm$core$List$isEmpty(found)) {
								return _Utils_ap(
									$elm$core$List$reverse(acc),
									_Utils_ap(
										_List_fromArray(
											[
												A4(
												$author$project$PlanCheck$stopped,
												index,
												move,
												A4($author$project$PlanCheck$whyNot, facts, currentTurn, currentPosition, move),
												currentTurn)
											]),
										A2(
											$elm$core$List$indexedMap,
											F2(
												function (i, m) {
													return A3($author$project$PlanCheck$notChecked, (index + 1) + i, m.move, currentTurn);
												}),
											rest)));
							} else {
								var _v2 = A4($author$project$PlanCheck$advance, currentTurn, currentPosition, planStep, found);
								var nextTurn = _v2.a;
								var nextPosition = _v2.b;
								var notes = _v2.c;
								var step = {
									certainty: certainty,
									index: index,
									move: move,
									notes: notes,
									ok: true,
									problem: $elm$core$Maybe$Nothing,
									remaining: $author$project$PlanCheck$remaining(nextTurn)
								};
								var $temp$index = index + 1,
									$temp$remainingMoves = rest,
									$temp$currentTurn = nextTurn,
									$temp$currentPosition = nextPosition,
									$temp$ended = (move.kind === 'attack') ? $elm$core$Maybe$Just('the turn already ended with an attack') : ((move.kind === 'pass') ? $elm$core$Maybe$Just('the turn already ended') : $elm$core$Maybe$Nothing),
									$temp$acc = A2($elm$core$List$cons, step, acc);
								index = $temp$index;
								remainingMoves = $temp$remainingMoves;
								currentTurn = $temp$currentTurn;
								currentPosition = $temp$currentPosition;
								ended = $temp$ended;
								acc = $temp$acc;
								continue go;
							}
						}
					}
				}
			});
		return A6(go, 1, planned, turn, position, $elm$core$Maybe$Nothing, _List_Nil);
	});
var $author$project$LegalActions$encodePlayed = function (p) {
	return $elm$json$Json$Encode$object(
		A2(
			$elm$core$List$filterMap,
			$elm$core$Basics$identity,
			_List_fromArray(
				[
					$elm$core$Maybe$Just(
					_Utils_Tuple2(
						'kind',
						$elm$json$Json$Encode$string(p.kind))),
					A2(
					$elm$core$Maybe$map,
					function (c) {
						return _Utils_Tuple2(
							'card',
							$elm$json$Json$Encode$string(c));
					},
					p.card),
					A2(
					$elm$core$Maybe$map,
					function (t) {
						return _Utils_Tuple2(
							'target',
							$elm$json$Json$Encode$string(t));
					},
					p.target)
				])));
};
var $author$project$StateExport$encodePlanStep = function (s) {
	return $elm$json$Json$Encode$object(
		A2(
			$elm$core$List$filterMap,
			$elm$core$Basics$identity,
			_List_fromArray(
				[
					$elm$core$Maybe$Just(
					_Utils_Tuple2(
						'n',
						$elm$json$Json$Encode$int(s.index))),
					$elm$core$Maybe$Just(
					_Utils_Tuple2(
						'move',
						$author$project$LegalActions$encodePlayed(s.move))),
					$elm$core$Maybe$Just(
					_Utils_Tuple2(
						'ok',
						$elm$json$Json$Encode$bool(s.ok))),
					s.ok ? $elm$core$Maybe$Just(
					_Utils_Tuple2(
						'certainty',
						$elm$json$Json$Encode$string(
							function () {
								var _v0 = s.certainty;
								if (_v0.$ === 'Certain') {
									return 'certain';
								} else {
									return 'check-card-text';
								}
							}()))) : $elm$core$Maybe$Nothing,
					A2(
					$elm$core$Maybe$map,
					function (p) {
						return _Utils_Tuple2(
							'problem',
							$elm$json$Json$Encode$string(p));
					},
					s.problem),
					$elm$core$Maybe$Just(
					_Utils_Tuple2(
						'stillAllowedAfter',
						A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, s.remaining))),
					$elm$core$List$isEmpty(s.notes) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
					_Utils_Tuple2(
						'notes',
						A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, s.notes)))
				])));
};
var $author$project$Situation$moves = $elm$json$Json$Decode$list(
	A6(
		$elm$json$Json$Decode$map5,
		F5(
			function (kind, card, target, gains, discards) {
				return {
					discards: discards,
					gains: gains,
					move: {card: card, kind: kind, target: target}
				};
			}),
		A2($elm$json$Json$Decode$field, 'kind', $elm$json$Json$Decode$string),
		$elm$json$Json$Decode$oneOf(
			_List_fromArray(
				[
					A2(
					$elm$json$Json$Decode$field,
					'card',
					$elm$json$Json$Decode$nullable($elm$json$Json$Decode$string)),
					$elm$json$Json$Decode$succeed($elm$core$Maybe$Nothing)
				])),
		$elm$json$Json$Decode$oneOf(
			_List_fromArray(
				[
					A2(
					$elm$json$Json$Decode$field,
					'target',
					$elm$json$Json$Decode$nullable($elm$json$Json$Decode$string)),
					$elm$json$Json$Decode$succeed($elm$core$Maybe$Nothing)
				])),
		$elm$json$Json$Decode$oneOf(
			_List_fromArray(
				[
					A2(
					$elm$json$Json$Decode$field,
					'gains',
					$elm$json$Json$Decode$list($elm$json$Json$Decode$string)),
					$elm$json$Json$Decode$succeed(_List_Nil)
				])),
		$elm$json$Json$Decode$oneOf(
			_List_fromArray(
				[
					A2(
					$elm$json$Json$Decode$field,
					'discards',
					$elm$json$Json$Decode$list($elm$json$Json$Decode$string)),
					$elm$json$Json$Decode$succeed(_List_Nil)
				]))));
var $author$project$StateExport$planFree = function (req) {
	var scene = $author$project$Situation$fromDescription(req.params);
	var needs = $author$project$StateExport$uniqueCards(
		$author$project$Position$cardRefs(scene.position));
	var moves = A4($author$project$StateExport$param, req, 'steps', $author$project$Situation$moves, _List_Nil);
	var asked = A2(
		$elm$json$Json$Decode$decodeValue,
		A2($elm$json$Json$Decode$field, 'cards', $author$project$LegalActions$factsDecoder),
		req.params);
	if (asked.$ === 'Err') {
		return $elm$core$Result$Ok(
			$elm$json$Json$Encode$object(
				_List_fromArray(
					[
						_Utils_Tuple2(
						'needCards',
						A2($elm$json$Json$Encode$list, $author$project$StateExport$encodeCard, needs))
					])));
	} else {
		var facts = asked.a;
		var results = A4($author$project$PlanCheck$check, facts, scene.turn, scene.position, moves);
		return $elm$core$Result$Ok(
			$elm$json$Json$Encode$object(
				_List_fromArray(
					[
						_Utils_Tuple2(
						'valid',
						$elm$json$Json$Encode$bool(
							A2(
								$elm$core$List$all,
								function ($) {
									return $.ok;
								},
								results))),
						_Utils_Tuple2(
						'steps',
						A2($elm$json$Json$Encode$list, $author$project$StateExport$encodePlanStep, results)),
						_Utils_Tuple2(
						'note',
						$elm$json$Json$Encode$string('The state is as described in the question, not read from a log: every flag (Energy attached, Supporter played, which Pokémon came in this turn) is what was given. Card effects are not executed.'))
					])));
	}
};
var $author$project$Docs$headingOf = F2(
	function (line, rest) {
		return A2($elm$core$String$startsWith, '## ', line) ? $elm$core$Maybe$Just(
			$elm$core$String$trim(rest)) : $elm$core$Maybe$Nothing;
	});
var $author$project$Docs$sections = function (markdown) {
	var step = F2(
		function (line, _v2) {
			var done = _v2.a;
			var current = _v2.b;
			var _v1 = A2(
				$author$project$Docs$headingOf,
				line,
				A2($elm$core$String$dropLeft, 3, line));
			if (_v1.$ === 'Just') {
				var title = _v1.a;
				return _Utils_Tuple2(
					A2($elm$core$List$cons, current, done),
					{
						lines: _List_fromArray(
							[line]),
						title: title
					});
			} else {
				return _Utils_Tuple2(
					done,
					_Utils_update(
						current,
						{
							lines: A2($elm$core$List$cons, line, current.lines)
						}));
			}
		});
	var _v0 = A3(
		$elm$core$List$foldl,
		step,
		_Utils_Tuple2(
			_List_Nil,
			{lines: _List_Nil, title: 'Introduction'}),
		$elm$core$String$lines(markdown));
	var finished = _v0.a;
	var last = _v0.b;
	return A2(
		$elm$core$List$filter,
		function (part) {
			return part.body !== '';
		},
		A2(
			$elm$core$List$map,
			function (part) {
				return {
					body: $elm$core$String$trim(
						A2(
							$elm$core$String$join,
							'\n',
							$elm$core$List$reverse(part.lines))),
					title: part.title
				};
			},
			$elm$core$List$reverse(
				A2($elm$core$List$cons, last, finished))));
};
var $author$project$Docs$rules = F2(
	function (markdown, section) {
		var all = $author$project$Docs$sections(markdown);
		var titles = A2(
			$elm$core$List$map,
			function ($) {
				return $.title;
			},
			all);
		if (section.$ === 'Nothing') {
			return {found: true, text: markdown, titles: titles};
		} else {
			var wanted = section.a;
			var hits = A2(
				$elm$core$List$filter,
				function (s) {
					return A2(
						$elm$core$String$contains,
						$elm$core$String$toLower(wanted),
						$elm$core$String$toLower(s.title));
				},
				all);
			return {
				found: !$elm$core$List$isEmpty(hits),
				text: A2(
					$elm$core$String$join,
					'\n\n',
					A2(
						$elm$core$List$map,
						function ($) {
							return $.body;
						},
						hits)),
				titles: titles
			};
		}
	});
var $author$project$CardSource$languages = _List_fromArray(
	[
		_Utils_Tuple2('de', 'Deutsch'),
		_Utils_Tuple2('en', 'English'),
		_Utils_Tuple2('es', 'Español'),
		_Utils_Tuple2('fr', 'Français'),
		_Utils_Tuple2('it', 'Italiano'),
		_Utils_Tuple2('ptbr', 'Português')
	]);
var $author$project$CardSource$smallPictureCodes = $elm$core$Dict$fromList(
	_List_fromArray(
		[
			_Utils_Tuple2('blw', 'bw1'),
			_Utils_Tuple2('epo', 'bw2'),
			_Utils_Tuple2('nvi', 'bw3'),
			_Utils_Tuple2('nxd', 'bw4'),
			_Utils_Tuple2('dex', 'bw5'),
			_Utils_Tuple2('drx', 'bw6'),
			_Utils_Tuple2('bcr', 'bw7'),
			_Utils_Tuple2('pls', 'bw8'),
			_Utils_Tuple2('plf', 'bw9'),
			_Utils_Tuple2('plb', 'bw10'),
			_Utils_Tuple2('ltr', 'bw11'),
			_Utils_Tuple2('pr-blw', 'bwbsp'),
			_Utils_Tuple2('det', 'gum'),
			_Utils_Tuple2('meg', 'me1'),
			_Utils_Tuple2('pfl', 'me2'),
			_Utils_Tuple2('asc', 'me2pt5'),
			_Utils_Tuple2('por', 'me3'),
			_Utils_Tuple2('cri', 'me4'),
			_Utils_Tuple2('pbl', 'me5'),
			_Utils_Tuple2('30c', 'me5pt5'),
			_Utils_Tuple2('dlr', 'me6'),
			_Utils_Tuple2('mep', 'mebsp'),
			_Utils_Tuple2('wht', 'rsv10pt5'),
			_Utils_Tuple2('sum', 'sm1'),
			_Utils_Tuple2('gri', 'sm2'),
			_Utils_Tuple2('bus', 'sm3'),
			_Utils_Tuple2('slg', 'sm3pt5'),
			_Utils_Tuple2('cin', 'sm4'),
			_Utils_Tuple2('upr', 'sm5'),
			_Utils_Tuple2('fli', 'sm6'),
			_Utils_Tuple2('ces', 'sm7'),
			_Utils_Tuple2('drm', 'sm7pt5'),
			_Utils_Tuple2('lot', 'sm8'),
			_Utils_Tuple2('teu', 'sm9'),
			_Utils_Tuple2('unb', 'sm10'),
			_Utils_Tuple2('unm', 'sm11'),
			_Utils_Tuple2('hif', 'sm11pt5'),
			_Utils_Tuple2('cec', 'sm12'),
			_Utils_Tuple2('pr-sm', 'smbsp'),
			_Utils_Tuple2('svi', 'sv1'),
			_Utils_Tuple2('pal', 'sv2'),
			_Utils_Tuple2('obf', 'sv3'),
			_Utils_Tuple2('mew', 'sv3pt5'),
			_Utils_Tuple2('par', 'sv4'),
			_Utils_Tuple2('paf', 'sv4pt5'),
			_Utils_Tuple2('tef', 'sv5'),
			_Utils_Tuple2('twm', 'sv6'),
			_Utils_Tuple2('sfa', 'sv6pt5'),
			_Utils_Tuple2('scr', 'sv7'),
			_Utils_Tuple2('ssp', 'sv8'),
			_Utils_Tuple2('pre', 'sv8pt5'),
			_Utils_Tuple2('jtg', 'sv9'),
			_Utils_Tuple2('dri', 'sv10'),
			_Utils_Tuple2('pr-sv', 'svbsp'),
			_Utils_Tuple2('ssh', 'swsh1'),
			_Utils_Tuple2('rcl', 'swsh2'),
			_Utils_Tuple2('daa', 'swsh3'),
			_Utils_Tuple2('cpa', 'swsh3pt5'),
			_Utils_Tuple2('viv', 'swsh4'),
			_Utils_Tuple2('shf', 'swsh4pt5'),
			_Utils_Tuple2('bst', 'swsh5'),
			_Utils_Tuple2('cre', 'swsh6'),
			_Utils_Tuple2('evs', 'swsh7'),
			_Utils_Tuple2('cel', 'swsh7pt5'),
			_Utils_Tuple2('fst', 'swsh8'),
			_Utils_Tuple2('brs', 'swsh9'),
			_Utils_Tuple2('asr', 'swsh10'),
			_Utils_Tuple2('pgo', 'swsh10pt5'),
			_Utils_Tuple2('lor', 'swsh11'),
			_Utils_Tuple2('sit', 'swsh12'),
			_Utils_Tuple2('crz', 'swsh12pt5'),
			_Utils_Tuple2('pr-sw', 'swshbsp'),
			_Utils_Tuple2('kss', 'xy0'),
			_Utils_Tuple2('xy', 'xy1'),
			_Utils_Tuple2('flf', 'xy2'),
			_Utils_Tuple2('ffi', 'xy3'),
			_Utils_Tuple2('phf', 'xy4'),
			_Utils_Tuple2('prc', 'xy5'),
			_Utils_Tuple2('ros', 'xy6'),
			_Utils_Tuple2('aor', 'xy7'),
			_Utils_Tuple2('bkt', 'xy8'),
			_Utils_Tuple2('bkp', 'xy9'),
			_Utils_Tuple2('gen', 'xy9pt5'),
			_Utils_Tuple2('fco', 'xy10'),
			_Utils_Tuple2('sts', 'xy11'),
			_Utils_Tuple2('evo', 'xy12'),
			_Utils_Tuple2('pr-xy', 'xybsp'),
			_Utils_Tuple2('blk', 'zsv10pt5')
		]));
var $author$project$CardSource$smallPictureSets = _List_fromArray(
	['bw11r', 'me5pt5c', 'me5pt5m', 'swsh7pt5r', 'swsh9a', 'swsh10a', 'swsh11a', 'swsh12pt5a', 'xy9pt5r', 'bw1', 'bw2', 'bw3', 'bw4', 'bw5', 'bw6', 'bw6pt5', 'bw7', 'bw8', 'bw9', 'bw10', 'bw11', 'bwbsp', 'gum', 'me1', 'me2', 'me2pt5', 'me3', 'me4', 'me5', 'me5pt5', 'me6', 'mebsp', 'rsv10pt5', 'sm1', 'sm2', 'sm3', 'sm3pt5', 'sm4', 'sm5', 'sm6', 'sm7', 'sm7pt5', 'sm8', 'sm9', 'sm10', 'sm11', 'sm11pt5', 'sm12', 'smbsp', 'sv1', 'sv2', 'sv3', 'sv3pt5', 'sv4', 'sv4pt5', 'sv5', 'sv6', 'sv6pt5', 'sv7', 'sv8', 'sv8pt5', 'sv9', 'sv10', 'svbsp', 'swsh1', 'swsh2', 'swsh3', 'swsh3pt5', 'swsh4', 'swsh4pt5', 'swsh5', 'swsh6', 'swsh7', 'swsh7pt5', 'swsh8', 'swsh9', 'swsh10', 'swsh10pt5', 'swsh11', 'swsh12', 'swsh12pt5', 'swshbsp', 'xy0', 'xy1', 'xy2', 'xy3', 'xy4', 'xy5', 'xy5pt5', 'xy6', 'xy7', 'xy8', 'xy9', 'xy9pt5', 'xy10', 'xy11', 'xy12', 'xybsp', 'zsv10pt5', 'ec', 'ecalt', 'mealt', 'svalt', 'smalt', 'swshalt', 'bwalt', 'xyalt', 'sve', 'mee', 'swsh12a']);
var $author$project$CardSource$smallPictureUrl = function (url) {
	var _v0 = A2($elm$core$String$split, '/', url);
	if (((((((((_v0.b && (_v0.a === 'https:')) && _v0.b.b) && (_v0.b.a === '')) && _v0.b.b.b) && (_v0.b.b.a === 'images.pokedata.ovh')) && _v0.b.b.b.b) && _v0.b.b.b.b.b) && _v0.b.b.b.b.b.b) && (!_v0.b.b.b.b.b.b.b)) {
		var _v1 = _v0.b;
		var _v2 = _v1.b;
		var _v3 = _v2.b;
		var lang = _v3.a;
		var _v4 = _v3.b;
		var set = _v4.a;
		var _v5 = _v4.b;
		var number = _v5.a;
		var lower = $elm$core$String$toLower(set);
		var internal = A2($elm$core$List$member, lower, $author$project$CardSource$smallPictureSets) ? $elm$core$Maybe$Just(lower) : A2($elm$core$Dict$get, lower, $author$project$CardSource$smallPictureCodes);
		return A2(
			$elm$core$List$member,
			lang,
			A2($elm$core$List$map, $elm$core$Tuple$first, $author$project$CardSource$languages)) ? A2(
			$elm$core$Maybe$map,
			function (id) {
				return 'https://images.pokedata.ovh/' + (lang + ('/' + (id + ('/' + (number + '.webp')))));
			},
			internal) : $elm$core$Maybe$Nothing;
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$StateExport$cardRequest = function (value) {
	var kind = A2(
		$elm$core$Result$withDefault,
		'',
		A2(
			$elm$json$Json$Decode$decodeValue,
			A2($elm$json$Json$Decode$field, 'kind', $elm$json$Json$Decode$string),
			value));
	var id = A2(
		$elm$core$Result$withDefault,
		-1,
		A2(
			$elm$json$Json$Decode$decodeValue,
			A2($elm$json$Json$Decode$field, 'id', $elm$json$Json$Decode$int),
			value));
	switch (kind) {
		case 'cardLines':
			return $elm$core$Maybe$Just(
				A2(
					$elm$core$Result$withDefault,
					A2($author$project$StateExport$failure, id, 'cardLines needs cards [{id, name}].'),
					A2(
						$elm$core$Result$map,
						function (_v1) {
							var cards = _v1.a;
							var lang = _v1.b;
							return A2(
								$author$project$StateExport$success,
								id,
								A2($author$project$StateExport$encodeCardLines, lang, cards));
						},
						A2(
							$elm$json$Json$Decode$decodeValue,
							A3(
								$elm$json$Json$Decode$map2,
								$elm$core$Tuple$pair,
								A2(
									$elm$json$Json$Decode$field,
									'cards',
									$elm$json$Json$Decode$list(
										A3(
											$elm$json$Json$Decode$map2,
											F2(
												function (i, n) {
													return {id: i, name: n};
												}),
											A2($elm$json$Json$Decode$field, 'id', $elm$json$Json$Decode$string),
											A2($elm$json$Json$Decode$field, 'name', $elm$json$Json$Decode$string)))),
								$elm$json$Json$Decode$oneOf(
									_List_fromArray(
										[
											A2($elm$json$Json$Decode$field, 'lang', $elm$json$Json$Decode$string),
											$elm$json$Json$Decode$succeed('en')
										]))),
							value))));
		case 'pictureUrls':
			var full = function (_v3) {
				var ref = _v3.a;
				var image = _v3.b;
				var _v2 = $author$project$CardSource$exactImageFor(ref);
				if (_v2.$ === 'Just') {
					var exact = _v2.a;
					return exact;
				} else {
					return image;
				}
			};
			var picture = function (entry) {
				var url = full(entry);
				return $elm$json$Json$Encode$object(
					_List_fromArray(
						[
							_Utils_Tuple2(
							'full',
							$elm$json$Json$Encode$string(url)),
							_Utils_Tuple2(
							'small',
							$elm$json$Json$Encode$string(
								A2(
									$elm$core$Maybe$withDefault,
									url,
									$author$project$CardSource$smallPictureUrl(url))))
						]));
			};
			var cardDecoder = A4(
				$elm$json$Json$Decode$map3,
				F3(
					function (cardId, name, image) {
						return _Utils_Tuple2(
							{id: cardId, name: name},
							image);
					}),
				A2($elm$json$Json$Decode$field, 'id', $elm$json$Json$Decode$string),
				$elm$json$Json$Decode$oneOf(
					_List_fromArray(
						[
							A2($elm$json$Json$Decode$field, 'name', $elm$json$Json$Decode$string),
							$elm$json$Json$Decode$succeed('')
						])),
				$elm$json$Json$Decode$oneOf(
					_List_fromArray(
						[
							A2($elm$json$Json$Decode$field, 'image', $elm$json$Json$Decode$string),
							$elm$json$Json$Decode$succeed('')
						])));
			return $elm$core$Maybe$Just(
				A2(
					$elm$core$Result$withDefault,
					A2($author$project$StateExport$failure, id, 'pictureUrls needs cards [{id, name, image}].'),
					A2(
						$elm$core$Result$map,
						function (entries) {
							return A2(
								$author$project$StateExport$success,
								id,
								A2($elm$json$Json$Encode$list, picture, entries));
						},
						A2(
							$elm$json$Json$Decode$decodeValue,
							A2(
								$elm$json$Json$Decode$field,
								'cards',
								$elm$json$Json$Decode$list(cardDecoder)),
							value))));
		case 'energyIcons':
			return $elm$core$Maybe$Just(
				A2(
					$author$project$StateExport$success,
					id,
					$elm$json$Json$Encode$object(
						A2(
							$elm$core$List$filterMap,
							function (energyKind) {
								return A2(
									$elm$core$Maybe$map,
									function (url) {
										return _Utils_Tuple2(
											'icon:' + energyKind,
											$elm$json$Json$Encode$string(url));
									},
									$author$project$CardSource$energyIconUrl(
										_Utils_ap(
											$elm$core$String$toUpper(
												A2($elm$core$String$left, 1, energyKind)),
											A2($elm$core$String$dropLeft, 1, energyKind))));
							},
							$author$project$BoardImage$energyTypes))));
		case 'parseCards':
			return $elm$core$Maybe$Just(
				A2(
					$elm$core$Maybe$withDefault,
					A2($author$project$StateExport$failure, id, 'The card API answer could not be read.'),
					A2(
						$elm$core$Maybe$map,
						function (r) {
							return A2(
								$author$project$StateExport$success,
								id,
								$elm$json$Json$Encode$object(
									_List_fromArray(
										[
											_Utils_Tuple2(
											'cards',
											A2($elm$json$Json$Encode$list, $author$project$StateExport$encodeApiCard, r.cards)),
											_Utils_Tuple2(
											'errors',
											A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, r.errors))
										])));
						},
						A2(
							$elm$core$Maybe$andThen,
							$author$project$CardSource$decodeResponse,
							$elm$core$Result$toMaybe(
								A2(
									$elm$json$Json$Decode$decodeValue,
									A2($elm$json$Json$Decode$field, 'body', $elm$json$Json$Decode$string),
									value))))));
		case 'oddsFree':
			return A3(
				$author$project$StateExport$freeRequest,
				id,
				value,
				function (req) {
					return A2(
						$author$project$StateExport$odds,
						$elm$core$Result$Ok(
							$author$project$StateExport$hypotheticalScene(req)),
						req);
				});
		case 'chainFree':
			return A3(
				$author$project$StateExport$freeRequest,
				id,
				value,
				function (req) {
					return A2(
						$author$project$StateExport$chain,
						$elm$core$Result$Ok(
							$author$project$StateExport$hypotheticalScene(req)),
						req);
				});
		case 'planFree':
			return A3(
				$author$project$StateExport$freeRequest,
				id,
				value,
				function (req) {
					return $author$project$StateExport$planFree(req);
				});
		case 'legalFree':
			return A3(
				$author$project$StateExport$freeRequest,
				id,
				value,
				function (req) {
					return $author$project$StateExport$legalFree(req);
				});
		case 'rules':
			return $elm$core$Maybe$Just(
				A2(
					$elm$core$Result$withDefault,
					A2($author$project$StateExport$failure, id, 'rules needs the markdown text.'),
					A2(
						$elm$core$Result$map,
						function (markdown) {
							var result = A2(
								$author$project$Docs$rules,
								markdown,
								$elm$core$Result$toMaybe(
									A2(
										$elm$json$Json$Decode$decodeValue,
										A2($elm$json$Json$Decode$field, 'section', $elm$json$Json$Decode$string),
										value)));
							return A2(
								$author$project$StateExport$success,
								id,
								$elm$json$Json$Encode$object(
									_List_fromArray(
										[
											_Utils_Tuple2(
											'text',
											$elm$json$Json$Encode$string(result.text)),
											_Utils_Tuple2(
											'titles',
											A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, result.titles)),
											_Utils_Tuple2(
											'found',
											$elm$json$Json$Encode$bool(result.found))
										])));
						},
						A2(
							$elm$json$Json$Decode$decodeValue,
							A2($elm$json$Json$Decode$field, 'markdown', $elm$json$Json$Decode$string),
							value))));
		default:
			return $elm$core$Maybe$Nothing;
	}
};
var $author$project$StateExport$response = _Platform_outgoingPort('response', $elm$core$Basics$identity);
var $author$project$GameLog$positionText = F2(
	function (section, group) {
		return $elm$core$String$fromInt(section) + ('.' + $elm$core$String$fromInt(group));
	});
var $author$project$GameLog$encodeSearch = function (found) {
	return $elm$json$Json$Encode$object(
		_List_fromArray(
			[
				_Utils_Tuple2(
				'query',
				$elm$json$Json$Encode$string(found.query)),
				_Utils_Tuple2(
				'steps',
				$elm$json$Json$Encode$int(found.steps)),
				_Utils_Tuple2(
				'shown',
				$elm$json$Json$Encode$int(
					$elm$core$List$length(found.hits))),
				_Utils_Tuple2(
				'hits',
				A2(
					$elm$json$Json$Encode$list,
					function (h) {
						return $elm$json$Json$Encode$object(
							_List_fromArray(
								[
									_Utils_Tuple2(
									'position',
									$elm$json$Json$Encode$string(
										A2($author$project$GameLog$positionText, h.section, h.group))),
									_Utils_Tuple2(
									'section',
									$elm$json$Json$Encode$int(h.section)),
									_Utils_Tuple2(
									'group',
									$elm$json$Json$Encode$int(h.group)),
									_Utils_Tuple2(
									'title',
									$elm$json$Json$Encode$string(h.title)),
									_Utils_Tuple2(
									'step',
									$elm$json$Json$Encode$string(h.step)),
									_Utils_Tuple2(
									'matches',
									A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, h.matches))
								]));
					},
					found.hits))
			]));
};
var $author$project$StateExport$countsOf = F2(
	function (players, known) {
		var side = F4(
			function (hand, deck, discard, prizes) {
				return {
					deck: deck,
					discard: discard,
					hand: $elm$core$List$length(hand),
					prizes: prizes
				};
			});
		return _List_fromArray(
			[
				_Utils_Tuple2(
				players.red,
				A4(side, known.hand.red, known.piles.deckRed, known.piles.discardRed, known.piles.prizesRed)),
				_Utils_Tuple2(
				players.blue,
				A4(side, known.hand.blue, known.piles.deckBlue, known.piles.discardBlue, known.piles.prizesBlue))
			]);
	});
var $author$project$Instances$cardOf = F2(
	function (state, iid) {
		return A2($elm$core$Dict$get, iid, state.cards);
	});
var $elm$core$Dict$union = F2(
	function (t1, t2) {
		return A3($elm$core$Dict$foldl, $elm$core$Dict$insert, t2, t1);
	});
var $author$project$StateExport$damageChanges = F2(
	function (before, after) {
		var total = function (iid) {
			return A2(
				$elm$core$Maybe$withDefault,
				0,
				A2($elm$core$Dict$get, iid, after.damage));
		};
		var name = function (iid) {
			var _v0 = A2($author$project$Instances$cardOf, after.instances, iid);
			if (_v0.$ === 'Just') {
				var card = _v0.a;
				return card.name;
			} else {
				return A2(
					$elm$core$Maybe$withDefault,
					'?',
					A2(
						$elm$core$Maybe$map,
						function ($) {
							return $.name;
						},
						A2($author$project$Instances$cardOf, before.instances, iid)));
			}
		};
		return A2(
			$elm$core$List$filterMap,
			function (iid) {
				var delta = total(iid) - A2(
					$elm$core$Maybe$withDefault,
					0,
					A2($elm$core$Dict$get, iid, before.damage));
				return (!delta) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
					{
						delta: delta,
						pokemon: name(iid),
						total: total(iid)
					});
			},
			$elm$core$Dict$keys(
				A2($elm$core$Dict$union, before.damage, after.damage)));
	});
var $elm$core$Set$Set_elm_builtin = function (a) {
	return {$: 'Set_elm_builtin', a: a};
};
var $elm$core$Set$empty = $elm$core$Set$Set_elm_builtin($elm$core$Dict$empty);
var $author$project$Main$emptyAttachments = _List_Nil;
var $author$project$Main$emptyDiscard = {blue: _List_Nil, red: _List_Nil};
var $author$project$Main$emptyHand = {blue: _List_Nil, red: _List_Nil};
var $author$project$Instances$emptyInstances = {active: $elm$core$Dict$empty, bench: $elm$core$Dict$empty, cards: $elm$core$Dict$empty, evolvedFrom: $elm$core$Dict$empty, lastMoved: $elm$core$Dict$empty, nextId: 0};
var $author$project$Main$emptyPiles = {buriedBlue: 0, buriedRed: 0, deckBlue: 60, deckRed: 60, discardBlue: 0, discardRed: 0, prizesBlue: 0, prizesRed: 0};
var $author$project$Main$emptyKnown = {
	attachments: $author$project$Main$emptyAttachments,
	damage: $elm$core$Dict$empty,
	deckTop: $elm$core$Dict$empty,
	discard: $author$project$Main$emptyDiscard,
	hand: $author$project$Main$emptyHand,
	instances: $author$project$Instances$emptyInstances,
	piles: $author$project$Main$emptyPiles,
	preEvo: $elm$core$Set$empty,
	stadium: $elm$core$Maybe$Nothing,
	stadiumCard: $elm$core$Maybe$Nothing,
	totals: {blue: 60, red: 60}
};
var $author$project$StateExport$zoneName = function (zone) {
	switch (zone.$) {
		case 'ZHand':
			return 'hand';
		case 'ZDeck':
			return 'deck';
		case 'ZDiscard':
			return 'discard';
		case 'ZPrizes':
			return 'prizes';
		case 'ZActive':
			return 'active';
		case 'ZBench':
			return 'bench';
		case 'ZBuried':
			return 'under a Pokémon';
		case 'ZStadium':
			return 'stadium';
		default:
			return 'unknown';
	}
};
var $author$project$StateExport$gameLogMove = function (move) {
	return {
		cards: A2(
			$elm$core$List$map,
			function ($) {
				return $.name;
			},
			move.cards),
		count: move.count,
		from: $author$project$StateExport$zoneName(move.from),
		inferred: move.inferred,
		player: move.player,
		to: $author$project$StateExport$zoneName(move.to)
	};
};
var $author$project$StateExport$allActions = function (group) {
	return A2(
		$elm$core$List$cons,
		group.action,
		A2(
			$elm$core$List$concatMap,
			function (detail) {
				return A2(
					$elm$core$List$cons,
					detail.action,
					A2(
						$elm$core$List$map,
						function ($) {
							return $.action;
						},
						detail.bullets));
			},
			group.details));
};
var $author$project$StateExport$markers = function (group) {
	var tag = function (action) {
		switch (action.$) {
			case 'UsedAttack':
				var a = action.a;
				return $elm$core$Maybe$Just(
					'used ' + (a.move + function () {
						var _v1 = a.target;
						if (_v1.$ === 'Just') {
							var t = _v1.a;
							return ' (' + ($elm$core$String$fromInt(t.damage) + ' damage)');
						} else {
							return '';
						}
					}()));
			case 'KnockedOut':
				var p = action.a;
				return $elm$core$Maybe$Just('KO ' + p.pokemon.card.name);
			case 'TookPrize':
				var p = action.a;
				return $elm$core$Maybe$Just(
					'prize x' + $elm$core$String$fromInt(p.count));
			case 'PlayedStadium':
				var c = action.a;
				return $elm$core$Maybe$Just('stadium ' + c.card.name);
			case 'Evolved':
				var e = action.a;
				return $elm$core$Maybe$Just('evolve ' + e.to.name);
			case 'Retreated':
				var r = action.a;
				return $elm$core$Maybe$Just('retreat ' + r.card.name);
			default:
				return $elm$core$Maybe$Nothing;
		}
	};
	return _Utils_ap(
		A2(
			$elm$core$List$filterMap,
			tag,
			$author$project$StateExport$allActions(group)),
		$elm$core$List$isEmpty(group.problems) ? _List_Nil : _List_fromArray(
			['problem']));
};
var $author$project$StateExport$sectionTitle = F2(
	function (replay, index) {
		var _v0 = $elm$core$List$head(
			A2($elm$core$List$drop, index, replay.sections));
		if (_v0.$ === 'Just') {
			switch (_v0.a.$) {
				case 'SetupSection':
					return 'Setup';
				case 'TurnSection':
					var _v1 = _v0.a;
					var turn = _v1.a;
					return 'Turn ' + ($elm$core$String$fromInt(turn.number) + (' — ' + turn.player));
				case 'CheckupSection':
					return 'Pokémon Checkup';
				default:
					var result = _v0.a.a;
					return 'Result: ' + (result.winner + (' won (' + (result.reason + ')')));
			}
		} else {
			return '';
		}
	});
var $author$project$StateExport$stepLines = function (group) {
	return A2(
		$elm$core$List$cons,
		group.raw,
		A2(
			$elm$core$List$concatMap,
			function (detail) {
				return A2(
					$elm$core$List$cons,
					'- ' + detail.raw,
					A2(
						$elm$core$List$map,
						function (bullet) {
							return '   • ' + bullet.raw;
						},
						detail.bullets));
			},
			group.details));
};
var $author$project$StateExport$turnRules = F2(
	function (replay, index) {
		var _v0 = $elm$core$List$head(
			A2($elm$core$List$drop, index, replay.sections));
		if ((_v0.$ === 'Just') && (_v0.a.$ === 'TurnSection')) {
			var _v1 = _v0.a;
			var turn = _v1.a;
			return (turn.number === 1) ? 'first player\'s first turn: NO Supporter, NO attack, NO evolving' : ((turn.number === 2) ? 'second player\'s first turn: no evolving (Supporter and attack are allowed)' : '');
		} else {
			return '';
		}
	});
var $author$project$StateExport$gameLog = function (prepared) {
	var withBefore = A3(
		$elm$core$List$map2,
		$elm$core$Tuple$pair,
		A2(
			$elm$core$List$cons,
			$author$project$Main$emptyKnown,
			A2(
				$elm$core$List$map,
				function ($) {
					return $.known;
				},
				prepared.entries)),
		prepared.entries);
	return {
		sections: A2(
			$elm$core$List$map,
			function (index) {
				return {
					index: index,
					steps: A2(
						$elm$core$List$map,
						function (_v1) {
							var before = _v1.a;
							var e = _v1.b;
							return {
								ambiguities: $elm$core$List$length(e.enriched.choicePoints),
								counts: A2($author$project$StateExport$countsOf, prepared.players, e.known),
								damage: A2($author$project$StateExport$damageChanges, before, e.known),
								group: e.group,
								lines: $author$project$StateExport$stepLines(e.enriched),
								markers: $author$project$StateExport$markers(e.enriched),
								moves: A2($elm$core$List$map, $author$project$StateExport$gameLogMove, e.enriched.moves),
								problems: A2(
									$elm$core$List$map,
									function ($) {
										return $.message;
									},
									e.enriched.problems)
							};
						},
						A2(
							$elm$core$List$filter,
							function (_v0) {
								var e = _v0.b;
								return _Utils_eq(e.section, index);
							},
							withBefore)),
					title: _Utils_ap(
						A2($author$project$StateExport$sectionTitle, prepared.replay, index),
						function () {
							var _v2 = A2($author$project$StateExport$turnRules, prepared.replay, index);
							if (_v2 === '') {
								return '';
							} else {
								var rules = _v2;
								return ' [' + (rules + ']');
							}
						}())
				};
			},
			A2(
				$elm$core$List$range,
				0,
				$elm$core$List$length(prepared.replay.sections) - 1))
	};
};
var $author$project$StateExport$encodeTurn = function (turn) {
	return $elm$json$Json$Encode$object(
		_List_fromArray(
			[
				_Utils_Tuple2(
				'player',
				$elm$json$Json$Encode$string(turn.player)),
				_Utils_Tuple2(
				'number',
				$elm$json$Json$Encode$int(turn.number)),
				_Utils_Tuple2(
				'firstPlayer',
				$elm$json$Json$Encode$string(turn.firstPlayer)),
				_Utils_Tuple2(
				'alreadyThisTurn',
				$elm$json$Json$Encode$object(
					_List_fromArray(
						[
							_Utils_Tuple2(
							'energyAttached',
							$elm$json$Json$Encode$bool(turn.energyAttached)),
							_Utils_Tuple2(
							'supporterPlayed',
							$elm$json$Json$Encode$bool(turn.supporterPlayed)),
							_Utils_Tuple2(
							'stadiumPlayed',
							$elm$json$Json$Encode$bool(turn.stadiumPlayed)),
							_Utils_Tuple2(
							'retreated',
							$elm$json$Json$Encode$bool(turn.retreated)),
							_Utils_Tuple2(
							'attacked',
							$elm$json$Json$Encode$bool(turn.attacked))
						]))),
				_Utils_Tuple2(
				'stillAllowedThisTurn',
				A2(
					$elm$json$Json$Encode$list,
					$elm$json$Json$Encode$string,
					$author$project$PlanCheck$remaining(turn)))
			]));
};
var $author$project$StateExport$hiddenCards = F2(
	function (position, player) {
		return _Utils_eq(player, position.red.player) ? position.red.hand.unknown : position.blue.hand.unknown;
	});
var $author$project$Instances$slotOf = F2(
	function (state, iid) {
		return A2(
			$elm$core$Maybe$map,
			function (c) {
				return {card: c, instance: iid};
			},
			A2($elm$core$Dict$get, iid, state.cards));
	});
var $author$project$Instances$activeSlot = F2(
	function (state, player) {
		return A2(
			$elm$core$Maybe$andThen,
			$author$project$Instances$slotOf(state),
			A2($elm$core$Dict$get, player, state.active));
	});
var $author$project$Instances$benchIds = F2(
	function (state, player) {
		return A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2($elm$core$Dict$get, player, state.bench));
	});
var $author$project$Instances$benchSlots = F2(
	function (state, player) {
		return A2(
			$elm$core$List$filterMap,
			$author$project$Instances$slotOf(state),
			A2($author$project$Instances$benchIds, state, player));
	});
var $author$project$StateExport$instancesOf = F2(
	function (player, entry) {
		var known = entry.known;
		var slots = _Utils_ap(
			A2(
				$elm$core$Maybe$withDefault,
				_List_Nil,
				A2(
					$elm$core$Maybe$map,
					$elm$core$List$singleton,
					A2($author$project$Instances$activeSlot, known.instances, player))),
			A2($author$project$Instances$benchSlots, known.instances, player));
		return A2(
			$elm$core$List$map,
			function ($) {
				return $.instance;
			},
			slots);
	});
var $author$project$LegalActions$isListed = F2(
	function (options, played) {
		return A2(
			$elm$core$List$any,
			function (o) {
				return _Utils_eq(o.kind, played.kind) && ((_Utils_eq(played.card, $elm$core$Maybe$Nothing) || _Utils_eq(o.card, played.card)) && function () {
					var _v0 = played.target;
					if (_v0.$ === 'Just') {
						var name = _v0.a;
						return A2(
							$elm$core$List$any,
							function (t) {
								return _Utils_eq(t.name, name);
							},
							o.targets);
					} else {
						return true;
					}
				}());
			},
			options);
	});
var $elm$core$Maybe$map2 = F3(
	function (func, ma, mb) {
		if (ma.$ === 'Nothing') {
			return $elm$core$Maybe$Nothing;
		} else {
			var a = ma.a;
			if (mb.$ === 'Nothing') {
				return $elm$core$Maybe$Nothing;
			} else {
				var b = mb.a;
				return $elm$core$Maybe$Just(
					A2(func, a, b));
			}
		}
	});
var $author$project$StateExport$missingStep = F3(
	function (prepared, sectionIndex, groupIndex) {
		return 'There is no step at section ' + ($elm$core$String$fromInt(sectionIndex) + (', group ' + ($elm$core$String$fromInt(groupIndex) + ('. The replay has ' + ($elm$core$String$fromInt(
			$elm$core$List$length(prepared.replay.sections)) + (' sections (0 to ' + ($elm$core$String$fromInt(
			$elm$core$List$length(prepared.replay.sections) - 1) + ').')))))));
	});
var $author$project$Main$applyActionToConditions = F2(
	function (action, state) {
		switch (action.$) {
			case 'ConditionApplied':
				var pokemon = action.a.pokemon;
				var condition = action.a.condition;
				var _v1 = pokemon.instance;
				if (_v1.$ === 'Just') {
					var iid = _v1.a;
					return A3(
						$elm$core$Dict$update,
						iid,
						function (ex) {
							return $elm$core$Maybe$Just(
								A2(
									$elm$core$List$cons,
									condition,
									A2(
										$elm$core$List$filter,
										$elm$core$Basics$neq(condition),
										A2($elm$core$Maybe$withDefault, _List_Nil, ex))));
						},
						state);
				} else {
					return state;
				}
			case 'ConditionRemoved':
				var pokemon = action.a.pokemon;
				var condition = action.a.condition;
				var _v2 = pokemon.instance;
				if (_v2.$ === 'Just') {
					var iid = _v2.a;
					return A3(
						$elm$core$Dict$update,
						iid,
						$elm$core$Maybe$map(
							$elm$core$List$filter(
								$elm$core$Basics$neq(condition))),
						state);
				} else {
					return state;
				}
			default:
				return state;
		}
	});
var $author$project$Main$applyGroupToConditions = F2(
	function (group, state) {
		var cleared = A3(
			$elm$core$List$foldl,
			F2(
				function (effect, st) {
					if (effect.$ === 'LeftActiveSpot') {
						var pokemon = effect.a;
						var _v1 = pokemon.instance;
						if (_v1.$ === 'Just') {
							var iid = _v1.a;
							return A2($elm$core$Dict$remove, iid, st);
						} else {
							return st;
						}
					} else {
						return st;
					}
				}),
			state,
			group.effects);
		var state1 = A2($author$project$Main$applyActionToConditions, group.action, cleared);
		return A3(
			$elm$core$List$foldl,
			F2(
				function (detail, s) {
					var s1 = A2($author$project$Main$applyActionToConditions, detail.action, s);
					return A3(
						$elm$core$List$foldl,
						F2(
							function (bullet, bs) {
								return A2($author$project$Main$applyActionToConditions, bullet.action, bs);
							}),
						s1,
						detail.bullets);
				}),
			state1,
			group.details);
	});
var $author$project$Main$emptyConditions = $elm$core$Dict$empty;
var $author$project$Main$computeConditions = F2(
	function (players, groups) {
		return A3($elm$core$List$foldl, $author$project$Main$applyGroupToConditions, $author$project$Main$emptyConditions, groups);
	});
var $author$project$Main$applyGroupToPrizeCards = F3(
	function (red, state, group) {
		var _v0 = group.action;
		if (_v0.$ === 'TookPrize') {
			var player = _v0.a.player;
			var taken = A2(
				$elm$core$List$filterMap,
				function (d) {
					var _v1 = d.action;
					if (_v1.$ === 'CardAddedToHand') {
						var info = _v1.a;
						return _Utils_eq(info.player, player) ? $elm$core$Maybe$Just(info.card) : $elm$core$Maybe$Nothing;
					} else {
						return $elm$core$Maybe$Nothing;
					}
				},
				group.details);
			return _Utils_eq(player, red) ? _Utils_update(
				state,
				{
					red: _Utils_ap(state.red, taken)
				}) : _Utils_update(
				state,
				{
					blue: _Utils_ap(state.blue, taken)
				});
		} else {
			return state;
		}
	});
var $author$project$Main$emptyPrizeCards = {blue: _List_Nil, red: _List_Nil};
var $author$project$Main$computePrizeCards = F2(
	function (players, groups) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (group, st) {
					return A3($author$project$Main$applyGroupToPrizeCards, players.red, st, group);
				}),
			$author$project$Main$emptyPrizeCards,
			groups);
	});
var $author$project$Main$lookupAttachments = F2(
	function (state, iid) {
		return A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2(
				$elm$core$Maybe$map,
				function ($) {
					return $.items;
				},
				$elm$core$List$head(
					A2(
						$elm$core$List$filter,
						function (e) {
							return _Utils_eq(e.instanceId, iid);
						},
						state))));
	});
var $author$project$Main$lookupConditions = F2(
	function (state, iid) {
		return A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2($elm$core$Dict$get, iid, state));
	});
var $author$project$Instances$preEvolutions = F2(
	function (state, iid) {
		return A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2($elm$core$Dict$get, iid, state.evolvedFrom));
	});
var $author$project$StateExport$sideOf = function (known) {
	return function (conditions) {
		return function (player) {
			return function (takenPrizes) {
				return function (hand) {
					return function (deck) {
						return function (discardCount) {
							return function (discardCards) {
								return function (prizesLeft) {
									return function (buried) {
										var pokemon = function (slot) {
											return {
												attached: A2($author$project$Main$lookupAttachments, known.attachments, slot.instance),
												card: slot.card,
												conditions: A2($author$project$Main$lookupConditions, conditions, slot.instance),
												damage: A2(
													$elm$core$Maybe$withDefault,
													0,
													A2($elm$core$Dict$get, slot.instance, known.damage)),
												evolvedFrom: A2($author$project$Instances$preEvolutions, known.instances, slot.instance),
												instance: slot.instance
											};
										};
										return {
											active: A2(
												$elm$core$Maybe$map,
												pokemon,
												A2($author$project$Instances$activeSlot, known.instances, player)),
											bench: A2(
												$elm$core$List$map,
												pokemon,
												A2($author$project$Instances$benchSlots, known.instances, player)),
											buried: buried,
											deck: deck,
											discard: discardCards,
											discardCount: discardCount,
											hand: {
												known: A2($elm$core$List$filterMap, $elm$core$Basics$identity, hand),
												unknown: $elm$core$List$length(
													A2(
														$elm$core$List$filter,
														function (c) {
															return _Utils_eq(c, $elm$core$Maybe$Nothing);
														},
														hand))
											},
											player: player,
											prizesLeft: prizesLeft,
											prizesTaken: A2($elm$core$Maybe$withDefault, _List_Nil, takenPrizes)
										};
									};
								};
							};
						};
					};
				};
			};
		};
	};
};
var $author$project$StateExport$momentAt = F3(
	function (prepared, sectionIndex, groupIndex) {
		var upTo = A2(
			$elm$core$List$filter,
			function (e) {
				return !_Utils_eq(
					A2(
						$elm$core$Basics$compare,
						_Utils_Tuple2(e.section, e.group),
						_Utils_Tuple2(sectionIndex, groupIndex)),
					$elm$core$Basics$GT);
			},
			prepared.entries);
		var _v0 = $elm$core$List$head(
			A2(
				$elm$core$List$filter,
				function (e) {
					return _Utils_eq(e.section, sectionIndex) && _Utils_eq(e.group, groupIndex);
				},
				upTo));
		if (_v0.$ === 'Nothing') {
			return $elm$core$Result$Err(
				A3($author$project$StateExport$missingStep, prepared, sectionIndex, groupIndex));
		} else {
			var current = _v0.a;
			var players = prepared.players;
			var known = current.known;
			var groups = A2(
				$elm$core$List$map,
				function ($) {
					return $.enriched;
				},
				upTo);
			var prizes = A2($author$project$Main$computePrizeCards, prepared.players, groups);
			var conditions = A2($author$project$Main$computeConditions, prepared.players, groups);
			return $elm$core$Result$Ok(
				{
					entry: current,
					position: {
						blue: $author$project$StateExport$sideOf(known)(conditions)(players.blue)(
							$elm$core$Maybe$Just(prizes.blue))(known.hand.blue)(known.piles.deckBlue)(known.piles.discardBlue)(known.discard.blue)(known.piles.prizesBlue)(known.piles.buriedBlue),
						red: $author$project$StateExport$sideOf(known)(conditions)(players.red)(
							$elm$core$Maybe$Just(prizes.red))(known.hand.red)(known.piles.deckRed)(known.piles.discardRed)(known.discard.red)(known.piles.prizesRed)(known.piles.buriedRed),
						stadium: A2(
							$elm$core$Maybe$map,
							function (st) {
								return {card: st.card, otherHalves: st.others, player: st.player};
							},
							known.stadiumCard)
					}
				});
		}
	});
var $author$project$Action$BenchSpot = {$: 'BenchSpot'};
var $author$project$StateExport$isAttackName = F3(
	function (facts, card, move) {
		return A2(
			$elm$core$Maybe$withDefault,
			false,
			A2(
				$elm$core$Maybe$map,
				function (f) {
					return A2(
						$elm$core$List$any,
						function (a) {
							return _Utils_eq(a.name, move);
						},
						f.attacks);
				},
				A2($elm$core$Dict$get, card.id, facts)));
	});
var $author$project$StateExport$playedAt = F3(
	function (facts, player, action) {
		var subtypeOf = function (card) {
			return A2(
				$elm$core$Maybe$withDefault,
				_List_Nil,
				A2(
					$elm$core$Maybe$map,
					function ($) {
						return $.subtypes;
					},
					A2($elm$core$Dict$get, card.id, facts)));
		};
		var played = F3(
			function (kind, card, target) {
				return $elm$core$Maybe$Just(
					{card: card, kind: kind, target: target});
			});
		var categoryOf = function (card) {
			return A2(
				$elm$core$Maybe$withDefault,
				'',
				A2(
					$elm$core$Maybe$map,
					function ($) {
						return $.category;
					},
					A2($elm$core$Dict$get, card.id, facts)));
		};
		switch (action.$) {
			case 'Attached':
				var x = action.a;
				return (!_Utils_eq(x.player, player)) ? $elm$core$Maybe$Nothing : ((categoryOf(x.item) === 'energy') ? A3(
					played,
					'attach',
					$elm$core$Maybe$Just(x.item.name),
					$elm$core$Maybe$Just(x.target.card.name)) : (A2(
					$elm$core$List$member,
					'Tool',
					subtypeOf(x.item)) ? A3(
					played,
					'tool',
					$elm$core$Maybe$Just(x.item.name),
					$elm$core$Maybe$Just(x.target.card.name)) : $elm$core$Maybe$Nothing));
			case 'PlayedPokemon':
				var x = action.a;
				return ((!_Utils_eq(x.player, player)) || (!_Utils_eq(x.position, $author$project$Action$BenchSpot))) ? $elm$core$Maybe$Nothing : ((!_Utils_eq(
					$elm$core$Maybe$Nothing,
					A2(
						$elm$core$Maybe$andThen,
						function ($) {
							return $.evolvesFrom;
						},
						A2($elm$core$Dict$get, x.card.id, facts)))) ? A3(played, 'ability', $elm$core$Maybe$Nothing, $elm$core$Maybe$Nothing) : A3(
					played,
					'bench',
					$elm$core$Maybe$Just(x.card.name),
					$elm$core$Maybe$Nothing));
			case 'Evolved':
				var x = action.a;
				return _Utils_eq(x.player, player) ? A3(
					played,
					'evolve',
					$elm$core$Maybe$Just(x.to.name),
					$elm$core$Maybe$Just(x.from.name)) : $elm$core$Maybe$Nothing;
			case 'PlayedStadium':
				var x = action.a;
				return _Utils_eq(x.player, player) ? A3(
					played,
					'stadium',
					$elm$core$Maybe$Just(x.card.name),
					$elm$core$Maybe$Nothing) : $elm$core$Maybe$Nothing;
			case 'PlayedTrainer':
				var x = action.a;
				return (!_Utils_eq(x.player, player)) ? $elm$core$Maybe$Nothing : (A2(
					$elm$core$List$member,
					'Supporter',
					subtypeOf(x.card)) ? A3(
					played,
					'supporter',
					$elm$core$Maybe$Just(x.card.name),
					$elm$core$Maybe$Nothing) : (A2(
					$elm$core$List$member,
					'Item',
					subtypeOf(x.card)) ? A3(
					played,
					'item',
					$elm$core$Maybe$Just(x.card.name),
					$elm$core$Maybe$Nothing) : $elm$core$Maybe$Nothing));
			case 'Retreated':
				var x = action.a;
				return _Utils_eq(x.player, player) ? A3(
					played,
					'retreat',
					$elm$core$Maybe$Just(x.card.name),
					$elm$core$Maybe$Nothing) : $elm$core$Maybe$Nothing;
			case 'UsedAttack':
				var x = action.a;
				return (!_Utils_eq(x.attacker.player, player)) ? $elm$core$Maybe$Nothing : (A3($author$project$StateExport$isAttackName, facts, x.attacker.card, x.move) ? A3(
					played,
					'attack',
					$elm$core$Maybe$Just(x.move),
					$elm$core$Maybe$Nothing) : (A2(
					$elm$core$Maybe$withDefault,
					false,
					A2(
						$elm$core$Maybe$map,
						function (f) {
							return A2(
								$elm$core$List$any,
								function (a) {
									return _Utils_eq(a.name, x.move);
								},
								f.abilities);
						},
						A2($elm$core$Dict$get, x.attacker.card.id, facts))) ? A3(
					played,
					'ability',
					$elm$core$Maybe$Just(x.move),
					$elm$core$Maybe$Nothing) : A3(played, 'effect', $elm$core$Maybe$Nothing, $elm$core$Maybe$Nothing)));
			case 'TurnEnded':
				var x = action.a;
				return _Utils_eq(x.player, player) ? A3(played, 'pass', $elm$core$Maybe$Nothing, $elm$core$Maybe$Nothing) : $elm$core$Maybe$Nothing;
			default:
				return $elm$core$Maybe$Nothing;
		}
	});
var $author$project$StateExport$stepCards = function (group) {
	return _Utils_ap(
		A2(
			$elm$core$List$concatMap,
			function ($) {
				return $.cards;
			},
			group.moves),
		A2(
			$elm$core$List$map,
			function ($) {
				return $.card;
			},
			group.choicePoints));
};
var $author$project$StateExport$topCards = function (action) {
	switch (action.$) {
		case 'Attached':
			var x = action.a;
			return _List_fromArray(
				[x.item]);
		case 'PlayedTrainer':
			var x = action.a;
			return _List_fromArray(
				[x.card]);
		case 'UsedAttack':
			var x = action.a;
			return _List_fromArray(
				[x.attacker.card]);
		default:
			return _List_Nil;
	}
};
var $author$project$StateExport$turnState = F5(
	function (facts, prepared, turnInfo, steps, atStart) {
		var topLevel = A2(
			$elm$core$List$map,
			function (e) {
				return e.enriched.action;
			},
			steps);
		var used = function (test) {
			return A2($elm$core$List$any, test, topLevel);
		};
		var subtype = F2(
			function (name, card) {
				return A2(
					$elm$core$Maybe$withDefault,
					false,
					A2(
						$elm$core$Maybe$map,
						function (f) {
							return A2($elm$core$List$member, name, f.subtypes);
						},
						A2($elm$core$Dict$get, card.id, facts)));
			});
		var mine = function (player) {
			return _Utils_eq(player, turnInfo.player);
		};
		var playedStadium = function (action) {
			if (action.$ === 'PlayedStadium') {
				var x = action.a;
				return mine(x.player);
			} else {
				return false;
			}
		};
		var playedSupporter = function (action) {
			if (action.$ === 'PlayedTrainer') {
				var x = action.a;
				return mine(x.player) && A2(subtype, 'Supporter', x.card);
			} else {
				return false;
			}
		};
		var retreated = function (action) {
			if (action.$ === 'Retreated') {
				var x = action.a;
				return mine(x.player);
			} else {
				return false;
			}
		};
		var firstPlayer = A2(
			$elm$core$Maybe$withDefault,
			turnInfo.player,
			$elm$core$List$head(
				A2(
					$elm$core$List$filterMap,
					function (s) {
						if (s.$ === 'TurnSection') {
							var t = s.a;
							return (t.number === 1) ? $elm$core$Maybe$Just(t.player) : $elm$core$Maybe$Nothing;
						} else {
							return $elm$core$Maybe$Nothing;
						}
					},
					prepared.replay.sections)));
		var category = F2(
			function (name, card) {
				return A2(
					$elm$core$Maybe$withDefault,
					false,
					A2(
						$elm$core$Maybe$map,
						function (f) {
							return _Utils_eq(f.category, name);
						},
						A2($elm$core$Dict$get, card.id, facts)));
			});
		var attacked = function (action) {
			if (action.$ === 'UsedAttack') {
				var x = action.a;
				return mine(x.attacker.player) && A3($author$project$StateExport$isAttackName, facts, x.attacker.card, x.move);
			} else {
				return false;
			}
		};
		var attachedEnergy = function (action) {
			if (action.$ === 'Attached') {
				var x = action.a;
				return mine(x.player) && A2(category, 'energy', x.item);
			} else {
				return false;
			}
		};
		return {
			attacked: used(attacked),
			energyAttached: used(attachedEnergy),
			evolved: A2(
				$elm$core$List$filterMap,
				function (a) {
					if (a.$ === 'Evolved') {
						var x = a.a;
						return x.instance;
					} else {
						return $elm$core$Maybe$Nothing;
					}
				},
				A2(
					$elm$core$List$concatMap,
					function (e) {
						return $author$project$StateExport$allActions(e.enriched);
					},
					steps)),
			firstPlayer: firstPlayer,
			inPlayAtStart: atStart,
			number: turnInfo.number,
			player: turnInfo.player,
			retreated: used(retreated),
			stadiumPlayed: used(playedStadium),
			supporterPlayed: used(playedSupporter)
		};
	});
var $author$project$StateExport$legalStep = F4(
	function (prepared, facts, section, group) {
		var _v0 = $elm$core$List$head(
			A2($elm$core$List$drop, section, prepared.replay.sections));
		if ((_v0.$ === 'Just') && (_v0.a.$ === 'TurnSection')) {
			var _v1 = _v0.a;
			var turnInfo = _v1.a;
			var entries = prepared.entries;
			var index = A2(
				$elm$core$Maybe$map,
				$elm$core$Tuple$first,
				$elm$core$List$head(
					A2(
						$elm$core$List$filter,
						function (_v4) {
							var e = _v4.b;
							return _Utils_eq(e.section, section) && _Utils_eq(e.group, group);
						},
						A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, entries))));
			if (index.$ === 'Nothing') {
				return $elm$core$Result$Err(
					A3($author$project$StateExport$missingStep, prepared, section, group));
			} else {
				if (!index.a) {
					return $elm$core$Result$Err('There is nothing before the first step of the game.');
				} else {
					var i = index.a;
					var thisTurnBefore = A2(
						$elm$core$List$filter,
						function (e) {
							return _Utils_eq(e.section, section) && (_Utils_cmp(e.group, group) < 0);
						},
						entries);
					var startOfTurn = $elm$core$List$head(
						$elm$core$List$reverse(
							A2(
								$elm$core$List$filter,
								function (e) {
									return _Utils_cmp(e.section, section) < 0;
								},
								entries)));
					return A2(
						$elm$core$Maybe$withDefault,
						$elm$core$Result$Err('There is no step before that one.'),
						A3(
							$elm$core$Maybe$map2,
							F2(
								function (cur, prior) {
									return A2(
										$elm$core$Result$map,
										function (moment) {
											var turn = A5(
												$author$project$StateExport$turnState,
												facts,
												prepared,
												turnInfo,
												thisTurnBefore,
												A2(
													$elm$core$Maybe$withDefault,
													_List_Nil,
													A2(
														$elm$core$Maybe$map,
														$author$project$StateExport$instancesOf(turnInfo.player),
														startOfTurn)));
											var position = moment.position;
											var result = A3($author$project$LegalActions$legalActions, facts, turn, position);
											var played = A3($author$project$StateExport$playedAt, facts, turnInfo.player, cur.enriched.action);
											return {
												cur: cur,
												listed: function () {
													if (played.$ === 'Just') {
														var p = played.a;
														return ((A2($author$project$StateExport$hiddenCards, position, turnInfo.player) > 0) && A2(
															$elm$core$List$member,
															p.kind,
															_List_fromArray(
																['attach', 'bench', 'evolve', 'item', 'supporter', 'tool', 'stadium']))) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
															A2($author$project$LegalActions$isListed, result.options, p));
													} else {
														return $elm$core$Maybe$Nothing;
													}
												}(),
												needs: $author$project$StateExport$uniqueCards(
													_Utils_ap(
														$author$project$Position$cardRefs(position),
														A2(
															$elm$core$List$concatMap,
															function (e) {
																return _Utils_ap(
																	$author$project$StateExport$stepCards(e.enriched),
																	$author$project$StateExport$topCards(e.enriched.action));
															},
															_Utils_ap(
																thisTurnBefore,
																_List_fromArray(
																	[cur]))))),
												played: played,
												position: position,
												result: result,
												turn: turn,
												turnInfo: turnInfo
											};
										},
										A3($author$project$StateExport$momentAt, prepared, prior.section, prior.group));
								}),
							$elm$core$List$head(
								A2($elm$core$List$drop, i, entries)),
							$elm$core$List$head(
								A2($elm$core$List$drop, i - 1, entries))));
				}
			}
		} else {
			return $elm$core$Result$Err(
				'Section ' + ($elm$core$String$fromInt(section) + (' (' + (A2($author$project$StateExport$sectionTitle, prepared.replay, section) + ') is not a player\'s turn: legal actions are for a turn\'s steps.'))));
		}
	});
var $author$project$StateExport$legal = F2(
	function (prepared, req) {
		var asked = A2(
			$elm$json$Json$Decode$decodeValue,
			A2($elm$json$Json$Decode$field, 'cards', $author$project$LegalActions$factsDecoder),
			req.params);
		var wantsCards = _Utils_eq(
			$elm$core$Result$toMaybe(asked),
			$elm$core$Maybe$Nothing);
		return A2(
			$elm$core$Result$map,
			function (step) {
				return wantsCards ? $elm$json$Json$Encode$object(
					_List_fromArray(
						[
							_Utils_Tuple2(
							'needCards',
							A2($elm$json$Json$Encode$list, $author$project$StateExport$encodeCard, step.needs))
						])) : $elm$json$Json$Encode$object(
					_Utils_ap(
						_List_fromArray(
							[
								_Utils_Tuple2(
								'position',
								$elm$json$Json$Encode$object(
									_List_fromArray(
										[
											_Utils_Tuple2(
											'section',
											$elm$json$Json$Encode$int(req.section)),
											_Utils_Tuple2(
											'group',
											$elm$json$Json$Encode$int(req.group)),
											_Utils_Tuple2(
											'sectionTitle',
											$elm$json$Json$Encode$string(
												A2($author$project$StateExport$sectionTitle, prepared.replay, req.section))),
											_Utils_Tuple2(
											'note',
											$elm$json$Json$Encode$string('The options are those right BEFORE this step (the board after the step before it).'))
										]))),
								_Utils_Tuple2(
								'player',
								$elm$json$Json$Encode$string(step.turnInfo.player)),
								_Utils_Tuple2(
								'turn',
								$author$project$StateExport$encodeTurn(step.turn)),
								_Utils_Tuple2(
								'options',
								A2($elm$json$Json$Encode$list, $author$project$LegalActions$encodeOption, step.result.options)),
								_Utils_Tuple2(
								'notes',
								A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, step.result.notes)),
								_Utils_Tuple2(
								'stepPlayed',
								$elm$json$Json$Encode$string(step.cur.enriched.raw))
							]),
						function () {
							var _v0 = step.played;
							if (_v0.$ === 'Just') {
								var p = _v0.a;
								return _List_fromArray(
									[
										_Utils_Tuple2(
										'played',
										$elm$json$Json$Encode$object(
											_List_fromArray(
												[
													_Utils_Tuple2(
													'move',
													$author$project$LegalActions$encodePlayed(p)),
													_Utils_Tuple2(
													'listed',
													A2(
														$elm$core$Maybe$withDefault,
														$elm$json$Json$Encode$null,
														A2($elm$core$Maybe$map, $elm$json$Json$Encode$bool, step.listed)))
												])))
									]);
							} else {
								return _List_Nil;
							}
						}()));
			},
			A4(
				$author$project$StateExport$legalStep,
				prepared,
				A2($elm$core$Result$withDefault, $elm$core$Dict$empty, asked),
				req.section,
				req.group));
	});
var $author$project$Odds$chosenSide = F2(
	function (position, player) {
		if (player.$ === 'Just') {
			var p = player.a;
			return ((p === 'blue') || _Utils_eq(p, position.blue.player)) ? position.blue : position.red;
		} else {
			return position.red;
		}
	});
var $author$project$Odds$stateOf = function (input) {
	var p = $author$project$Odds$poolOf(input);
	var side = p.side;
	var unseen = A2(
		$elm$core$List$filterMap,
		function (c) {
			var copies = A2(
				$elm$core$Maybe$withDefault,
				0,
				A2(
					$elm$core$Dict$get,
					$author$project$Odds$nameKey(c.name),
					p.unseen));
			return (copies > 0) ? $elm$core$Maybe$Just(
				_Utils_Tuple2(c.name, copies)) : $elm$core$Maybe$Nothing;
		},
		p.deck.cards);
	var facts = A2(
		$elm$core$List$cons,
		_Utils_Tuple2(
			'prizes',
			$elm$json$Json$Encode$int(side.prizesLeft)),
		$elm$core$List$isEmpty(input.knownTop) ? _List_Nil : _List_fromArray(
			[
				_Utils_Tuple2(
				'known_top',
				A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, input.knownTop))
			]));
	var encodeCounts = function (pairs) {
		return $elm$json$Json$Encode$object(
			A2(
				$elm$core$List$map,
				function (_v3) {
					var n = _v3.a;
					var c = _v3.b;
					return _Utils_Tuple2(
						n,
						$elm$json$Json$Encode$int(c));
				},
				pairs));
	};
	var decklistGiven = $elm$core$String$trim(input.decklist) !== '';
	var byName = function (names) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (name, acc) {
					return A2(
						$elm$core$List$any,
						function (_v1) {
							var n = _v1.a;
							return _Utils_eq(n, name);
						},
						acc) ? A2(
						$elm$core$List$map,
						function (_v2) {
							var n = _v2.a;
							var c = _v2.b;
							return _Utils_eq(n, name) ? _Utils_Tuple2(n, c + 1) : _Utils_Tuple2(n, c);
						},
						acc) : _Utils_ap(
						acc,
						_List_fromArray(
							[
								_Utils_Tuple2(name, 1)
							]));
				}),
			_List_Nil,
			names);
	};
	var board = A2(
		$elm$core$List$concatMap,
		function (_v0) {
			var pk = _v0.b;
			return A2(
				$elm$core$List$map,
				function ($) {
					return $.name;
				},
				A2(
					$elm$core$List$cons,
					pk.card,
					_Utils_ap(pk.evolvedFrom, pk.attached)));
		},
		$author$project$Position$listPokemon(side));
	return _Utils_ap(
		_List_fromArray(
			[
				_Utils_Tuple2(
				'player',
				$elm$json$Json$Encode$string(side.player)),
				_Utils_Tuple2(
				'pool',
				$elm$json$Json$Encode$object(
					_List_fromArray(
						[
							_Utils_Tuple2(
							'size',
							$elm$json$Json$Encode$int(p.pool)),
							_Utils_Tuple2(
							'deck',
							$elm$json$Json$Encode$int(p.deckCount)),
							_Utils_Tuple2(
							'prizes',
							$elm$json$Json$Encode$int(p.prizes)),
							_Utils_Tuple2(
							'hiddenHand',
							$elm$json$Json$Encode$int(p.hiddenHand))
						]))),
				_Utils_Tuple2(
				'hand',
				$elm$json$Json$Encode$object(
					_List_fromArray(
						[
							_Utils_Tuple2(
							'known',
							encodeCounts(
								byName(
									A2(
										$elm$core$List$map,
										function ($) {
											return $.name;
										},
										side.hand.known)))),
							_Utils_Tuple2(
							'unknownCount',
							$elm$json$Json$Encode$int(side.hand.unknown))
						]))),
				_Utils_Tuple2(
				'board',
				encodeCounts(
					byName(board))),
				_Utils_Tuple2(
				'discard',
				encodeCounts(
					byName(
						A2(
							$elm$core$List$map,
							function ($) {
								return $.name;
							},
							side.discard))))
			]),
		_Utils_ap(
			decklistGiven ? _List_fromArray(
				[
					_Utils_Tuple2(
					'unseenCopies',
					encodeCounts(unseen))
				]) : _List_Nil,
			_List_fromArray(
				[
					_Utils_Tuple2(
					'facts',
					$elm$json$Json$Encode$object(facts)),
					_Utils_Tuple2(
					'warnings',
					A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, p.warnings))
				])));
};
var $author$project$StateExport$oddsState = F2(
	function (prepared, req) {
		return A2(
			$elm$core$Result$map,
			function (moment) {
				var upTo = A2(
					$elm$core$List$filter,
					function (e) {
						return !_Utils_eq(
							A2(
								$elm$core$Basics$compare,
								_Utils_Tuple2(e.section, e.group),
								_Utils_Tuple2(req.section, req.group)),
							$elm$core$Basics$GT);
					},
					prepared.entries);
				var player = A3($author$project$StateExport$optionalParam, req, 'player', $elm$json$Json$Decode$string);
				var side = A2($author$project$Odds$chosenSide, moment.position, player);
				var knownTop = function () {
					var _v0 = A2($elm$core$Dict$get, side.player, moment.entry.known.deckTop);
					if (_v0.$ === 'Nothing') {
						return _List_Nil;
					} else {
						var cardId = _v0.a;
						return A2(
							$elm$core$List$take,
							1,
							$elm$core$List$reverse(
								A2(
									$elm$core$List$filterMap,
									function (a) {
										if (a.$ === 'PutOnTop') {
											var t = a.a;
											return _Utils_eq(t.card.id, cardId) ? $elm$core$Maybe$Just(t.card.name) : $elm$core$Maybe$Nothing;
										} else {
											return $elm$core$Maybe$Nothing;
										}
									},
									A2(
										$elm$core$List$concatMap,
										function (e) {
											return A2(
												$elm$core$List$cons,
												e.enriched.action,
												A2(
													$elm$core$List$map,
													function ($) {
														return $.action;
													},
													e.enriched.details));
										},
										upTo))));
					}
				}();
				return $elm$json$Json$Encode$object(
					A2(
						$elm$core$List$cons,
						_Utils_Tuple2(
							'position',
							$elm$json$Json$Encode$object(
								_List_fromArray(
									[
										_Utils_Tuple2(
										'section',
										$elm$json$Json$Encode$int(req.section)),
										_Utils_Tuple2(
										'group',
										$elm$json$Json$Encode$int(req.group)),
										_Utils_Tuple2(
										'sectionTitle',
										$elm$json$Json$Encode$string(
											A2($author$project$StateExport$sectionTitle, prepared.replay, req.section)))
									]))),
						$author$project$Odds$stateOf(
							{
								decklist: A4($author$project$StateExport$param, req, 'decklist', $elm$json$Json$Decode$string, ''),
								knownTop: knownTop,
								player: player,
								position: moment.position
							})));
			},
			A3($author$project$StateExport$momentAt, prepared, req.section, req.group));
	});
var $author$project$GameLog$parsePosition = function (text) {
	var whole = function (s) {
		return ((!$elm$core$String$isEmpty(s)) && A2($elm$core$String$all, $elm$core$Char$isDigit, s)) ? $elm$core$String$toInt(s) : $elm$core$Maybe$Nothing;
	};
	var bad = $elm$core$Result$Err('\"' + (text + '\" is not a position: use \"7\" (a turn) or \"7.4\" (one step), as the timeline shows them.'));
	var _v0 = A2(
		$elm$core$String$split,
		'.',
		$elm$core$String$trim(text));
	_v0$2:
	while (true) {
		if (_v0.b) {
			if (!_v0.b.b) {
				var s = _v0.a;
				return A2(
					$elm$core$Maybe$withDefault,
					bad,
					A2(
						$elm$core$Maybe$map,
						function (n) {
							return $elm$core$Result$Ok(
								_Utils_Tuple2(n, $elm$core$Maybe$Nothing));
						},
						whole(s)));
			} else {
				if (!_v0.b.b.b) {
					var s = _v0.a;
					var _v1 = _v0.b;
					var g = _v1.a;
					return A2(
						$elm$core$Maybe$withDefault,
						bad,
						A3(
							$elm$core$Maybe$map2,
							F2(
								function (a, b) {
									return $elm$core$Result$Ok(
										_Utils_Tuple2(
											a,
											$elm$core$Maybe$Just(b)));
								}),
							whole(s),
							whole(g)));
				} else {
					break _v0$2;
				}
			}
		} else {
			break _v0$2;
		}
	}
	return bad;
};
var $author$project$StateExport$planAnswer = F2(
	function (prepared, req) {
		var moves = A4(
			$author$project$StateExport$param,
			req,
			'steps',
			$elm$json$Json$Decode$list(
				A6(
					$elm$json$Json$Decode$map5,
					F5(
						function (kind, card, target, gains, discards) {
							return {
								discards: discards,
								gains: gains,
								move: {card: card, kind: kind, target: target}
							};
						}),
					A2($elm$json$Json$Decode$field, 'kind', $elm$json$Json$Decode$string),
					$elm$json$Json$Decode$oneOf(
						_List_fromArray(
							[
								A2(
								$elm$json$Json$Decode$field,
								'card',
								$elm$json$Json$Decode$nullable($elm$json$Json$Decode$string)),
								$elm$json$Json$Decode$succeed($elm$core$Maybe$Nothing)
							])),
					$elm$json$Json$Decode$oneOf(
						_List_fromArray(
							[
								A2(
								$elm$json$Json$Decode$field,
								'target',
								$elm$json$Json$Decode$nullable($elm$json$Json$Decode$string)),
								$elm$json$Json$Decode$succeed($elm$core$Maybe$Nothing)
							])),
					$elm$json$Json$Decode$oneOf(
						_List_fromArray(
							[
								A2(
								$elm$json$Json$Decode$field,
								'gains',
								$elm$json$Json$Decode$list($elm$json$Json$Decode$string)),
								$elm$json$Json$Decode$succeed(_List_Nil)
							])),
					$elm$json$Json$Decode$oneOf(
						_List_fromArray(
							[
								A2(
								$elm$json$Json$Decode$field,
								'discards',
								$elm$json$Json$Decode$list($elm$json$Json$Decode$string)),
								$elm$json$Json$Decode$succeed(_List_Nil)
							])))),
			_List_Nil);
		var asked = A2(
			$elm$json$Json$Decode$decodeValue,
			A2($elm$json$Json$Decode$field, 'cards', $author$project$LegalActions$factsDecoder),
			req.params);
		return A2(
			$elm$core$Result$map,
			function (step) {
				if (asked.$ === 'Err') {
					return $elm$json$Json$Encode$object(
						_List_fromArray(
							[
								_Utils_Tuple2(
								'needCards',
								A2($elm$json$Json$Encode$list, $author$project$StateExport$encodeCard, step.needs))
							]));
				} else {
					var facts = asked.a;
					var results = A4($author$project$PlanCheck$check, facts, step.turn, step.position, moves);
					var firstBad = $elm$core$List$head(
						A2(
							$elm$core$List$filter,
							function (r) {
								return !r.ok;
							},
							results));
					return $elm$json$Json$Encode$object(
						_List_fromArray(
							[
								_Utils_Tuple2(
								'player',
								$elm$json$Json$Encode$string(step.turnInfo.player)),
								_Utils_Tuple2(
								'startsBefore',
								$elm$json$Json$Encode$string(
									$elm$core$String$fromInt(req.section) + ('.' + $elm$core$String$fromInt(req.group)))),
								_Utils_Tuple2(
								'valid',
								$elm$json$Json$Encode$bool(
									_Utils_eq(firstBad, $elm$core$Maybe$Nothing))),
								_Utils_Tuple2(
								'steps',
								A2($elm$json$Json$Encode$list, $author$project$StateExport$encodePlanStep, results)),
								_Utils_Tuple2(
								'note',
								$elm$json$Json$Encode$string('Each move is checked against what the earlier moves of the plan used up. Card effects are not executed: after an Item, Supporter or Ability the real hand and board may differ, so re-check with legal_actions on the real position when a later move depends on the effect.'))
							]));
				}
			},
			A4(
				$author$project$StateExport$legalStep,
				prepared,
				A2($elm$core$Result$withDefault, $elm$core$Dict$empty, asked),
				req.section,
				req.group));
	});
var $elm$core$String$fromChar = function (_char) {
	return A2($elm$core$String$cons, _char, '');
};
var $elm$core$Bitwise$and = _Bitwise_and;
var $elm$core$Bitwise$shiftRightBy = _Bitwise_shiftRightBy;
var $elm$core$String$repeatHelp = F3(
	function (n, chunk, result) {
		return (n <= 0) ? result : A3(
			$elm$core$String$repeatHelp,
			n >> 1,
			_Utils_ap(chunk, chunk),
			(!(n & 1)) ? result : _Utils_ap(result, chunk));
	});
var $elm$core$String$repeat = F2(
	function (n, chunk) {
		return A3($elm$core$String$repeatHelp, n, chunk, '');
	});
var $elm$core$String$padRight = F3(
	function (n, _char, string) {
		return _Utils_ap(
			string,
			A2(
				$elm$core$String$repeat,
				n - $elm$core$String$length(string),
				$elm$core$String$fromChar(_char)));
	});
var $author$project$GameLog$column = F2(
	function (section, group) {
		return A3(
			$elm$core$String$padRight,
			6,
			_Utils_chr(' '),
			A2($author$project$GameLog$positionText, section, group));
	});
var $author$project$GameLog$isCardId = function (text) {
	var _v0 = A2($elm$core$String$split, '_', text);
	if (_v0.b && _v0.b.b) {
		var set = _v0.a;
		var _v1 = _v0.b;
		var rest = _v1.a;
		var more = _v1.b;
		return ($elm$core$String$length(set) > 0) && (A2(
			$elm$core$String$all,
			function (c) {
				return ($elm$core$Char$isAlphaNum(c) && ($elm$core$Char$toCode(c) < 128)) || _Utils_eq(
					c,
					_Utils_chr('-'));
			},
			set) && (($elm$core$String$length(
			A2(
				$elm$core$String$join,
				'_',
				A2($elm$core$List$cons, rest, more))) > 0) && A2(
			$elm$core$String$all,
			function (c) {
				return ($elm$core$Char$isAlphaNum(c) && ($elm$core$Char$toCode(c) < 128)) || (_Utils_eq(
					c,
					_Utils_chr('-')) || _Utils_eq(
					c,
					_Utils_chr('_')));
			},
			A2(
				$elm$core$String$join,
				'_',
				A2($elm$core$List$cons, rest, more)))));
	} else {
		return false;
	}
};
var $author$project$GameLog$stripIds = function (text) {
	stripIds:
	while (true) {
		var _v0 = $elm$core$String$uncons(text);
		if (_v0.$ === 'Nothing') {
			return '';
		} else {
			if ('(' === _v0.a.a.valueOf()) {
				var _v1 = _v0.a;
				var rest = _v1.b;
				var _v2 = A2($elm$core$String$split, ')', rest);
				if (_v2.b && _v2.b.b) {
					var inside = _v2.a;
					var _v3 = _v2.b;
					if ($author$project$GameLog$isCardId(inside)) {
						var $temp$text = $elm$core$String$trimLeft(
							A2(
								$elm$core$String$dropLeft,
								$elm$core$String$length(inside) + 1,
								rest));
						text = $temp$text;
						continue stripIds;
					} else {
						return '(' + $author$project$GameLog$stripIds(rest);
					}
				} else {
					return '(' + $author$project$GameLog$stripIds(rest);
				}
			} else {
				var _v4 = _v0.a;
				var c = _v4.a;
				var rest = _v4.b;
				return A2(
					$elm$core$String$cons,
					c,
					$author$project$GameLog$stripIds(rest));
			}
		}
	}
};
var $author$project$GameLog$range = F2(
	function (options, log) {
		var render = function (line) {
			return options.ids ? line : $author$project$GameLog$stripIds(line);
		};
		var addLine = F5(
			function (s, g, i, line, _v5) {
				var out = _v5.a;
				var cut = _v5.b;
				if (cut.$ === 'Just') {
					return _Utils_Tuple2(out, cut);
				} else {
					if (_Utils_cmp(
						$elm$core$List$length(out),
						options.maxLines) > -1) {
						return _Utils_Tuple2(
							out,
							$elm$core$Maybe$Just(
								A2($author$project$GameLog$positionText, s.index, g.group)));
					} else {
						var lead = (!i) ? A2($author$project$GameLog$column, s.index, g.group) : '      ';
						return _Utils_Tuple2(
							A2(
								$elm$core$List$cons,
								lead + (' ' + render(line)),
								out),
							$elm$core$Maybe$Nothing);
					}
				}
			});
		var addSection = F2(
			function (s, state) {
				var _v2 = state.b;
				if (_v2.$ === 'Just') {
					return state;
				} else {
					return A3(
						$elm$core$List$foldl,
						F2(
							function (g, acc) {
								return A3(
									$elm$core$List$foldl,
									function (_v3) {
										var i = _v3.a;
										var line = _v3.b;
										return A4(addLine, s, g, i, line);
									},
									acc,
									A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, g.lines));
							}),
						_Utils_Tuple2(
							A2(
								$elm$core$List$cons,
								'## [' + ($elm$core$String$fromInt(s.index) + ('] ' + s.title)),
								state.a),
							$elm$core$Maybe$Nothing),
						s.steps);
				}
			});
		var _v0 = A3(
			$elm$core$List$foldl,
			addSection,
			_Utils_Tuple2(_List_Nil, $elm$core$Maybe$Nothing),
			A2(
				$elm$core$List$filter,
				function (s) {
					return (_Utils_cmp(s.index, options.fromSection) > -1) && (_Utils_cmp(s.index, options.toSection) < 1);
				},
				log.sections));
		var lines = _v0.a;
		var cutAt = _v0.b;
		return A2(
			$elm$core$String$join,
			'\n',
			_Utils_ap(
				$elm$core$List$reverse(lines),
				function () {
					if (cutAt.$ === 'Just') {
						var at = cutAt.a;
						return _List_fromArray(
							[
								'… cut at step ' + (at + (' (maxLines ' + ($elm$core$String$fromInt(options.maxLines) + '). Ask again from the next section or raise max_lines.')))
							]);
					} else {
						return _List_Nil;
					}
				}()));
	});
var $author$project$Main$cardIdOrder = function (id) {
	var _v0 = A2($elm$core$String$split, '_', id);
	if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
		var set = _v0.a;
		var _v1 = _v0.b;
		var number = _v1.a;
		return _Utils_Tuple2(
			set,
			A2(
				$elm$core$Maybe$withDefault,
				0,
				$elm$core$String$toInt(
					A2($elm$core$String$filter, $elm$core$Char$isDigit, number))));
	} else {
		return _Utils_Tuple2(id, 0);
	}
};
var $author$project$Main$kindOfCategory = F2(
	function (maybeCategory, card) {
		var byName = A2(
			$elm$core$String$contains,
			'energy',
			$elm$core$String$toLower(card.name)) ? 2 : 0;
		if (maybeCategory.$ === 'Just') {
			var category = maybeCategory.a;
			var _v1 = $elm$core$String$toLower(category);
			switch (_v1) {
				case 'pokemon':
					return 0;
				case 'trainer':
					return 1;
				case 'energy':
					return 2;
				default:
					return byName;
			}
		} else {
			return byName;
		}
	});
var $author$project$Main$stadiumCards = function (st) {
	return A2($elm$core$List$cons, st.card, st.others);
};
var $author$project$Main$stadiumCardsInOrder = function (st) {
	var number = function (card) {
		return A2(
			$elm$core$Maybe$withDefault,
			0,
			A2(
				$elm$core$Maybe$andThen,
				$elm$core$String$toInt,
				$elm$core$List$head(
					$elm$core$List$reverse(
						A2($elm$core$String$split, '_', card.id)))));
	};
	return A2(
		$elm$core$List$sortBy,
		number,
		$author$project$Main$stadiumCards(st));
};
var $author$project$StateExport$boardOf = F4(
	function (categories, title, subtitle, position) {
		var pokemon = function (p) {
			return {attached: p.attached, card: p.card, conditions: p.conditions, damage: p.damage, evolvedFrom: p.evolvedFrom};
		};
		var order = function (c) {
			return _Utils_Tuple2(
				A2(
					$author$project$Main$kindOfCategory,
					A2($elm$core$Dict$get, c.id, categories),
					c),
				$author$project$Main$cardIdOrder(c.id));
		};
		var side = function (s) {
			return {
				active: A2($elm$core$Maybe$map, pokemon, s.active),
				bench: A2($elm$core$List$map, pokemon, s.bench),
				deck: s.deck,
				discardCount: s.discardCount,
				handHidden: s.hand.unknown,
				handKnown: A2($elm$core$List$sortBy, order, s.hand.known),
				player: s.player,
				prizes: s.prizesLeft
			};
		};
		return {
			opponent: side(position.blue),
			recorder: side(position.red),
			stadium: A2(
				$elm$core$Maybe$map,
				function (st) {
					return {
						cards: $author$project$Main$stadiumCardsInOrder(
							{card: st.card, others: st.otherHalves, player: st.player}),
						player: st.player
					};
				},
				position.stadium),
			subtitle: subtitle,
			title: title
		};
	});
var $elm$json$Json$Decode$andThen = _Json_andThen;
var $elm$json$Json$Decode$float = _Json_decodeFloat;
var $author$project$WhatIf$changesDecoder = function () {
	var optional = F2(
		function (name, decoder) {
			return $elm$json$Json$Decode$oneOf(
				_List_fromArray(
					[
						A2(
						$elm$json$Json$Decode$map,
						$elm$core$Maybe$Just,
						A2($elm$json$Json$Decode$field, name, decoder)),
						$elm$json$Json$Decode$succeed($elm$core$Maybe$Nothing)
					]));
		});
	var change = A2(
		$elm$json$Json$Decode$andThen,
		function (partial) {
			return A4(
				$elm$json$Json$Decode$map3,
				F3(
					function (count, condition, remove) {
						return _Utils_update(
							partial,
							{condition: condition, count: count, remove: remove});
					}),
				A2(optional, 'count', $elm$json$Json$Decode$int),
				A2(optional, 'condition', $elm$json$Json$Decode$string),
				$elm$json$Json$Decode$oneOf(
					_List_fromArray(
						[
							A2($elm$json$Json$Decode$field, 'remove', $elm$json$Json$Decode$bool),
							$elm$json$Json$Decode$succeed(false)
						])));
		},
		A9(
			$elm$json$Json$Decode$map8,
			F8(
				function (op, player, card, cards, pokemon, to, from, amount) {
					return {amount: amount, card: card, cards: cards, condition: $elm$core$Maybe$Nothing, count: $elm$core$Maybe$Nothing, from: from, op: op, player: player, pokemon: pokemon, remove: false, to: to};
				}),
			A2($elm$json$Json$Decode$field, 'op', $elm$json$Json$Decode$string),
			A2(optional, 'player', $elm$json$Json$Decode$string),
			A2(optional, 'card', $elm$json$Json$Decode$string),
			$elm$json$Json$Decode$oneOf(
				_List_fromArray(
					[
						A2(
						$elm$json$Json$Decode$field,
						'cards',
						$elm$json$Json$Decode$list($elm$json$Json$Decode$string)),
						$elm$json$Json$Decode$succeed(_List_Nil)
					])),
			A2(optional, 'pokemon', $elm$json$Json$Decode$string),
			A2(optional, 'to', $elm$json$Json$Decode$string),
			A2(optional, 'from', $elm$json$Json$Decode$string),
			A2(optional, 'amount', $elm$json$Json$Decode$float)));
	return $elm$json$Json$Decode$list(change);
}();
var $author$project$StateExport$edited = F2(
	function (req, position) {
		var _v0 = A2(
			$elm$json$Json$Decode$decodeValue,
			A2($elm$json$Json$Decode$field, 'changes', $elm$json$Json$Decode$value),
			req.params);
		if (_v0.$ === 'Err') {
			return $elm$core$Result$Ok(
				_Utils_Tuple2(position, _List_Nil));
		} else {
			var raw = _v0.a;
			var _v1 = A2($elm$json$Json$Decode$decodeValue, $author$project$WhatIf$changesDecoder, raw);
			if (_v1.$ === 'Err') {
				var err = _v1.a;
				return $elm$core$Result$Err(
					'The changes could not be read: ' + $elm$json$Json$Decode$errorToString(err));
			} else {
				if (!_v1.a.b) {
					return $elm$core$Result$Ok(
						_Utils_Tuple2(position, _List_Nil));
				} else {
					var changes = _v1.a;
					return A2($author$project$WhatIf$apply, changes, position);
				}
			}
		}
	});
var $author$project$BoardImage$height = 1100;
var $author$project$BoardImage$El = F3(
	function (a, b, c) {
		return {$: 'El', a: a, b: b, c: c};
	});
var $author$project$BoardImage$colors = {back: '#2a4d8f', backEdge: '#9bb7e8', blue: '#4a90e2', blueDark: '#2a5a9a', cardEdge: '#8fa6b5', cardFill: '#33495a', damage: '#d64545', dark: '#0e1519', dim: '#9fb3c0', panel: '#243746', red: '#e5484d', redDark: '#8a2f33', table: '#1d2b36', tableEdge: '#2c4050', text: '#eef3f6'};
var $author$project$BoardImage$Txt = function (a) {
	return {$: 'Txt', a: a};
};
var $elm$core$String$fromFloat = _String_fromNumber;
var $author$project$BoardImage$num = $elm$core$String$fromFloat;
var $author$project$BoardImage$label = F4(
	function (x, y, style, content) {
		return A3(
			$author$project$BoardImage$El,
			'text',
			_List_fromArray(
				[
					_Utils_Tuple2(
					'x',
					$author$project$BoardImage$num(x)),
					_Utils_Tuple2(
					'y',
					$author$project$BoardImage$num(y)),
					_Utils_Tuple2(
					'font-size',
					$author$project$BoardImage$num(style.size)),
					_Utils_Tuple2(
					'font-weight',
					style.bold ? 'bold' : 'normal'),
					_Utils_Tuple2('fill', style.fill),
					_Utils_Tuple2('text-anchor', style.anchor)
				]),
			_List_fromArray(
				[
					$author$project$BoardImage$Txt(content)
				]));
	});
var $author$project$BoardImage$plain = {anchor: 'start', bold: false, fill: $author$project$BoardImage$colors.text, size: 14};
var $author$project$BoardImage$rect = F5(
	function (x, y, w, h, extra) {
		return A3(
			$author$project$BoardImage$El,
			'rect',
			_Utils_ap(
				_List_fromArray(
					[
						_Utils_Tuple2(
						'x',
						$author$project$BoardImage$num(x)),
						_Utils_Tuple2(
						'y',
						$author$project$BoardImage$num(y)),
						_Utils_Tuple2(
						'width',
						$author$project$BoardImage$num(w)),
						_Utils_Tuple2(
						'height',
						$author$project$BoardImage$num(h))
					]),
				extra),
			_List_Nil);
	});
var $author$project$BoardImage$truncate = F2(
	function (chars, s) {
		return (_Utils_cmp(
			$elm$core$String$length(s),
			chars) > 0) ? (A2($elm$core$String$left, chars - 1, s) + '…') : s;
	});
var $author$project$BoardImage$wrap = F3(
	function (chars, maxLines, s) {
		var step = F2(
			function (word, _v1) {
				var done = _v1.a;
				var line = _v1.b;
				return ((line !== '') && (_Utils_cmp(
					($elm$core$String$length(line) + 1) + $elm$core$String$length(word),
					chars) > 0)) ? _Utils_Tuple2(
					A2($elm$core$List$cons, line, done),
					word) : ((line === '') ? _Utils_Tuple2(done, word) : _Utils_Tuple2(done, line + (' ' + word)));
			});
		var _v0 = A3(
			$elm$core$List$foldl,
			step,
			_Utils_Tuple2(_List_Nil, ''),
			$elm$core$String$words(s));
		var doneReversed = _v0.a;
		var last = _v0.b;
		var lines = $elm$core$List$reverse(
			(last === '') ? doneReversed : A2($elm$core$List$cons, last, doneReversed));
		return (_Utils_cmp(
			$elm$core$List$length(lines),
			maxLines) > 0) ? _Utils_ap(
			A2($elm$core$List$take, maxLines - 1, lines),
			_List_fromArray(
				[
					A2(
					$author$project$BoardImage$truncate,
					chars,
					A2(
						$elm$core$String$join,
						' ',
						A2($elm$core$List$drop, maxLines - 1, lines)))
				])) : lines;
	});
var $author$project$BoardImage$cardFace = F7(
	function (ctx, x, y, w, h, card, fill) {
		var radius = $elm$core$Basics$round(w * 0.06);
		var edge = A5(
			$author$project$BoardImage$rect,
			x,
			y,
			w,
			h,
			_List_fromArray(
				[
					_Utils_Tuple2(
					'rx',
					$author$project$BoardImage$num(radius)),
					_Utils_Tuple2('fill', 'none'),
					_Utils_Tuple2('stroke', $author$project$BoardImage$colors.cardEdge),
					_Utils_Tuple2('stroke-width', '1.5')
				]));
		var _v0 = A2($elm$core$Dict$get, card.id, ctx.images);
		if (_v0.$ === 'Just') {
			var url = _v0.a;
			var clipId = 'clip-' + ($author$project$BoardImage$num(x) + ('-' + $author$project$BoardImage$num(y)));
			return _List_fromArray(
				[
					A3(
					$author$project$BoardImage$El,
					'clipPath',
					_List_fromArray(
						[
							_Utils_Tuple2('id', clipId)
						]),
					_List_fromArray(
						[
							A5(
							$author$project$BoardImage$rect,
							x,
							y,
							w,
							h,
							_List_fromArray(
								[
									_Utils_Tuple2(
									'rx',
									$author$project$BoardImage$num(radius))
								]))
						])),
					A3(
					$author$project$BoardImage$El,
					'image',
					_List_fromArray(
						[
							_Utils_Tuple2('href', url),
							_Utils_Tuple2(
							'x',
							$author$project$BoardImage$num(x)),
							_Utils_Tuple2(
							'y',
							$author$project$BoardImage$num(y)),
							_Utils_Tuple2(
							'width',
							$author$project$BoardImage$num(w)),
							_Utils_Tuple2(
							'height',
							$author$project$BoardImage$num(h)),
							_Utils_Tuple2('preserveAspectRatio', 'xMidYMid slice'),
							_Utils_Tuple2('clip-path', 'url(#' + (clipId + ')'))
						]),
					_List_Nil),
					edge
				]);
		} else {
			var size = (w >= 110) ? 14 : 11;
			return A2(
				$elm$core$List$cons,
				A5(
					$author$project$BoardImage$rect,
					x,
					y,
					w,
					h,
					_List_fromArray(
						[
							_Utils_Tuple2(
							'rx',
							$author$project$BoardImage$num(radius)),
							_Utils_Tuple2('fill', fill)
						])),
				_Utils_ap(
					A2(
						$elm$core$List$indexedMap,
						F2(
							function (i, line) {
								return A4(
									$author$project$BoardImage$label,
									x + (w / 2),
									(y + 26) + (i * (size + 3)),
									_Utils_update(
										$author$project$BoardImage$plain,
										{anchor: 'middle', bold: true, size: size}),
									line);
							}),
						A3(
							$author$project$BoardImage$wrap,
							$elm$core$Basics$floor(w / (size * 0.55)),
							4,
							card.name)),
					_List_fromArray(
						[edge])));
		}
	});
var $author$project$BoardImage$circle = F4(
	function (cx, cy, r, extra) {
		return A3(
			$author$project$BoardImage$El,
			'circle',
			_Utils_ap(
				_List_fromArray(
					[
						_Utils_Tuple2(
						'cx',
						$author$project$BoardImage$num(cx)),
						_Utils_Tuple2(
						'cy',
						$author$project$BoardImage$num(cy)),
						_Utils_Tuple2(
						'r',
						$author$project$BoardImage$num(r))
					]),
				extra),
			_List_Nil);
	});
var $author$project$BoardImage$countBadge = F3(
	function (cx, cy, content) {
		return _List_fromArray(
			[
				A4(
				$author$project$BoardImage$circle,
				cx,
				cy,
				14,
				_List_fromArray(
					[
						_Utils_Tuple2('fill', $author$project$BoardImage$colors.dark),
						_Utils_Tuple2('stroke', $author$project$BoardImage$colors.cardEdge),
						_Utils_Tuple2('stroke-width', '1.5')
					])),
				A4(
				$author$project$BoardImage$label,
				cx,
				cy + 5,
				_Utils_update(
					$author$project$BoardImage$plain,
					{anchor: 'middle', bold: true, size: 14}),
				content)
			]);
	});
var $author$project$BoardImage$piles = F4(
	function (x, y, fill, side) {
		var w = 84;
		var h = 46;
		var pile = F3(
			function (i, caption, count) {
				var px = x + (i * (w + 10));
				return _Utils_ap(
					_List_fromArray(
						[
							A5(
							$author$project$BoardImage$rect,
							px,
							y,
							w,
							h,
							_List_fromArray(
								[
									_Utils_Tuple2('rx', '6'),
									_Utils_Tuple2('fill', fill),
									_Utils_Tuple2('stroke', $author$project$BoardImage$colors.cardEdge),
									_Utils_Tuple2('stroke-width', '1.5')
								])),
							A4(
							$author$project$BoardImage$label,
							px + (w / 2),
							(y + (h / 2)) + 5,
							_Utils_update(
								$author$project$BoardImage$plain,
								{anchor: 'middle', bold: true, size: 13}),
							caption)
						]),
					A3(
						$author$project$BoardImage$countBadge,
						(px + w) - 4,
						y + 4,
						$elm$core$String$fromInt(count)));
			});
		return _Utils_ap(
			A3(pile, 0, 'Prizes', side.prizes),
			_Utils_ap(
				A3(pile, 1, 'Deck', side.deck),
				A3(pile, 2, 'Discard', side.discardCount)));
	});
var $author$project$BoardImage$sideHeight = 440;
var $author$project$BoardImage$emptySlot = F5(
	function (x, y, w, h, caption) {
		return _List_fromArray(
			[
				A5(
				$author$project$BoardImage$rect,
				x,
				y,
				w,
				h,
				_List_fromArray(
					[
						_Utils_Tuple2('rx', '8'),
						_Utils_Tuple2('fill', 'none'),
						_Utils_Tuple2('stroke', $author$project$BoardImage$colors.tableEdge),
						_Utils_Tuple2('stroke-width', '1.5'),
						_Utils_Tuple2('stroke-dasharray', '6 5')
					])),
				A4(
				$author$project$BoardImage$label,
				x + (w / 2),
				(y + (h / 2)) + 4,
				_Utils_update(
					$author$project$BoardImage$plain,
					{anchor: 'middle', fill: $author$project$BoardImage$colors.dim, size: 12}),
				caption)
			]);
	});
var $author$project$BoardImage$gutter = 40;
var $author$project$BoardImage$cardBack = F4(
	function (x, y, w, h) {
		var cy = y + (h / 2);
		var cx = x + (w / 2);
		var ball = A2($elm$core$Basics$min, w, h) * 0.2;
		return _List_fromArray(
			[
				A5(
				$author$project$BoardImage$rect,
				x,
				y,
				w,
				h,
				_List_fromArray(
					[
						_Utils_Tuple2(
						'rx',
						$author$project$BoardImage$num(w * 0.08)),
						_Utils_Tuple2('fill', $author$project$BoardImage$colors.back),
						_Utils_Tuple2('stroke', $author$project$BoardImage$colors.backEdge),
						_Utils_Tuple2('stroke-width', '1.5')
					])),
				A4(
				$author$project$BoardImage$circle,
				cx,
				cy,
				ball,
				_List_fromArray(
					[
						_Utils_Tuple2('fill', 'none'),
						_Utils_Tuple2('stroke', $author$project$BoardImage$colors.backEdge),
						_Utils_Tuple2('stroke-width', '2')
					])),
				A3(
				$author$project$BoardImage$El,
				'line',
				_List_fromArray(
					[
						_Utils_Tuple2(
						'x1',
						$author$project$BoardImage$num(cx - ball)),
						_Utils_Tuple2(
						'y1',
						$author$project$BoardImage$num(cy)),
						_Utils_Tuple2(
						'x2',
						$author$project$BoardImage$num(cx + ball)),
						_Utils_Tuple2(
						'y2',
						$author$project$BoardImage$num(cy)),
						_Utils_Tuple2('stroke', $author$project$BoardImage$colors.backEdge),
						_Utils_Tuple2('stroke-width', '2')
					]),
				_List_Nil)
			]);
	});
var $author$project$BoardImage$groupCardsBy = F2(
	function (key, cardList) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (card, acc) {
					return A2(
						$elm$core$List$any,
						function (_v0) {
							var c = _v0.a;
							return _Utils_eq(
								key(c),
								key(card));
						},
						acc) ? A2(
						$elm$core$List$map,
						function (_v1) {
							var c = _v1.a;
							var n = _v1.b;
							return _Utils_eq(
								key(c),
								key(card)) ? _Utils_Tuple2(c, n + 1) : _Utils_Tuple2(c, n);
						},
						acc) : _Utils_ap(
						acc,
						_List_fromArray(
							[
								_Utils_Tuple2(card, 1)
							]));
				}),
			_List_Nil,
			cardList);
	});
var $author$project$BoardImage$groupCards = $author$project$BoardImage$groupCardsBy(
	function ($) {
		return $.id;
	});
var $author$project$BoardImage$hand = F4(
	function (ctx, x, y, side) {
		var w = 78;
		var known = $elm$core$List$length(side.handKnown);
		var title = 'Hand ' + ($elm$core$String$fromInt(known + side.handHidden) + (((side.handHidden > 0) && (known > 0)) ? (' (' + ($elm$core$String$fromInt(known) + ' known)')) : ((side.handHidden > 0) ? ' (hidden)' : '')));
		var h = 109;
		var groups = $author$project$BoardImage$groupCards(side.handKnown);
		var slots = $elm$core$List$length(groups) + ((side.handHidden > 0) ? 1 : 0);
		var step = (slots > 1) ? A2($elm$core$Basics$min, w + 10, (1000 - w) / (slots - 1)) : (w + 10);
		var hiddenX = x + ($elm$core$List$length(groups) * step);
		var badge = F3(
			function (cx, cy, n) {
				return (n > 1) ? A3(
					$author$project$BoardImage$countBadge,
					cx,
					cy,
					'×' + $elm$core$String$fromInt(n)) : _List_Nil;
			});
		var group = F2(
			function (i, _v0) {
				var card = _v0.a;
				var n = _v0.b;
				var gx = x + (i * step);
				return _Utils_ap(
					A7($author$project$BoardImage$cardFace, ctx, gx, y, w, h, card, '#5a4a3a'),
					A3(badge, (gx + w) - 6, y + 6, n));
			});
		return A2(
			$elm$core$List$cons,
			A4(
				$author$project$BoardImage$label,
				x,
				y - 6,
				_Utils_update(
					$author$project$BoardImage$plain,
					{bold: true, size: 13}),
				title),
			_Utils_ap(
				$elm$core$List$concat(
					A2($elm$core$List$indexedMap, group, groups)),
				(side.handHidden > 0) ? _Utils_ap(
					A4($author$project$BoardImage$cardBack, hiddenX, y, w, h),
					A3(badge, (hiddenX + w) - 6, y + 6, side.handHidden)) : _List_Nil));
	});
var $author$project$BoardImage$inset = 36;
var $author$project$BoardImage$outlined = F4(
	function (x, y, size, content) {
		return A3(
			$author$project$BoardImage$El,
			'text',
			_List_fromArray(
				[
					_Utils_Tuple2(
					'x',
					$author$project$BoardImage$num(x)),
					_Utils_Tuple2(
					'y',
					$author$project$BoardImage$num(y)),
					_Utils_Tuple2(
					'font-size',
					$author$project$BoardImage$num(size)),
					_Utils_Tuple2('font-weight', 'bold'),
					_Utils_Tuple2('fill', '#ffffff'),
					_Utils_Tuple2('stroke', '#000000'),
					_Utils_Tuple2('stroke-width', '3'),
					_Utils_Tuple2('stroke-opacity', '0.8'),
					_Utils_Tuple2('paint-order', 'stroke'),
					_Utils_Tuple2('text-anchor', 'middle')
				]),
			_List_fromArray(
				[
					$author$project$BoardImage$Txt(content)
				]));
	});
var $author$project$BoardImage$token = F5(
	function (cx, cy, r, fill, inside) {
		return A2(
			$elm$core$List$cons,
			A4(
				$author$project$BoardImage$circle,
				cx,
				cy,
				r,
				_List_fromArray(
					[
						_Utils_Tuple2('fill', fill),
						_Utils_Tuple2('stroke', '#ffffff'),
						_Utils_Tuple2('stroke-opacity', '0.85'),
						_Utils_Tuple2('stroke-width', '1.5')
					])),
			inside);
	});
var $author$project$BoardImage$conditionToken = F3(
	function (cx, cy, condition) {
		var white = _List_fromArray(
			[
				_Utils_Tuple2('fill', '#ffffff')
			]);
		var glyph = F2(
			function (fill, inside) {
				return A5($author$project$BoardImage$token, cx, cy, 15, fill, inside);
			});
		switch (condition) {
			case 'Asleep':
				return A2(
					glyph,
					'#3182ce',
					_List_fromArray(
						[
							A4($author$project$BoardImage$outlined, cx, cy + 5, 14, 'zZ')
						]));
			case 'Confused':
				return A2(
					glyph,
					'#805ad5',
					_List_fromArray(
						[
							A4($author$project$BoardImage$outlined, cx, cy + 6, 18, '?')
						]));
			case 'Paralyzed':
				return A2(
					glyph,
					'#ecc94b',
					_List_fromArray(
						[
							A3(
							$author$project$BoardImage$El,
							'polygon',
							_Utils_ap(
								_List_fromArray(
									[
										_Utils_Tuple2(
										'points',
										A2(
											$elm$core$String$join,
											' ',
											A2(
												$elm$core$List$map,
												function (_v1) {
													var dx = _v1.a;
													var dy = _v1.b;
													return $author$project$BoardImage$num(cx + dx) + (',' + $author$project$BoardImage$num(cy + dy));
												},
												_List_fromArray(
													[
														_Utils_Tuple2(2, -9),
														_Utils_Tuple2(-5, 1),
														_Utils_Tuple2(-0.5, 1),
														_Utils_Tuple2(-2, 9),
														_Utils_Tuple2(5, -2),
														_Utils_Tuple2(0.5, -2)
													]))))
									]),
								white),
							_List_Nil)
						]));
			case 'Burned':
				return A2(
					glyph,
					'#a82222',
					_List_fromArray(
						[
							A3(
							$author$project$BoardImage$El,
							'path',
							_Utils_ap(
								_List_fromArray(
									[
										_Utils_Tuple2(
										'd',
										'M' + ($author$project$BoardImage$num(cx) + (',' + ($author$project$BoardImage$num(cy - 9) + (' C' + ($author$project$BoardImage$num(cx + 4) + (',' + ($author$project$BoardImage$num(cy - 3) + (' ' + ($author$project$BoardImage$num(cx + 7) + (',' + ($author$project$BoardImage$num(cy) + (' ' + ($author$project$BoardImage$num(cx + 7) + (',' + ($author$project$BoardImage$num(cy + 3) + (' A7,7 0 0 1 ' + ($author$project$BoardImage$num(cx - 7) + (',' + ($author$project$BoardImage$num(cy + 3) + (' C' + ($author$project$BoardImage$num(cx - 7) + (',' + ($author$project$BoardImage$num(cy) + (' ' + ($author$project$BoardImage$num(cx - 3) + (',' + ($author$project$BoardImage$num(cy - 2) + (' ' + ($author$project$BoardImage$num(cx) + (',' + ($author$project$BoardImage$num(cy - 9) + ' Z'))))))))))))))))))))))))))))))))
									]),
								_List_fromArray(
									[
										_Utils_Tuple2('fill', '#ffd8a8')
									])),
							_List_Nil)
						]));
			case 'Poisoned':
				return A2(
					glyph,
					'#2f855a',
					_List_fromArray(
						[
							A4($author$project$BoardImage$circle, cx, cy - 2, 7, white),
							A5(
							$author$project$BoardImage$rect,
							cx - 4,
							cy + 3,
							8,
							5,
							A2(
								$elm$core$List$cons,
								_Utils_Tuple2('rx', '1'),
								white)),
							A4(
							$author$project$BoardImage$circle,
							cx - 2.8,
							cy - 2,
							1.8,
							_List_fromArray(
								[
									_Utils_Tuple2('fill', '#2f855a')
								])),
							A4(
							$author$project$BoardImage$circle,
							cx + 2.8,
							cy - 2,
							1.8,
							_List_fromArray(
								[
									_Utils_Tuple2('fill', '#2f855a')
								]))
						]));
			default:
				var other = condition;
				return A2(
					glyph,
					'#4a5568',
					_List_fromArray(
						[
							A4(
							$author$project$BoardImage$label,
							cx,
							cy + 4,
							_Utils_update(
								$author$project$BoardImage$plain,
								{anchor: 'middle', bold: true, size: 11}),
							A2($elm$core$String$left, 1, other))
						]));
		}
	});
var $author$project$BoardImage$cropped = F7(
	function (clipId, clip, url, x, y, w, h) {
		return A3(
			$author$project$BoardImage$El,
			'g',
			_List_Nil,
			_List_fromArray(
				[
					A3(
					$author$project$BoardImage$El,
					'clipPath',
					_List_fromArray(
						[
							_Utils_Tuple2('id', clipId)
						]),
					_List_fromArray(
						[clip])),
					A3(
					$author$project$BoardImage$El,
					'image',
					_List_fromArray(
						[
							_Utils_Tuple2('href', url),
							_Utils_Tuple2(
							'x',
							$author$project$BoardImage$num(x)),
							_Utils_Tuple2(
							'y',
							$author$project$BoardImage$num(y)),
							_Utils_Tuple2(
							'width',
							$author$project$BoardImage$num(w)),
							_Utils_Tuple2(
							'height',
							$author$project$BoardImage$num(h)),
							_Utils_Tuple2('preserveAspectRatio', 'xMidYMid slice'),
							_Utils_Tuple2('clip-path', 'url(#' + (clipId + ')'))
						]),
					_List_Nil)
				]));
	});
var $author$project$BoardImage$energyType = function (name) {
	var lower = $elm$core$String$toLower(name);
	var base = A2($elm$core$String$startsWith, 'basic ', lower) ? A2($elm$core$String$dropLeft, 6, lower) : lower;
	return (A2($elm$core$String$endsWith, ' energy', base) && A2(
		$elm$core$Dict$member,
		A2($elm$core$String$dropRight, 7, base),
		$author$project$BoardImage$energyColors)) ? $elm$core$Maybe$Just(
		A2($elm$core$String$dropRight, 7, base)) : $elm$core$Maybe$Nothing;
};
var $elm$core$String$concat = function (strings) {
	return A2($elm$core$String$join, '', strings);
};
var $author$project$BoardImage$initials = function (name) {
	return $elm$core$String$toUpper(
		A2(
			$elm$core$String$left,
			3,
			$elm$core$String$concat(
				A2(
					$elm$core$List$filterMap,
					A2(
						$elm$core$Basics$composeR,
						$elm$core$String$uncons,
						$elm$core$Maybe$map(
							A2($elm$core$Basics$composeR, $elm$core$Tuple$first, $elm$core$String$fromChar))),
					$elm$core$String$words(name)))));
};
var $author$project$BoardImage$energyDisc = F5(
	function (ctx, cx, cy, r, _v0) {
		var card = _v0.a;
		var count = _v0.b;
		var kind = $author$project$BoardImage$energyType(card.name);
		var fill = A2(
			$elm$core$Maybe$withDefault,
			'#e2e8f0',
			A2(
				$elm$core$Maybe$andThen,
				function (t) {
					return A2($elm$core$Dict$get, t, $author$project$BoardImage$energyColors);
				},
				kind));
		var clipId = 'disc-' + ($author$project$BoardImage$num(cx) + ('-' + $author$project$BoardImage$num(cy)));
		var face = function () {
			if (kind.$ === 'Just') {
				var t = kind.a;
				var _v2 = A2($elm$core$Dict$get, 'icon:' + t, ctx.images);
				if (_v2.$ === 'Just') {
					var icon = _v2.a;
					return _List_fromArray(
						[
							A7(
							$author$project$BoardImage$cropped,
							clipId,
							A4($author$project$BoardImage$circle, cx, cy, r, _List_Nil),
							icon,
							cx - r,
							cy - r,
							2 * r,
							2 * r)
						]);
				} else {
					return _List_Nil;
				}
			} else {
				var _v3 = A2($elm$core$Dict$get, card.id, ctx.images);
				if (_v3.$ === 'Just') {
					var url = _v3.a;
					return _List_fromArray(
						[
							A7(
							$author$project$BoardImage$cropped,
							clipId,
							A4($author$project$BoardImage$circle, cx, cy, r, _List_Nil),
							url,
							cx - (r * 1.5),
							(cy - r) + (((2 * r) - (((2 * r) * 1.5) * 1.397)) * 0.3),
							r * 3,
							(r * 3) * 1.397)
						]);
				} else {
					return _List_fromArray(
						[
							A4(
							$author$project$BoardImage$label,
							cx,
							cy + 3.5,
							_Utils_update(
								$author$project$BoardImage$plain,
								{anchor: 'middle', bold: true, fill: '#4a5568', size: 9}),
							$author$project$BoardImage$initials(card.name))
						]);
				}
			}
		}();
		return _Utils_ap(
			A5($author$project$BoardImage$token, cx, cy, r, fill, face),
			(count > 1) ? _List_fromArray(
				[
					A4(
					$author$project$BoardImage$outlined,
					cx,
					cy + 6.5,
					19,
					$elm$core$String$fromInt(count))
				]) : _List_Nil);
	});
var $author$project$BoardImage$toolTile = F4(
	function (ctx, x, y, card) {
		var w = 40;
		var h = 28;
		var rim = A5(
			$author$project$BoardImage$rect,
			x,
			y,
			w,
			h,
			_List_fromArray(
				[
					_Utils_Tuple2('rx', '3'),
					_Utils_Tuple2('fill', 'none'),
					_Utils_Tuple2('stroke', '#ffffff'),
					_Utils_Tuple2('stroke-opacity', '0.85'),
					_Utils_Tuple2('stroke-width', '1.5')
				]));
		var shape = A5(
			$author$project$BoardImage$rect,
			x,
			y,
			w,
			h,
			_List_fromArray(
				[
					_Utils_Tuple2('rx', '3')
				]));
		var _v0 = A2($elm$core$Dict$get, card.id, ctx.images);
		if (_v0.$ === 'Just') {
			var url = _v0.a;
			return _List_fromArray(
				[
					A7(
					$author$project$BoardImage$cropped,
					'tool-' + ($author$project$BoardImage$num(x) + ('-' + $author$project$BoardImage$num(y))),
					shape,
					url,
					x + ((w - (w * 1.5)) / 2),
					y + ((h - ((w * 1.5) * 1.397)) * 0.2),
					w * 1.5,
					(w * 1.5) * 1.397),
					rim
				]);
		} else {
			return _List_fromArray(
				[
					A5(
					$author$project$BoardImage$rect,
					x,
					y,
					w,
					h,
					_List_fromArray(
						[
							_Utils_Tuple2('rx', '3'),
							_Utils_Tuple2('fill', '#e2e8f0'),
							_Utils_Tuple2('stroke', '#ffffff'),
							_Utils_Tuple2('stroke-opacity', '0.85'),
							_Utils_Tuple2('stroke-width', '1.5')
						])),
					A4(
					$author$project$BoardImage$label,
					x + (w / 2),
					(y + (h / 2)) + 4,
					_Utils_update(
						$author$project$BoardImage$plain,
						{anchor: 'middle', bold: true, fill: '#4a5568', size: 11}),
					$author$project$BoardImage$initials(card.name))
				]);
		}
	});
var $author$project$BoardImage$pokemon = F6(
	function (ctx, x, y, w, h, p) {
		var r = 13;
		var isEnergy = function (card) {
			return A2(
				$elm$core$String$contains,
				'energy',
				$elm$core$String$toLower(card.name));
		};
		var tools = A2(
			$elm$core$List$filter,
			A2($elm$core$Basics$composeL, $elm$core$Basics$not, isEnergy),
			p.attached);
		var toolTiles = $elm$core$List$concat(
			A2(
				$elm$core$List$indexedMap,
				F2(
					function (i, card) {
						return A4($author$project$BoardImage$toolTile, ctx, x - 10, (y + (h * 0.25)) + (i * 32), card);
					}),
				tools));
		var from = $elm$core$List$isEmpty(p.evolvedFrom) ? _List_Nil : _List_fromArray(
			[
				A4(
				$author$project$BoardImage$label,
				x,
				(y + h) + 44,
				_Utils_update(
					$author$project$BoardImage$plain,
					{fill: $author$project$BoardImage$colors.dim, size: 10}),
				A2(
					$author$project$BoardImage$truncate,
					$elm$core$Basics$floor(w / 5.6),
					'← ' + A2(
						$elm$core$String$join,
						', ',
						A2(
							$elm$core$List$map,
							function ($) {
								return $.name;
							},
							p.evolvedFrom))))
			]);
		var energies = A2(
			$author$project$BoardImage$groupCardsBy,
			function ($) {
				return $.name;
			},
			A2(
				$elm$core$List$sortBy,
				function (c) {
					return _Utils_Tuple2(
						(!_Utils_eq(
							$author$project$BoardImage$energyType(c.name),
							$elm$core$Maybe$Nothing)) ? 0 : 1,
						c.name);
				},
				A2($elm$core$List$filter, isEnergy, p.attached)));
		var gap = A2(
			$elm$core$Basics$min,
			(2 * r) + 2,
			(w + 4) / A2(
				$elm$core$Basics$max,
				1,
				$elm$core$List$length(energies)));
		var energyDiscs = $elm$core$List$concat(
			A2(
				$elm$core$List$indexedMap,
				F2(
					function (i, group) {
						return A5($author$project$BoardImage$energyDisc, ctx, x + (i * gap), y + h, r, group);
					}),
				energies));
		var counterY = (y + (h * 0.25)) + 16;
		var damage = (p.damage > 0) ? A5(
			$author$project$BoardImage$token,
			(x + w) - 18,
			counterY,
			18,
			'#d69e2e',
			_List_fromArray(
				[
					A4(
					$author$project$BoardImage$outlined,
					(x + w) - 18,
					counterY + 6.5,
					19,
					$elm$core$String$fromInt(p.damage))
				])) : _List_Nil;
		var conditions = $elm$core$List$concat(
			A2(
				$elm$core$List$indexedMap,
				F2(
					function (i, c) {
						return A3($author$project$BoardImage$conditionToken, ((x + w) - 18) - (i * 32), counterY + 36, c);
					}),
				p.conditions));
		return _Utils_ap(
			A7($author$project$BoardImage$cardFace, ctx, x, y, w, h, p.card, '#3a5a4a'),
			_Utils_ap(
				toolTiles,
				_Utils_ap(
					damage,
					_Utils_ap(
						conditions,
						_Utils_ap(
							energyDiscs,
							A2(
								$elm$core$List$cons,
								A4(
									$author$project$BoardImage$label,
									x,
									(y + h) + 30,
									_Utils_update(
										$author$project$BoardImage$plain,
										{bold: true, size: 12}),
									A2(
										$author$project$BoardImage$truncate,
										$elm$core$Basics$floor(w / 6.4),
										p.card.name)),
								from))))));
	});
var $author$project$BoardImage$width = 1280;
var $author$project$BoardImage$sideView = F5(
	function (ctx, y, color, handFirst, s) {
		var rowY = handFirst ? (y + 164) : (y + 18);
		var handY = handFirst ? (y + 28) : (y + 292);
		var benchStep = A2(
			$elm$core$Basics$min,
			136,
			990 / A2(
				$elm$core$Basics$max,
				1,
				$elm$core$List$length(s.bench)));
		var benchSlot = F2(
			function (i, benched) {
				return A6($author$project$BoardImage$pokemon, ctx, 206 + (i * benchStep), rowY, benchStep - 10, 176, benched);
			});
		return _List_fromArray(
			[
				A5(
				$author$project$BoardImage$rect,
				$author$project$BoardImage$gutter,
				y - 6,
				($author$project$BoardImage$width - $author$project$BoardImage$gutter) - 12,
				$author$project$BoardImage$sideHeight,
				_List_fromArray(
					[
						_Utils_Tuple2('rx', '14'),
						_Utils_Tuple2('fill', $author$project$BoardImage$colors.panel),
						_Utils_Tuple2('fill-opacity', '0.55')
					])),
				A5(
				$author$project$BoardImage$rect,
				$author$project$BoardImage$gutter,
				y - 6,
				6,
				$author$project$BoardImage$sideHeight,
				_List_fromArray(
					[
						_Utils_Tuple2('rx', '3'),
						_Utils_Tuple2('fill', color)
					])),
				A3(
				$author$project$BoardImage$El,
				'text',
				_List_fromArray(
					[
						_Utils_Tuple2(
						'transform',
						'rotate(-90 ' + ($author$project$BoardImage$num($author$project$BoardImage$gutter - 12) + (' ' + ($author$project$BoardImage$num((y - 6) + ($author$project$BoardImage$sideHeight / 2)) + ')')))),
						_Utils_Tuple2(
						'x',
						$author$project$BoardImage$num($author$project$BoardImage$gutter - 12)),
						_Utils_Tuple2(
						'y',
						$author$project$BoardImage$num(((y - 6) + ($author$project$BoardImage$sideHeight / 2)) + 6)),
						_Utils_Tuple2('font-size', '18'),
						_Utils_Tuple2('font-weight', 'bold'),
						_Utils_Tuple2('fill', color),
						_Utils_Tuple2('text-anchor', 'middle')
					]),
				_List_fromArray(
					[
						$author$project$BoardImage$Txt(
						A2($author$project$BoardImage$truncate, 28, s.player))
					])),
				A3(
				$author$project$BoardImage$El,
				'g',
				_List_fromArray(
					[
						_Utils_Tuple2(
						'transform',
						'translate(' + ($author$project$BoardImage$num($author$project$BoardImage$inset) + ',0)'))
					]),
				_Utils_ap(
					A4($author$project$BoardImage$hand, ctx, 32, handY, s),
					_Utils_ap(
						_List_fromArray(
							[
								A4(
								$author$project$BoardImage$label,
								32,
								rowY - 6,
								_Utils_update(
									$author$project$BoardImage$plain,
									{fill: $author$project$BoardImage$colors.dim, size: 12}),
								'Active')
							]),
						_Utils_ap(
							function () {
								var _v0 = s.active;
								if (_v0.$ === 'Just') {
									var active = _v0.a;
									return A6($author$project$BoardImage$pokemon, ctx, 32, rowY, 150, 210, active);
								} else {
									return A5($author$project$BoardImage$emptySlot, 32, rowY, 150, 210, 'No Active');
								}
							}(),
							_Utils_ap(
								_List_fromArray(
									[
										A4(
										$author$project$BoardImage$label,
										206,
										rowY - 6,
										_Utils_update(
											$author$project$BoardImage$plain,
											{fill: $author$project$BoardImage$colors.dim, size: 12}),
										'Bench')
									]),
								$elm$core$List$concat(
									A2($elm$core$List$indexedMap, benchSlot, s.bench)))))))
			]);
	});
var $author$project$BoardImage$escape = function (s) {
	return A3(
		$elm$core$String$replace,
		'\"',
		'&quot;',
		A3(
			$elm$core$String$replace,
			'>',
			'&gt;',
			A3(
				$elm$core$String$replace,
				'<',
				'&lt;',
				A3($elm$core$String$replace, '&', '&amp;', s))));
};
var $author$project$BoardImage$toString = function (node) {
	if (node.$ === 'Txt') {
		var content = node.a;
		return $author$project$BoardImage$escape(content);
	} else {
		var tag = node.a;
		var attrs = node.b;
		var children = node.c;
		return '<' + (tag + ($elm$core$String$concat(
			A2(
				$elm$core$List$map,
				function (_v1) {
					var k = _v1.a;
					var v = _v1.b;
					return ' ' + (k + ('=\"' + ($author$project$BoardImage$escape(v) + '\"')));
				},
				attrs)) + ($elm$core$List$isEmpty(children) ? '/>' : ('>' + ($elm$core$String$concat(
			A2($elm$core$List$map, $author$project$BoardImage$toString, children)) + ('</' + (tag + '>')))))));
	}
};
var $author$project$BoardImage$withoutIds = function (line) {
	var isId = function (inside) {
		return A2($elm$core$String$contains, '_', inside) && (!A2($elm$core$String$contains, ' ', inside));
	};
	var dropId = function (piece) {
		var _v1 = A2($elm$core$String$split, ')', piece);
		if (_v1.b) {
			var inside = _v1.a;
			var after = _v1.b;
			return (isId(inside) && (!$elm$core$List$isEmpty(after))) ? $elm$core$String$trimLeft(
				A2($elm$core$String$join, ')', after)) : ('(' + piece);
		} else {
			return '(' + piece;
		}
	};
	var _v0 = A2($elm$core$String$split, '(', line);
	if (_v0.b) {
		var first = _v0.a;
		var rest = _v0.b;
		return _Utils_ap(
			first,
			$elm$core$String$concat(
				A2($elm$core$List$map, dropId, rest)));
	} else {
		return line;
	}
};
var $author$project$BoardImage$render = F2(
	function (images, board) {
		var topY = 76;
		var pileGroup = F3(
			function (y, fill, side) {
				return A4($author$project$BoardImage$piles, ($author$project$BoardImage$width - 272) / 2, y, fill, side);
			});
		var midY = topY + $author$project$BoardImage$sideHeight;
		var ctx = {images: images};
		var stadium = A2(
			$elm$core$List$cons,
			A4(
				$author$project$BoardImage$label,
				68,
				midY + 14,
				_Utils_update(
					$author$project$BoardImage$plain,
					{fill: $author$project$BoardImage$colors.dim, size: 12}),
				'Stadium'),
			function () {
				var _v0 = board.stadium;
				if (_v0.$ === 'Just') {
					var st = _v0.a;
					var textX = (68 + ($elm$core$List$length(st.cards) * 78)) + 6;
					return _Utils_ap(
						$elm$core$List$concat(
							A2(
								$elm$core$List$indexedMap,
								F2(
									function (i, card) {
										return A7($author$project$BoardImage$cardFace, ctx, 68 + (i * 78), midY + 20, 70, 98, card, '#5a4a3a');
									}),
								st.cards)),
						_List_fromArray(
							[
								A4(
								$author$project$BoardImage$label,
								textX,
								midY + 52,
								_Utils_update(
									$author$project$BoardImage$plain,
									{bold: true, size: 16}),
								A2(
									$elm$core$Maybe$withDefault,
									'',
									A2(
										$elm$core$Maybe$map,
										function ($) {
											return $.name;
										},
										$elm$core$List$head(st.cards)))),
								A4(
								$author$project$BoardImage$label,
								textX,
								midY + 74,
								_Utils_update(
									$author$project$BoardImage$plain,
									{fill: $author$project$BoardImage$colors.dim, size: 12}),
								'played by ' + st.player)
							]));
				} else {
					return _List_fromArray(
						[
							A4(
							$author$project$BoardImage$label,
							68,
							midY + 50,
							_Utils_update(
								$author$project$BoardImage$plain,
								{fill: $author$project$BoardImage$colors.dim, size: 13}),
							'none in play')
						]);
				}
			}());
		return $author$project$BoardImage$toString(
			A3(
				$author$project$BoardImage$El,
				'svg',
				_List_fromArray(
					[
						_Utils_Tuple2('xmlns', 'http://www.w3.org/2000/svg'),
						_Utils_Tuple2(
						'viewBox',
						'0 0 ' + ($elm$core$String$fromInt($author$project$BoardImage$width) + (' ' + $elm$core$String$fromInt($author$project$BoardImage$height)))),
						_Utils_Tuple2(
						'width',
						$elm$core$String$fromInt($author$project$BoardImage$width)),
						_Utils_Tuple2(
						'height',
						$elm$core$String$fromInt($author$project$BoardImage$height)),
						_Utils_Tuple2('font-family', 'Helvetica, Arial, sans-serif')
					]),
				_Utils_ap(
					_List_fromArray(
						[
							A5(
							$author$project$BoardImage$rect,
							0,
							0,
							$author$project$BoardImage$width,
							$author$project$BoardImage$height,
							_List_fromArray(
								[
									_Utils_Tuple2('fill', $author$project$BoardImage$colors.table)
								])),
							A4(
							$author$project$BoardImage$label,
							24,
							32,
							_Utils_update(
								$author$project$BoardImage$plain,
								{bold: true, size: 20}),
							board.title),
							A4(
							$author$project$BoardImage$label,
							24,
							56,
							_Utils_update(
								$author$project$BoardImage$plain,
								{fill: $author$project$BoardImage$colors.dim, size: 15}),
							A2(
								$author$project$BoardImage$truncate,
								150,
								$author$project$BoardImage$withoutIds(board.subtitle)))
						]),
					_Utils_ap(
						A5($author$project$BoardImage$sideView, ctx, topY, $author$project$BoardImage$colors.red, true, board.opponent),
						_Utils_ap(
							stadium,
							_Utils_ap(
								A3(pileGroup, midY + 10, $author$project$BoardImage$colors.redDark, board.opponent),
								_Utils_ap(
									A3(pileGroup, midY + 66, $author$project$BoardImage$colors.blueDark, board.recorder),
									A5($author$project$BoardImage$sideView, ctx, midY + 134, $author$project$BoardImage$colors.blue, false, board.recorder))))))));
	});
var $author$project$StateExport$render = F2(
	function (prepared, req) {
		return A2(
			$elm$core$Result$andThen,
			function (moment) {
				return A2(
					$elm$core$Result$map,
					function (_v0) {
						var position = _v0.a;
						var notes = _v0.b;
						var title = A2($author$project$StateExport$sectionTitle, prepared.replay, req.section);
						var step = $elm$core$String$fromInt(req.section) + ('.' + $elm$core$String$fromInt(req.group));
						var label = A4($author$project$StateExport$param, req, 'label', $elm$json$Json$Decode$string, '');
						var _v1 = $elm$core$List$isEmpty(notes) ? _Utils_Tuple2(
							title + ('  ·  step ' + step),
							A2(
								$elm$core$Maybe$withDefault,
								'',
								$elm$core$List$head(
									$author$project$StateExport$stepLines(moment.entry.enriched)))) : _Utils_Tuple2(
							'What if  ·  ' + (title + ('  ·  instead of step ' + step)),
							(label === '') ? A2($elm$core$String$join, '; ', notes) : label);
						var heading = _v1.a;
						var subheading = _v1.b;
						return $elm$json$Json$Encode$object(
							_List_fromArray(
								[
									_Utils_Tuple2(
									'svg',
									$elm$json$Json$Encode$string(
										A2(
											$author$project$BoardImage$render,
											req.images,
											A4($author$project$StateExport$boardOf, req.categories, heading, subheading, position)))),
									_Utils_Tuple2(
									'width',
									$elm$json$Json$Encode$int($author$project$BoardImage$width)),
									_Utils_Tuple2(
									'height',
									$elm$json$Json$Encode$int($author$project$BoardImage$height)),
									_Utils_Tuple2(
									'sectionTitle',
									$elm$json$Json$Encode$string(title)),
									_Utils_Tuple2(
									'notes',
									A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, notes))
								]));
					},
					A2($author$project$StateExport$edited, req, moment.position));
			},
			A3($author$project$StateExport$momentAt, prepared, req.section, req.group));
	});
var $author$project$GameLog$lookup = F2(
	function (name, pairs) {
		return A2(
			$elm$core$Maybe$map,
			$elm$core$Tuple$second,
			$elm$core$List$head(
				A2(
					$elm$core$List$filter,
					function (_v0) {
						var n = _v0.a;
						return _Utils_eq(n, name);
					},
					pairs)));
	});
var $author$project$GameLog$moveText = function (m) {
	var cards = A2($elm$core$String$join, ', ', m.cards);
	var what = $elm$core$List$isEmpty(m.cards) ? ($elm$core$String$fromInt(m.count) + ' card(s)') : (((m.count > 1) && ($elm$core$List$length(m.cards) === 1)) ? ($elm$core$String$fromInt(m.count) + ('× ' + cards)) : cards);
	return m.player + (': ' + (m.from + (' → ' + (m.to + (': ' + (what + (m.inferred ? ' (inferred)' : '')))))));
};
var $author$project$GameLog$signed = function (n) {
	return (n > 0) ? ('+' + $elm$core$String$fromInt(n)) : $elm$core$String$fromInt(n);
};
var $author$project$GameLog$sideChanges = F3(
	function (name, now, before) {
		var part = F2(
			function (key, pick) {
				var delta = pick(now) - A2(
					$elm$core$Maybe$withDefault,
					pick(now),
					A2($elm$core$Maybe$map, pick, before));
				return (!delta) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
					key + (' ' + ($elm$core$String$fromInt(
						pick(now)) + (' (' + ($author$project$GameLog$signed(delta) + ')')))));
			});
		var parts = A2(
			$elm$core$List$filterMap,
			$elm$core$Basics$identity,
			_List_fromArray(
				[
					A2(
					part,
					'hand',
					function ($) {
						return $.hand;
					}),
					A2(
					part,
					'deck',
					function ($) {
						return $.deck;
					}),
					A2(
					part,
					'discard',
					function ($) {
						return $.discard;
					}),
					A2(
					part,
					'prizes',
					function ($) {
						return $.prizes;
					})
				]));
		return $elm$core$List$isEmpty(parts) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
			name + (': ' + A2($elm$core$String$join, ', ', parts)));
	});
var $author$project$GameLog$review = F2(
	function (options, log) {
		return A2(
			$elm$core$Result$map,
			function (_v0) {
				var start = _v0.a;
				var end = _v0.b;
				var steps = A2(
					$elm$core$List$concatMap,
					function (s) {
						return A2(
							$elm$core$List$map,
							$elm$core$Tuple$pair(s),
							s.steps);
					},
					log.sections);
				var startKey = _Utils_Tuple2(
					start.a,
					A2($elm$core$Maybe$withDefault, 0, start.b));
				var endKey = _Utils_Tuple2(
					end.a,
					A2($elm$core$Maybe$withDefault, 1000000000, end.b));
				var visit = F2(
					function (_v6, state) {
						var s = _v6.a;
						var g = _v6.b;
						var skipped = _Utils_update(
							state,
							{
								prior: $elm$core$Maybe$Just(g.counts)
							});
						var key = _Utils_Tuple2(s.index, g.group);
						if (_Utils_eq(
							A2($elm$core$Basics$compare, key, startKey),
							$elm$core$Basics$LT) || (_Utils_eq(
							A2($elm$core$Basics$compare, key, endKey),
							$elm$core$Basics$GT) || (!_Utils_eq(state.cutAt, $elm$core$Maybe$Nothing)))) {
							return skipped;
						} else {
							var lines = $elm$core$List$concat(
								_List_fromArray(
									[
										(!_Utils_eq(
										state.titled,
										$elm$core$Maybe$Just(s.index))) ? _List_fromArray(
										[
											'## [' + ($elm$core$String$fromInt(s.index) + ('] ' + s.title))
										]) : _List_Nil,
										A2(
										$elm$core$List$indexedMap,
										F2(
											function (i, l) {
												return ((!i) ? A2($author$project$GameLog$column, s.index, g.group) : '      ') + (' ' + $author$project$GameLog$stripIds(l));
											}),
										g.lines),
										A2(
										$elm$core$List$map,
										function (m) {
											return '       moves  ' + $author$project$GameLog$moveText(m);
										},
										g.moves),
										A2(
										$elm$core$List$map,
										function (d) {
											return '       damage ' + (d.pokemon + (' ' + ($author$project$GameLog$signed(d.delta) + (' (now ' + ($elm$core$String$fromInt(d.total) + ')')))));
										},
										g.damage),
										function () {
										var _v2 = A2(
											$elm$core$List$filterMap,
											function (_v3) {
												var name = _v3.a;
												var now = _v3.b;
												return A3(
													$author$project$GameLog$sideChanges,
													name,
													now,
													A2(
														$elm$core$Maybe$andThen,
														$author$project$GameLog$lookup(name),
														state.prior));
											},
											g.counts);
										if (!_v2.b) {
											return _List_Nil;
										} else {
											var changes = _v2;
											return _List_fromArray(
												[
													'       counts ' + A2($elm$core$String$join, ' | ', changes)
												]);
										}
									}(),
										A2(
										$elm$core$List$map,
										function (p) {
											return '       PROBLEM ' + p;
										},
										g.problems),
										A2(
										$elm$core$List$map,
										function (_v5) {
											var note = _v5.b;
											return '       ' + note;
										},
										A2(
											$elm$core$List$filter,
											function (_v4) {
												var at = _v4.a;
												return _Utils_eq(at, key);
											},
											options.notes)),
										(g.ambiguities > 0) ? _List_fromArray(
										[
											'       ambiguous: ' + ($elm$core$String$fromInt(g.ambiguities) + ' choice(s) the viewer had to guess')
										]) : _List_Nil
									]));
							return ((_Utils_cmp(
								state.outCount + $elm$core$List$length(lines),
								options.maxLines) > 0) && (state.steps > 0)) ? _Utils_update(
								skipped,
								{
									cutAt: $elm$core$Maybe$Just(
										A2($author$project$GameLog$positionText, s.index, g.group)),
									titled: $elm$core$Maybe$Just(s.index)
								}) : _Utils_update(
								skipped,
								{
									out: _Utils_ap(
										$elm$core$List$reverse(lines),
										state.out),
									outCount: state.outCount + $elm$core$List$length(lines),
									steps: state.steps + 1,
									titled: $elm$core$Maybe$Just(s.index)
								});
						}
					});
				var _final = A3(
					$elm$core$List$foldl,
					visit,
					{cutAt: $elm$core$Maybe$Nothing, out: _List_Nil, outCount: 0, prior: $elm$core$Maybe$Nothing, steps: 0, titled: $elm$core$Maybe$Nothing},
					steps);
				return A2(
					$elm$core$String$join,
					'\n',
					_Utils_ap(
						$elm$core$List$reverse(_final.out),
						_Utils_ap(
							(!_final.steps) ? _List_fromArray(
								['No steps in that range.']) : _List_Nil,
							function () {
								var _v1 = _final.cutAt;
								if (_v1.$ === 'Just') {
									var at = _v1.a;
									return _List_fromArray(
										[
											'… cut before step ' + (at + (' (maxLines ' + ($elm$core$String$fromInt(options.maxLines) + ('). Ask again from ' + (at + ' or raise max_lines.')))))
										]);
								} else {
									return _List_Nil;
								}
							}())));
			},
			A3(
				$elm$core$Result$map2,
				$elm$core$Tuple$pair,
				$author$project$GameLog$parsePosition(options.from),
				$author$project$GameLog$parsePosition(
					A2($elm$core$Maybe$withDefault, options.from, options.to))));
	});
var $author$project$StateExport$playedText = function (p) {
	return A2(
		$elm$core$String$join,
		' ',
		A2(
			$elm$core$List$cons,
			p.kind,
			A2(
				$elm$core$List$filterMap,
				$elm$core$Basics$identity,
				_List_fromArray(
					[
						p.card,
						A2(
						$elm$core$Maybe$map,
						function (t) {
							return '→ ' + t;
						},
						p.target)
					]))));
};
var $author$project$LegalActions$summary = function (options) {
	var label = function (o) {
		return _Utils_ap(
			A2($elm$core$Maybe$withDefault, o.kind, o.card),
			_Utils_eq(o.certainty, $author$project$LegalActions$CheckCardText) ? '?' : '');
	};
	var part = function (kind) {
		var labels = A3(
			$elm$core$List$foldl,
			F2(
				function (l, acc) {
					return A2($elm$core$List$member, l, acc) ? acc : _Utils_ap(
						acc,
						_List_fromArray(
							[l]));
				}),
			_List_Nil,
			A2(
				$elm$core$List$map,
				label,
				A2(
					$elm$core$List$filter,
					function (o) {
						return _Utils_eq(o.kind, kind);
					},
					options)));
		return _Utils_ap(
			kind,
			($elm$core$List$length(labels) > 6) ? (' (' + ($elm$core$String$fromInt(
				$elm$core$List$length(labels)) + ')')) : (' ' + A2($elm$core$String$join, ', ', labels)));
	};
	var kinds = A3(
		$elm$core$List$foldl,
		F2(
			function (o, acc) {
				return ((o.kind === 'pass') || A2($elm$core$List$member, o.kind, acc)) ? acc : _Utils_ap(
					acc,
					_List_fromArray(
						[o.kind]));
			}),
		_List_Nil,
		options);
	return A2(
		$elm$core$String$join,
		'; ',
		A2($elm$core$List$map, part, kinds));
};
var $author$project$StateExport$textAnswer = F2(
	function (extra, text) {
		return $elm$json$Json$Encode$object(
			_Utils_ap(
				extra,
				_List_fromArray(
					[
						_Utils_Tuple2(
						'text',
						$elm$json$Json$Encode$string(text))
					])));
	});
var $author$project$StateExport$reviewOptions = F2(
	function (prepared, req) {
		var maxSteps = A4($author$project$StateExport$param, req, 'maxSteps', $elm$json$Json$Decode$int, 40);
		var from = A4($author$project$StateExport$param, req, 'from', $elm$json$Json$Decode$string, '');
		var asked = A2(
			$elm$json$Json$Decode$decodeValue,
			A2($elm$json$Json$Decode$field, 'cards', $author$project$LegalActions$factsDecoder),
			req.params);
		var facts = A2($elm$core$Result$withDefault, $elm$core$Dict$empty, asked);
		return A2(
			$elm$core$Result$andThen,
			function (_v0) {
				var start = _v0.a;
				var end = _v0.b;
				var startKey = _Utils_Tuple2(
					start.a,
					A2($elm$core$Maybe$withDefault, 0, start.b));
				var endKey = _Utils_Tuple2(
					end.a,
					A2($elm$core$Maybe$withDefault, 1000000000, end.b));
				var inRange = function (e) {
					return (!_Utils_eq(
						A2(
							$elm$core$Basics$compare,
							_Utils_Tuple2(e.section, e.group),
							startKey),
						$elm$core$Basics$LT)) && (!_Utils_eq(
						A2(
							$elm$core$Basics$compare,
							_Utils_Tuple2(e.section, e.group),
							endKey),
						$elm$core$Basics$GT));
				};
				var steps = A2(
					$elm$core$List$filterMap,
					function (e) {
						return $elm$core$Result$toMaybe(
							A4($author$project$StateExport$legalStep, prepared, facts, e.section, e.group));
					},
					A2($elm$core$List$filter, inRange, prepared.entries));
				if (_Utils_eq(
					$elm$core$Result$toMaybe(asked),
					$elm$core$Maybe$Nothing)) {
					return $elm$core$Result$Ok(
						$elm$json$Json$Encode$object(
							_List_fromArray(
								[
									_Utils_Tuple2(
									'needCards',
									A2(
										$elm$json$Json$Encode$list,
										$author$project$StateExport$encodeCard,
										$author$project$StateExport$uniqueCards(
											A2(
												$elm$core$List$concatMap,
												function ($) {
													return $.needs;
												},
												steps))))
								])));
				} else {
					var moves = A2(
						$elm$core$List$filter,
						function (s) {
							return !_Utils_eq(s.played, $elm$core$Maybe$Nothing);
						},
						steps);
					var shown = A2($elm$core$List$take, maxSteps, moves);
					var line = function (s) {
						return function (options) {
							return A3(
								$elm$core$String$padRight,
								6,
								_Utils_chr(' '),
								$elm$core$String$fromInt(s.cur.section) + ('.' + $elm$core$String$fromInt(s.cur.group))) + (' ' + (s.turnInfo.player + (' could: ' + (($elm$core$String$isEmpty(options) ? 'pass' : (options + '; pass')) + function () {
								var _v1 = s.played;
								if (_v1.$ === 'Just') {
									var p = _v1.a;
									return '\n       played: ' + ($author$project$StateExport$playedText(p) + function () {
										var _v2 = s.listed;
										if (_v2.$ === 'Just') {
											if (_v2.a) {
												return ' (listed)';
											} else {
												return ' (NOT listed: tier-1 rules or card data missing)';
											}
										} else {
											return ' (hand not fully known)';
										}
									}());
								} else {
									return '';
								}
							}()))));
						}(
							$author$project$LegalActions$summary(s.result.options));
					};
					return $elm$core$Result$Ok(
						A2(
							$author$project$StateExport$textAnswer,
							_List_Nil,
							A2(
								$elm$core$String$join,
								'\n',
								_Utils_ap(
									_List_fromArray(
										['Options before each move (tier 1, rules only; `?` = depends on card text, see legal_actions for details):']),
									_Utils_ap(
										A2($elm$core$List$map, line, shown),
										(_Utils_cmp(
											$elm$core$List$length(moves),
											maxSteps) > 0) ? _List_fromArray(
											[
												'(stopped after ' + ($elm$core$String$fromInt(maxSteps) + ' steps; narrow the range)')
											]) : _List_Nil)))));
				}
			},
			A3(
				$elm$core$Result$map2,
				$elm$core$Tuple$pair,
				$author$project$GameLog$parsePosition(from),
				$author$project$GameLog$parsePosition(
					A2(
						$elm$core$Maybe$withDefault,
						from,
						A3($author$project$StateExport$optionalParam, req, 'to', $elm$json$Json$Decode$string)))));
	});
var $author$project$StateExport$sceneAt = F2(
	function (prepared, req) {
		return A2(
			$elm$core$Result$map,
			function (moment) {
				return {
					position: moment.position,
					positionField: _Utils_Tuple2(
						'position',
						$elm$json$Json$Encode$object(
							_List_fromArray(
								[
									_Utils_Tuple2(
									'section',
									$elm$json$Json$Encode$int(req.section)),
									_Utils_Tuple2(
									'group',
									$elm$json$Json$Encode$int(req.group)),
									_Utils_Tuple2(
									'sectionTitle',
									$elm$json$Json$Encode$string(
										A2($author$project$StateExport$sectionTitle, prepared.replay, req.section)))
								])))
				};
			},
			A3($author$project$StateExport$momentAt, prepared, req.section, req.group));
	});
var $author$project$GameLog$firstLine = function (step) {
	return A2(
		$elm$core$Maybe$withDefault,
		'',
		$elm$core$List$head(step.lines));
};
var $author$project$GameLog$search = F3(
	function (options, query, log) {
		var needle = $elm$core$String$toLower(query);
		var matching = function (step) {
			return A2(
				$elm$core$List$filter,
				function (l) {
					return A2(
						$elm$core$String$contains,
						needle,
						$elm$core$String$toLower(
							$author$project$GameLog$stripIds(l))) || A2(
						$elm$core$String$contains,
						needle,
						$elm$core$String$toLower(l));
				},
				step.lines);
		};
		var all = A2(
			$elm$core$List$concatMap,
			function (s) {
				return A2(
					$elm$core$List$filterMap,
					function (g) {
						var _v0 = matching(g);
						if (!_v0.b) {
							return $elm$core$Maybe$Nothing;
						} else {
							var lines = _v0;
							return $elm$core$Maybe$Just(
								{
									group: g.group,
									matches: A2(
										$elm$core$List$map,
										$author$project$GameLog$stripIds,
										A2($elm$core$List$take, 3, lines)),
									section: s.index,
									step: $author$project$GameLog$stripIds(
										$author$project$GameLog$firstLine(g)),
									title: s.title
								});
						}
					},
					s.steps);
			},
			log.sections);
		return {
			hits: A2($elm$core$List$take, options.maxResults, all),
			query: query,
			steps: $elm$core$List$length(all)
		};
	});
var $author$project$Position$encodeCard = function (card) {
	return $elm$json$Json$Encode$object(
		_List_fromArray(
			[
				_Utils_Tuple2(
				'id',
				$elm$json$Json$Encode$string(card.id)),
				_Utils_Tuple2(
				'name',
				$elm$json$Json$Encode$string(card.name))
			]));
};
var $author$project$Position$encodePokemon = function (p) {
	return $elm$json$Json$Encode$object(
		_List_fromArray(
			[
				_Utils_Tuple2(
				'instance',
				$elm$json$Json$Encode$int(p.instance)),
				_Utils_Tuple2(
				'card',
				$author$project$Position$encodeCard(p.card)),
				_Utils_Tuple2(
				'evolvedFrom',
				A2($elm$json$Json$Encode$list, $author$project$Position$encodeCard, p.evolvedFrom)),
				_Utils_Tuple2(
				'attached',
				A2($elm$json$Json$Encode$list, $author$project$Position$encodeCard, p.attached)),
				_Utils_Tuple2(
				'damage',
				$elm$json$Json$Encode$int(p.damage)),
				_Utils_Tuple2(
				'conditions',
				A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, p.conditions))
			]));
};
var $author$project$Position$encodeSide = function (side) {
	return $elm$json$Json$Encode$object(
		_List_fromArray(
			[
				_Utils_Tuple2(
				'player',
				$elm$json$Json$Encode$string(side.player)),
				_Utils_Tuple2(
				'active',
				A2(
					$elm$core$Maybe$withDefault,
					$elm$json$Json$Encode$null,
					A2($elm$core$Maybe$map, $author$project$Position$encodePokemon, side.active))),
				_Utils_Tuple2(
				'bench',
				A2($elm$json$Json$Encode$list, $author$project$Position$encodePokemon, side.bench)),
				_Utils_Tuple2(
				'hand',
				$elm$json$Json$Encode$object(
					_List_fromArray(
						[
							_Utils_Tuple2(
							'count',
							$elm$json$Json$Encode$int(
								$elm$core$List$length(side.hand.known) + side.hand.unknown)),
							_Utils_Tuple2(
							'knownCards',
							A2($elm$json$Json$Encode$list, $author$project$Position$encodeCard, side.hand.known)),
							_Utils_Tuple2(
							'unknownCards',
							$elm$json$Json$Encode$int(side.hand.unknown))
						]))),
				_Utils_Tuple2(
				'deck',
				$elm$json$Json$Encode$int(side.deck)),
				_Utils_Tuple2(
				'discard',
				$elm$json$Json$Encode$object(
					_List_fromArray(
						[
							_Utils_Tuple2(
							'count',
							$elm$json$Json$Encode$int(side.discardCount)),
							_Utils_Tuple2(
							'cards',
							A2($elm$json$Json$Encode$list, $author$project$Position$encodeCard, side.discard))
						]))),
				_Utils_Tuple2(
				'prizes',
				$elm$json$Json$Encode$object(
					_List_fromArray(
						[
							_Utils_Tuple2(
							'remaining',
							$elm$json$Json$Encode$int(side.prizesLeft)),
							_Utils_Tuple2(
							'takenCards',
							A2(
								$elm$json$Json$Encode$list,
								A2(
									$elm$core$Basics$composeR,
									$elm$core$Maybe$map($author$project$Position$encodeCard),
									$elm$core$Maybe$withDefault($elm$json$Json$Encode$null)),
								side.prizesTaken))
						]))),
				_Utils_Tuple2(
				'cardsUnderPokemon',
				$elm$json$Json$Encode$int(side.buried))
			]));
};
var $author$project$Position$encode = function (position) {
	return _List_fromArray(
		[
			_Utils_Tuple2(
			'board',
			$elm$json$Json$Encode$object(
				_List_fromArray(
					[
						_Utils_Tuple2(
						'red',
						$author$project$Position$encodeSide(position.red)),
						_Utils_Tuple2(
						'blue',
						$author$project$Position$encodeSide(position.blue))
					]))),
			_Utils_Tuple2(
			'stadium',
			function () {
				var _v0 = position.stadium;
				if (_v0.$ === 'Just') {
					var st = _v0.a;
					return $elm$json$Json$Encode$object(
						_List_fromArray(
							[
								_Utils_Tuple2(
								'player',
								$elm$json$Json$Encode$string(st.player)),
								_Utils_Tuple2(
								'card',
								$author$project$Position$encodeCard(st.card)),
								_Utils_Tuple2(
								'otherHalves',
								A2($elm$json$Json$Encode$list, $author$project$Position$encodeCard, st.otherHalves))
							]));
				} else {
					return $elm$json$Json$Encode$null;
				}
			}())
		]);
};
var $author$project$StateExport$encodeChoicePoint = function (point) {
	return $elm$json$Json$Encode$object(
		_List_fromArray(
			[
				_Utils_Tuple2(
				'line',
				$elm$json$Json$Encode$int(point.line)),
				_Utils_Tuple2(
				'player',
				$elm$json$Json$Encode$string(point.player)),
				_Utils_Tuple2(
				'card',
				$author$project$StateExport$encodeCard(point.card)),
				_Utils_Tuple2(
				'question',
				$elm$json$Json$Encode$string(point.label)),
				_Utils_Tuple2(
				'options',
				A2(
					$elm$json$Json$Encode$list,
					function (c) {
						return $elm$json$Json$Encode$object(
							_List_fromArray(
								[
									_Utils_Tuple2(
									'instance',
									$elm$json$Json$Encode$int(c.instance)),
									_Utils_Tuple2(
									'slot',
									$elm$json$Json$Encode$string(c.slot))
								]));
					},
					point.candidates)),
				_Utils_Tuple2(
				'assumed',
				$elm$json$Json$Encode$int(point.chosen)),
				_Utils_Tuple2(
				'decidedByUser',
				$elm$json$Json$Encode$bool(point.decided))
			]));
};
var $author$project$StateExport$encodeMove = function (move) {
	return $elm$json$Json$Encode$object(
		_List_fromArray(
			[
				_Utils_Tuple2(
				'player',
				$elm$json$Json$Encode$string(move.player)),
				_Utils_Tuple2(
				'cards',
				A2($elm$json$Json$Encode$list, $author$project$StateExport$encodeCard, move.cards)),
				_Utils_Tuple2(
				'count',
				$elm$json$Json$Encode$int(move.count)),
				_Utils_Tuple2(
				'from',
				$elm$json$Json$Encode$string(
					$author$project$StateExport$zoneName(move.from))),
				_Utils_Tuple2(
				'to',
				$elm$json$Json$Encode$string(
					$author$project$StateExport$zoneName(move.to))),
				_Utils_Tuple2(
				'inferred',
				$elm$json$Json$Encode$bool(move.inferred))
			]));
};
var $author$project$StateExport$encodeStep = function (group) {
	return $elm$json$Json$Encode$object(
		_List_fromArray(
			[
				_Utils_Tuple2(
				'lines',
				A2(
					$elm$json$Json$Encode$list,
					$elm$json$Json$Encode$string,
					$author$project$StateExport$stepLines(group))),
				_Utils_Tuple2(
				'moves',
				A2($elm$json$Json$Encode$list, $author$project$StateExport$encodeMove, group.moves)),
				_Utils_Tuple2(
				'problems',
				A2(
					$elm$json$Json$Encode$list,
					function (p) {
						return $elm$json$Json$Encode$object(
							_List_fromArray(
								[
									_Utils_Tuple2(
									'line',
									$elm$json$Json$Encode$int(p.line)),
									_Utils_Tuple2(
									'message',
									$elm$json$Json$Encode$string(p.message))
								]));
					},
					group.problems)),
				_Utils_Tuple2(
				'ambiguities',
				A2($elm$json$Json$Encode$list, $author$project$StateExport$encodeChoicePoint, group.choicePoints))
			]));
};
var $author$project$StateExport$snapshot = F2(
	function (prepared, req) {
		return A2(
			$elm$core$Result$andThen,
			function (moment) {
				return A2(
					$elm$core$Result$map,
					function (_v0) {
						var position = _v0.a;
						var notes = _v0.b;
						var players = prepared.players;
						return $elm$json$Json$Encode$object(
							_Utils_ap(
								_List_fromArray(
									[
										_Utils_Tuple2(
										'position',
										$elm$json$Json$Encode$object(
											_List_fromArray(
												[
													_Utils_Tuple2(
													'section',
													$elm$json$Json$Encode$int(req.section)),
													_Utils_Tuple2(
													'group',
													$elm$json$Json$Encode$int(req.group)),
													_Utils_Tuple2(
													'sectionTitle',
													$elm$json$Json$Encode$string(
														A2($author$project$StateExport$sectionTitle, prepared.replay, req.section))),
													_Utils_Tuple2(
													'turnRules',
													$elm$json$Json$Encode$string(
														A2($author$project$StateExport$turnRules, prepared.replay, req.section))),
													_Utils_Tuple2(
													'sectionCount',
													$elm$json$Json$Encode$int(
														$elm$core$List$length(prepared.replay.sections))),
													_Utils_Tuple2(
													'groupsInSection',
													$elm$json$Json$Encode$int(
														$elm$core$List$length(
															A2(
																$elm$core$List$filter,
																function (e) {
																	return _Utils_eq(e.section, req.section);
																},
																prepared.entries))))
												]))),
										_Utils_Tuple2(
										'players',
										$elm$json$Json$Encode$object(
											_List_fromArray(
												[
													_Utils_Tuple2(
													'red',
													$elm$json$Json$Encode$string(players.red)),
													_Utils_Tuple2(
													'blue',
													$elm$json$Json$Encode$string(players.blue))
												]))),
										_Utils_Tuple2(
										'recorder',
										$elm$json$Json$Encode$string(players.red)),
										_Utils_Tuple2(
										'step',
										$author$project$StateExport$encodeStep(moment.entry.enriched))
									]),
								_Utils_ap(
									$author$project$Position$encode(position),
									_Utils_ap(
										_List_fromArray(
											[
												_Utils_Tuple2(
												'cardRefs',
												A2(
													$elm$json$Json$Encode$list,
													$author$project$StateExport$encodeCard,
													$author$project$StateExport$uniqueCards(
														_Utils_ap(
															$author$project$Position$cardRefs(position),
															$author$project$StateExport$stepCards(moment.entry.enriched)))))
											]),
										$elm$core$List$isEmpty(notes) ? _List_Nil : _List_fromArray(
											[
												_Utils_Tuple2(
												'edited',
												$elm$json$Json$Encode$bool(true)),
												_Utils_Tuple2(
												'notes',
												A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, notes))
											])))));
					},
					A2($author$project$StateExport$edited, req, moment.position));
			},
			A3($author$project$StateExport$momentAt, prepared, req.section, req.group));
	});
var $author$project$StateExport$sourceDecoder = function () {
	var moveList = function (field) {
		return $elm$json$Json$Decode$oneOf(
			_List_fromArray(
				[
					A2(
					$elm$json$Json$Decode$field,
					field,
					$elm$json$Json$Decode$list(
						A3(
							$elm$json$Json$Decode$map2,
							$elm$core$Tuple$pair,
							A2($elm$json$Json$Decode$field, 'name', $elm$json$Json$Decode$string),
							$elm$json$Json$Decode$oneOf(
								_List_fromArray(
									[
										A2($elm$json$Json$Decode$field, 'text', $elm$json$Json$Decode$string),
										$elm$json$Json$Decode$succeed('')
									]))))),
					$elm$json$Json$Decode$succeed(_List_Nil)
				]));
	};
	return $elm$json$Json$Decode$dict(
		A4(
			$elm$json$Json$Decode$map3,
			F3(
				function (rule, attacks, abilities) {
					return {
						moves: _Utils_ap(attacks, abilities),
						rule: rule
					};
				}),
			$elm$json$Json$Decode$oneOf(
				_List_fromArray(
					[
						A2(
						$elm$json$Json$Decode$field,
						'rule',
						$elm$json$Json$Decode$nullable($elm$json$Json$Decode$string)),
						$elm$json$Json$Decode$succeed($elm$core$Maybe$Nothing)
					])),
			moveList('attacks'),
			moveList('abilities')));
}();
var $author$project$GameLog$timeline = F2(
	function (options, log) {
		var sectionLines = function (s) {
			var stepLine = function (g) {
				var tags = $elm$core$List$isEmpty(g.markers) ? '' : ('   {' + (A2($elm$core$String$join, '; ', g.markers) + '}'));
				return A2($author$project$GameLog$positionText, s.index, g.group) + ('  ' + ($author$project$GameLog$stripIds(
					$author$project$GameLog$firstLine(g)) + tags));
			};
			var shown = options.highlightsOnly ? A2(
				$elm$core$List$filter,
				function (g) {
					return !$elm$core$List$isEmpty(g.markers);
				},
				s.steps) : s.steps;
			return A2(
				$elm$core$List$cons,
				'## [' + ($elm$core$String$fromInt(s.index) + ('] ' + (s.title + (' (' + ($elm$core$String$fromInt(
					$elm$core$List$length(s.steps)) + ' steps)'))))),
				A2($elm$core$List$map, stepLine, shown));
		};
		var inRange = function (s) {
			return (_Utils_cmp(s.index, options.fromSection) > -1) && A2(
				$elm$core$Maybe$withDefault,
				true,
				A2(
					$elm$core$Maybe$map,
					function (to) {
						return _Utils_cmp(s.index, to) < 1;
					},
					options.toSection));
		};
		return A2(
			$elm$core$String$join,
			'\n',
			A2(
				$elm$core$List$concatMap,
				sectionLines,
				A2($elm$core$List$filter, inRange, log.sections)));
	});
var $author$project$Action$ZDeck = {$: 'ZDeck'};
var $author$project$Action$ZDiscard = {$: 'ZDiscard'};
var $author$project$Action$ZHand = {$: 'ZHand'};
var $author$project$StateExport$searchKind = function (text) {
	var lower = $elm$core$String$toLower(text);
	return A2($elm$core$String$contains, 'search your deck', lower) ? $elm$core$Maybe$Just('search') : ((A2($elm$core$String$contains, 'look at the top', lower) && A2($elm$core$String$contains, 'hand', lower)) ? $elm$core$Maybe$Just('look-at-top') : $elm$core$Maybe$Nothing);
};
var $author$project$StateExport$stepSource = F2(
	function (sources, action) {
		switch (action.$) {
			case 'PlayedTrainer':
				var x = action.a;
				return $elm$core$Maybe$Just(
					_Utils_Tuple3(
						x.card,
						x.card.name,
						A2(
							$elm$core$Maybe$withDefault,
							'',
							A2(
								$elm$core$Maybe$andThen,
								function ($) {
									return $.rule;
								},
								A2($elm$core$Dict$get, x.card.id, sources)))));
			case 'UsedAttack':
				var x = action.a;
				return $elm$core$Maybe$Just(
					_Utils_Tuple3(
						x.attacker.card,
						x.move,
						A2(
							$elm$core$Maybe$withDefault,
							'',
							A2(
								$elm$core$Maybe$map,
								$elm$core$Tuple$second,
								A2(
									$elm$core$Maybe$andThen,
									A2(
										$elm$core$Basics$composeR,
										$elm$core$List$filter(
											function (_v1) {
												var n = _v1.a;
												return _Utils_eq(n, x.move);
											}),
										$elm$core$List$head),
									A2(
										$elm$core$Maybe$map,
										function ($) {
											return $.moves;
										},
										A2($elm$core$Dict$get, x.attacker.card.id, sources)))))));
			default:
				return $elm$core$Maybe$Nothing;
		}
	});
var $author$project$StateExport$tutoring = F4(
	function (prepared, sources, section, group) {
		var upTo = A2(
			$elm$core$List$filter,
			function (e) {
				return !_Utils_eq(
					A2(
						$elm$core$Basics$compare,
						_Utils_Tuple2(e.section, e.group),
						_Utils_Tuple2(section, group)),
					$elm$core$Basics$GT);
			},
			prepared.entries);
		var toHand = F2(
			function (player, e) {
				return A2(
					$elm$core$List$filter,
					function (m) {
						return _Utils_eq(m.player, player) && (_Utils_eq(m.from, $author$project$Action$ZDeck) && _Utils_eq(m.to, $author$project$Action$ZHand));
					},
					e.enriched.moves);
			});
		var playerOf = function (e) {
			var _v4 = $elm$core$List$head(
				A2($elm$core$List$drop, e.section, prepared.replay.sections));
			if ((_v4.$ === 'Just') && (_v4.a.$ === 'TurnSection')) {
				var _v5 = _v4.a;
				var t = _v5.a;
				return $elm$core$Maybe$Just(t.player);
			} else {
				return $elm$core$Maybe$Nothing;
			}
		};
		var later = F2(
			function (e, player) {
				return A2(
					$elm$core$List$filterMap,
					function (x) {
						var mine = A2(
							$elm$core$List$filter,
							function (m) {
								return _Utils_eq(m.player, player) && _Utils_eq(m.from, $author$project$Action$ZHand);
							},
							x.enriched.moves);
						var into = function (target) {
							return $elm$core$List$sum(
								A2(
									$elm$core$List$map,
									function ($) {
										return $.count;
									},
									A2(
										$elm$core$List$filter,
										function (m) {
											return _Utils_eq(m.to, target);
										},
										mine)));
						};
						var shuffled = into($author$project$Action$ZDeck);
						var thrown = into($author$project$Action$ZDiscard);
						return (shuffled > 0) ? $elm$core$Maybe$Just(
							$elm$core$String$fromInt(x.section) + ('.' + ($elm$core$String$fromInt(x.group) + (': ' + ($elm$core$String$fromInt(shuffled) + ' card(s) from the hand shuffled into the deck'))))) : ((thrown >= 3) ? $elm$core$Maybe$Just(
							$elm$core$String$fromInt(x.section) + ('.' + ($elm$core$String$fromInt(x.group) + (': ' + ($elm$core$String$fromInt(thrown) + ' card(s) discarded from the hand'))))) : $elm$core$Maybe$Nothing);
					},
					A2(
						$elm$core$List$filter,
						function (x) {
							return _Utils_eq(
								A2(
									$elm$core$Basics$compare,
									_Utils_Tuple2(x.section, x.group),
									_Utils_Tuple2(e.section, e.group)),
								$elm$core$Basics$GT);
						},
						upTo));
			});
		var candidates = A2(
			$elm$core$List$filterMap,
			function (e) {
				return A2(
					$elm$core$Maybe$andThen,
					function (player) {
						return $elm$core$List$isEmpty(
							A2(toHand, player, e)) ? $elm$core$Maybe$Nothing : A2(
							$elm$core$Maybe$map,
							function (s) {
								return _Utils_Tuple3(e, player, s);
							},
							A2($author$project$StateExport$stepSource, sources, e.enriched.action));
					},
					playerOf(e));
			},
			upTo);
		return _Utils_Tuple2(
			$author$project$StateExport$uniqueCards(
				A2(
					$elm$core$List$map,
					function (_v0) {
						var _v1 = _v0.c;
						var card = _v1.a;
						return card;
					},
					candidates)),
			A2(
				$elm$core$List$filterMap,
				function (_v2) {
					var e = _v2.a;
					var player = _v2.b;
					var _v3 = _v2.c;
					var name = _v3.b;
					var text = _v3.c;
					return A2(
						$elm$core$Maybe$map,
						function (kind) {
							var moves = A2(toHand, player, e);
							return {
								cards: A2(
									$elm$core$List$concatMap,
									function (m) {
										return A2(
											$elm$core$List$map,
											function ($) {
												return $.name;
											},
											m.cards);
									},
									moves),
								count: $elm$core$List$sum(
									A2(
										$elm$core$List$map,
										function ($) {
											return $.count;
										},
										moves)),
								disrupted: A2(later, e, player),
								group: e.group,
								kind: kind,
								player: player,
								section: e.section,
								source: name
							};
						},
						$author$project$StateExport$searchKind(text));
				},
				candidates));
	});
var $author$project$StateExport$encodeTutoring = function (t) {
	return $elm$json$Json$Encode$object(
		_Utils_ap(
			_List_fromArray(
				[
					_Utils_Tuple2(
					'position',
					$elm$json$Json$Encode$string(
						$elm$core$String$fromInt(t.section) + ('.' + $elm$core$String$fromInt(t.group)))),
					_Utils_Tuple2(
					'player',
					$elm$json$Json$Encode$string(t.player)),
					_Utils_Tuple2(
					'source',
					$elm$json$Json$Encode$string(t.source)),
					_Utils_Tuple2(
					'kind',
					$elm$json$Json$Encode$string(t.kind)),
					_Utils_Tuple2(
					'count',
					$elm$json$Json$Encode$int(t.count)),
					_Utils_Tuple2(
					'cards',
					_Utils_eq(
						$elm$core$List$length(t.cards),
						t.count) ? A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, t.cards) : $elm$json$Json$Encode$null)
				]),
			$elm$core$List$isEmpty(t.disrupted) ? _List_Nil : _List_fromArray(
				[
					_Utils_Tuple2(
					'possiblyDisruptedBy',
					A2($elm$json$Json$Encode$list, $elm$json$Json$Encode$string, t.disrupted))
				])));
};
var $author$project$StateExport$tutoringAnswer = F2(
	function (prepared, req) {
		var _v0 = A2(
			$elm$json$Json$Decode$decodeValue,
			A2($elm$json$Json$Decode$field, 'cards', $author$project$StateExport$sourceDecoder),
			req.params);
		if (_v0.$ === 'Err') {
			return $elm$core$Result$Ok(
				$elm$json$Json$Encode$object(
					_List_fromArray(
						[
							_Utils_Tuple2(
							'needCards',
							A2(
								$elm$json$Json$Encode$list,
								$author$project$StateExport$encodeCard,
								A4($author$project$StateExport$tutoring, prepared, $elm$core$Dict$empty, req.section, req.group).a))
						])));
		} else {
			var sources = _v0.a;
			return $elm$core$Result$Ok(
				$elm$json$Json$Encode$object(
					_List_fromArray(
						[
							_Utils_Tuple2(
							'tutoring',
							A2(
								$elm$json$Json$Encode$list,
								$author$project$StateExport$encodeTutoring,
								A4($author$project$StateExport$tutoring, prepared, sources, req.section, req.group).b))
						])));
		}
	});
var $author$project$StateExport$tutoringNote = function (t) {
	return 'SEARCH ' + (t.player + (' chose by ' + (t.source + (' (' + (t.kind + ('): ' + ((_Utils_eq(
		$elm$core$List$length(t.cards),
		t.count) ? A2($elm$core$String$join, ', ', t.cards) : ($elm$core$String$fromInt(t.count) + ' card(s), not named in the log')) + ($elm$core$List$isEmpty(t.disrupted) ? '' : ('; hand possibly disrupted later (' + (A2($elm$core$String$join, '; ', t.disrupted) + ')'))))))))));
};
var $author$project$StateExport$answer = F2(
	function (prepared, req) {
		var _v0 = req.kind;
		switch (_v0) {
			case 'snapshot':
				return A2($author$project$StateExport$snapshot, prepared, req);
			case 'render':
				return A2($author$project$StateExport$render, prepared, req);
			case 'odds':
				return A2(
					$author$project$StateExport$odds,
					A2($author$project$StateExport$sceneAt, prepared, req),
					req);
			case 'oddsState':
				return A2($author$project$StateExport$oddsState, prepared, req);
			case 'legal':
				return A2($author$project$StateExport$legal, prepared, req);
			case 'reviewOptions':
				return A2($author$project$StateExport$reviewOptions, prepared, req);
			case 'tutoring':
				return A2($author$project$StateExport$tutoringAnswer, prepared, req);
			case 'plan':
				return A2($author$project$StateExport$planAnswer, prepared, req);
			case 'chain':
				return A2(
					$author$project$StateExport$chain,
					A2($author$project$StateExport$sceneAt, prepared, req),
					req);
			case 'timeline':
				return $elm$core$Result$Ok(
					A2(
						$author$project$StateExport$textAnswer,
						_List_fromArray(
							[
								_Utils_Tuple2(
								'players',
								$elm$json$Json$Encode$object(
									_List_fromArray(
										[
											_Utils_Tuple2(
											'red',
											$elm$json$Json$Encode$string(prepared.players.red)),
											_Utils_Tuple2(
											'blue',
											$elm$json$Json$Encode$string(prepared.players.blue))
										])))
							]),
						A2(
							$author$project$GameLog$timeline,
							{
								fromSection: A4($author$project$StateExport$param, req, 'fromSection', $elm$json$Json$Decode$int, 0),
								highlightsOnly: A4($author$project$StateExport$param, req, 'highlightsOnly', $elm$json$Json$Decode$bool, false),
								toSection: A3($author$project$StateExport$optionalParam, req, 'toSection', $elm$json$Json$Decode$int)
							},
							$author$project$StateExport$gameLog(prepared))));
			case 'search':
				return $elm$core$Result$Ok(
					$author$project$GameLog$encodeSearch(
						A3(
							$author$project$GameLog$search,
							{
								maxResults: A4($author$project$StateExport$param, req, 'maxResults', $elm$json$Json$Decode$int, 40)
							},
							A4($author$project$StateExport$param, req, 'query', $elm$json$Json$Decode$string, ''),
							$author$project$StateExport$gameLog(prepared))));
			case 'getLog':
				var from = A4($author$project$StateExport$param, req, 'fromSection', $elm$json$Json$Decode$int, 0);
				return $elm$core$Result$Ok(
					A2(
						$author$project$StateExport$textAnswer,
						_List_Nil,
						A2(
							$author$project$GameLog$range,
							{
								fromSection: from,
								ids: A4($author$project$StateExport$param, req, 'ids', $elm$json$Json$Decode$bool, false),
								maxLines: A4($author$project$StateExport$param, req, 'maxLines', $elm$json$Json$Decode$int, 300),
								toSection: A4($author$project$StateExport$param, req, 'toSection', $elm$json$Json$Decode$int, from)
							},
							$author$project$StateExport$gameLog(prepared))));
			case 'review':
				var to = A3($author$project$StateExport$optionalParam, req, 'to', $elm$json$Json$Decode$string);
				var from = A4($author$project$StateExport$param, req, 'from', $elm$json$Json$Decode$string, '');
				var notes = function () {
					var _v1 = _Utils_Tuple2(
						A2(
							$elm$json$Json$Decode$decodeValue,
							A2($elm$json$Json$Decode$field, 'cards', $author$project$StateExport$sourceDecoder),
							req.params),
						$author$project$GameLog$parsePosition(
							A2($elm$core$Maybe$withDefault, from, to)));
					if ((_v1.a.$ === 'Ok') && (_v1.b.$ === 'Ok')) {
						var sources = _v1.a.a;
						var _v2 = _v1.b.a;
						var endSection = _v2.a;
						var endGroup = _v2.b;
						return A2(
							$elm$core$List$map,
							function (t) {
								return _Utils_Tuple2(
									_Utils_Tuple2(t.section, t.group),
									$author$project$StateExport$tutoringNote(t));
							},
							A4(
								$author$project$StateExport$tutoring,
								prepared,
								sources,
								endSection,
								A2($elm$core$Maybe$withDefault, 1000000000, endGroup)).b);
					} else {
						return _List_Nil;
					}
				}();
				return A2(
					$elm$core$Result$map,
					$author$project$StateExport$textAnswer(_List_Nil),
					A2(
						$author$project$GameLog$review,
						{
							from: from,
							maxLines: A4($author$project$StateExport$param, req, 'maxLines', $elm$json$Json$Decode$int, 400),
							notes: notes,
							to: to
						},
						$author$project$StateExport$gameLog(prepared)));
			case 'reviewNeeds':
				var end = $author$project$GameLog$parsePosition(
					A2(
						$elm$core$Maybe$withDefault,
						A4($author$project$StateExport$param, req, 'from', $elm$json$Json$Decode$string, ''),
						A3($author$project$StateExport$optionalParam, req, 'to', $elm$json$Json$Decode$string)));
				if (end.$ === 'Ok') {
					var _v4 = end.a;
					var endSection = _v4.a;
					var endGroup = _v4.b;
					return $elm$core$Result$Ok(
						$elm$json$Json$Encode$object(
							_List_fromArray(
								[
									_Utils_Tuple2(
									'needCards',
									A2(
										$elm$json$Json$Encode$list,
										$author$project$StateExport$encodeCard,
										A4(
											$author$project$StateExport$tutoring,
											prepared,
											$elm$core$Dict$empty,
											endSection,
											A2($elm$core$Maybe$withDefault, 1000000000, endGroup)).a))
								])));
				} else {
					var message = end.a;
					return $elm$core$Result$Err(message);
				}
			default:
				var other = _v0;
				return $elm$core$Result$Err('Unknown request kind: ' + other);
		}
	});
var $author$project$CardKnowledge$ExtraDamageToBench = {$: 'ExtraDamageToBench'};
var $author$project$Enrich$asDetailWithBullets = function (g) {
	return {
		action: g.action,
		bullets: A2(
			$elm$core$List$map,
			function (d) {
				return {action: d.action, raw: d.raw};
			},
			g.details),
		raw: g.raw
	};
};
var $author$project$CardKnowledge$Activated = function (a) {
	return {$: 'Activated', a: a};
};
var $author$project$CardKnowledge$AttachesFromActive = {$: 'AttachesFromActive'};
var $author$project$CardKnowledge$AttachesFromBoard = {$: 'AttachesFromBoard'};
var $author$project$CardKnowledge$AttachesFromDeck = {$: 'AttachesFromDeck'};
var $author$project$CardKnowledge$AttachesFromDiscard = {$: 'AttachesFromDiscard'};
var $author$project$CardKnowledge$AttachesToNewestCopy = {$: 'AttachesToNewestCopy'};
var $author$project$CardKnowledge$AttachesToOnePokemon = {$: 'AttachesToOnePokemon'};
var $author$project$CardKnowledge$BothPlayersDraw = {$: 'BothPlayersDraw'};
var $author$project$CardKnowledge$CountersOnActive = {$: 'CountersOnActive'};
var $author$project$CardKnowledge$CountersOnBench = {$: 'CountersOnBench'};
var $author$project$CardKnowledge$DiscardsFromDeck = {$: 'DiscardsFromDeck'};
var $author$project$CardKnowledge$DiscardsFromHand = {$: 'DiscardsFromHand'};
var $author$project$CardKnowledge$DiscardsFromOpponentHand = {$: 'DiscardsFromOpponentHand'};
var $author$project$CardKnowledge$EvolvesFromDeck = {$: 'EvolvesFromDeck'};
var $author$project$CardKnowledge$PlayedTrainer = function (a) {
	return {$: 'PlayedTrainer', a: a};
};
var $author$project$CardKnowledge$ReturnsFromBoardToHand = {$: 'ReturnsFromBoardToHand'};
var $author$project$CardKnowledge$ShufflesFromDiscard = {$: 'ShufflesFromDiscard'};
var $author$project$CardKnowledge$ShufflesOpponentBench = {$: 'ShufflesOpponentBench'};
var $author$project$CardKnowledge$UsedMove = function (a) {
	return {$: 'UsedMove', a: a};
};
var $author$project$CardKnowledge$UsedMoveByAny = function (a) {
	return {$: 'UsedMoveByAny', a: a};
};
var $author$project$CardKnowledge$entries = _List_fromArray(
	[
		{
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Powerful Hand', pokemon: 'Alakazam'}),
		name: 'Alakazam',
		note: 'Place 2 damage counters on your opponent\'s Active Pokémon for each card in your hand.',
		rule: $author$project$CardKnowledge$CountersOnActive
	},
		{
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Seething Spirit', pokemon: 'Blaziken ex'}),
		name: 'Blaziken ex',
		note: 'Once during your turn, you may attach a Basic Energy card from your discard pile to 1 of your Pokémon.',
		rule: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		appearsAs: $author$project$CardKnowledge$Activated('Boomerang Energy'),
		name: 'Boomerang Energy',
		note: 'Discarded by an attack\'s cost, it attaches itself again from the discard pile.',
		rule: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Phantom Dive', pokemon: 'Dragapult ex'}),
		name: 'Dragapult ex',
		note: 'Put 6 damage counters on your opponent\'s Benched Pokémon in any way you like.',
		rule: $author$project$CardKnowledge$CountersOnBench
	},
		{
		appearsAs: $author$project$CardKnowledge$PlayedTrainer('Earthen Vessel'),
		name: 'Earthen Vessel',
		note: 'You can use this card only if you discard another card from your hand. Search your deck for up to 2 Basic Energy cards, reveal them, and put them into your hand. Then, shuffle your deck.',
		rule: $author$project$CardKnowledge$DiscardsFromHand
	},
		{
		appearsAs: $author$project$CardKnowledge$PlayedTrainer('Energy Recycler'),
		name: 'Energy Recycler',
		note: 'Shuffle up to 4 Basic Energy cards from your discard pile into your deck.',
		rule: $author$project$CardKnowledge$ShufflesFromDiscard
	},
		{
		appearsAs: $author$project$CardKnowledge$PlayedTrainer('Energy Switch'),
		name: 'Energy Switch',
		note: 'Move a basic Energy from 1 of your Benched Pokémon to your Active Pokémon.',
		rule: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		appearsAs: $author$project$CardKnowledge$PlayedTrainer('Explorer\'s Guidance'),
		name: 'Explorer\'s Guidance',
		note: 'Look at the top 6 cards of your deck and put 2 of them into your hand. Discard the other cards.',
		rule: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Psychic Embrace', pokemon: 'Gardevoir ex'}),
		name: 'Gardevoir ex',
		note: 'As often as you like during your turn, you may attach a Basic Psychic Energy card from your discard pile to 1 of your Psychic Pokémon. If you attached Energy to a Pokémon in this way, put 2 damage counters on that Pokémon.',
		rule: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		appearsAs: $author$project$CardKnowledge$PlayedTrainer('Grand Tree'),
		name: 'Grand Tree',
		note: 'Once per turn, each player may search their deck for a Stage 1 (then a Stage 2) Pokémon and evolve a Basic Pokémon with it.',
		rule: $author$project$CardKnowledge$EvolvesFromDeck
	},
		{
		appearsAs: $author$project$CardKnowledge$Activated('Handheld Fan'),
		name: 'Handheld Fan',
		note: 'If the Pokémon this is attached to is Active and is damaged by an attack, move an Energy from the Attacking Pokémon to 1 of your opponent\'s Benched Pokémon.',
		rule: $author$project$CardKnowledge$AttachesFromActive
	},
		{
		appearsAs: $author$project$CardKnowledge$PlayedTrainer('Iono'),
		name: 'Iono',
		note: 'Each player shuffles their hand and puts it on the bottom of their deck. If they put any cards there, they draw a card for each of their remaining Prize cards.',
		rule: $author$project$CardKnowledge$BothPlayersDraw
	},
		{
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Rapid Vernier', pokemon: 'Iron Leaves ex'}),
		name: 'Iron Leaves ex',
		note: 'When you play this Pokémon from your hand onto your Bench during your turn, you may switch it with your Active Pokémon. If you do, you may move any amount of Energy from your other Pokémon to this Pokémon.',
		rule: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Volt Cyclone', pokemon: 'Iron Thorns ex'}),
		name: 'Iron Thorns ex',
		note: 'Move an Energy from this Pokémon to 1 of your Benched Pokémon.',
		rule: $author$project$CardKnowledge$AttachesFromActive
	},
		{
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Shadow Bullet', pokemon: 'Marnie\'s Grimmsnarl ex'}),
		name: 'Marnie\'s Grimmsnarl ex',
		note: 'This attack also does 30 damage to 1 of your opponent\'s Benched Pokémon.',
		rule: $author$project$CardKnowledge$ExtraDamageToBench
	},
		{
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Aura Jab', pokemon: 'Mega Lucario ex'}),
		name: 'Mega Lucario ex',
		note: 'Attach up to 3 Basic Fighting Energy cards from your discard pile to your Benched Pokémon in any way you like.',
		rule: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Ruler\'s Roar', pokemon: 'Mega Rayquaza ex'}),
		name: 'Mega Rayquaza ex',
		note: 'Once during your turn, when you play this Pokémon from your hand onto your Bench, you may use this Ability. Look at the top 4 cards of your deck and attach a Basic Energy card you find there to this Pokémon. Shuffle the other cards and put them on the bottom of your deck.',
		rule: $author$project$CardKnowledge$AttachesFromDeck
	},
		{
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Ruler\'s Roar', pokemon: 'Mega Rayquaza ex'}),
		name: 'Mega Rayquaza ex (target)',
		note: 'It only works as the Pokémon is played, so the energy goes to the copy just played.',
		rule: $author$project$CardKnowledge$AttachesToNewestCopy
	},
		{
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Tuck Tail', pokemon: 'Meowth ex'}),
		name: 'Meowth ex',
		note: 'Put this Pokémon and all attached cards into your hand.',
		rule: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Metal Maker', pokemon: 'Metang'}),
		name: 'Metal Maker',
		note: 'Look at the top 4 cards of your deck and attach any number of Metal Energy to your Pokémon.',
		rule: $author$project$CardKnowledge$AttachesFromDeck
	},
		{
		appearsAs: $author$project$CardKnowledge$PlayedTrainer('N\'s PP Up'),
		name: 'N\'s PP Up',
		note: 'Attach a Basic Energy card from your discard pile to 1 of your Benched N\'s Pokémon.',
		rule: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		appearsAs: $author$project$CardKnowledge$PlayedTrainer('Penny'),
		name: 'Penny',
		note: 'Put 1 of your Basic Pokémon and all attached cards into your hand.',
		rule: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		appearsAs: $author$project$CardKnowledge$PlayedTrainer('Sacred Ash'),
		name: 'Sacred Ash',
		note: 'Shuffle up to 5 Pokémon from your discard pile into your deck.',
		rule: $author$project$CardKnowledge$ShufflesFromDiscard
	},
		{
		appearsAs: $author$project$CardKnowledge$PlayedTrainer('Scoop Up Cyclone'),
		name: 'Scoop Up Cyclone',
		note: 'Put 1 of your Pokémon and all attached cards into your hand.',
		rule: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Seek Inspiration', pokemon: 'Slowking'}),
		name: 'Slowking',
		note: 'Discard the top card of your deck, and if that card is a Pokémon that doesn\'t have a Rule Box, choose 1 of its attacks and use it as this attack.',
		rule: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Delightful Kiss', pokemon: 'Smoochum'}),
		name: 'Smoochum',
		note: 'Search your deck for up to 2 Basic Psychic Energy cards and attach them to 1 of your Benched Pokémon. Then, shuffle your deck.',
		rule: $author$project$CardKnowledge$AttachesFromDeck
	},
		{
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Delightful Kiss', pokemon: 'Smoochum'}),
		name: 'Smoochum (target)',
		note: 'Both Energy cards go to the same Benched Pokémon.',
		rule: $author$project$CardKnowledge$AttachesToOnePokemon
	},
		{
		appearsAs: $author$project$CardKnowledge$PlayedTrainer('Super Rod'),
		name: 'Super Rod',
		note: 'Put up to 3 in any combination of Pokémon and Basic Energy cards from your discard pile into your deck.',
		rule: $author$project$CardKnowledge$ShufflesFromDiscard
	},
		{
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Angelite', pokemon: 'Sylveon ex'}),
		name: 'Sylveon ex',
		note: 'Choose 2 of your opponent\'s Benched Pokémon. Shuffle those Pokémon and all attached cards into your opponent\'s deck. If 1 of your Pokémon used Angelite during your last turn, this attack can\'t be used.',
		rule: $author$project$CardKnowledge$ShufflesOpponentBench
	},
		{
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Charging Up', pokemon: 'Team Rocket\'s Spidops'}),
		name: 'Team Rocket\'s Spidops',
		note: 'Once during your turn, you may attach a Basic Energy card from your discard pile to this Pokémon.',
		rule: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		appearsAs: $author$project$CardKnowledge$UsedMoveByAny('Evolution'),
		name: 'Technical Machine: Evolution',
		note: 'The Pokémon this is attached to can use the attack Evolution: choose up to 2 of your Benched Pokémon and search your deck for a card that evolves from each, putting it onto it to evolve it.',
		rule: $author$project$CardKnowledge$EvolvesFromDeck
	},
		{
		appearsAs: $author$project$CardKnowledge$PlayedTrainer('Wally\'s Compassion'),
		name: 'Wally\'s Compassion',
		note: 'Heal all damage from 1 of your Mega Evolution Pokémon ex. If you healed any damage in this way, put all Energy attached to that Pokémon into your hand.',
		rule: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		appearsAs: $author$project$CardKnowledge$PlayedTrainer('Wondrous Patch'),
		name: 'Wondrous Patch',
		note: 'Attach a Basic Psychic Energy card from your discard pile to 1 of your Benched Psychic Pokémon.',
		rule: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		appearsAs: $author$project$CardKnowledge$PlayedTrainer('Xerosic\'s Machinations'),
		name: 'Xerosic\'s Machinations',
		note: 'Your opponent discards cards from their hand until they have 3 cards in their hand.',
		rule: $author$project$CardKnowledge$DiscardsFromOpponentHand
	}
	]);
var $author$project$CardKnowledge$matches = F2(
	function (appearance, action) {
		var _v0 = _Utils_Tuple2(appearance, action);
		_v0$4:
		while (true) {
			switch (_v0.a.$) {
				case 'PlayedTrainer':
					if (_v0.b.$ === 'PlayedTrainer') {
						var name = _v0.a.a;
						var card = _v0.b.a.card;
						return _Utils_eq(card.name, name);
					} else {
						break _v0$4;
					}
				case 'UsedMove':
					if (_v0.b.$ === 'UsedAttack') {
						var used = _v0.a.a;
						var attacker = _v0.b.a.attacker;
						var move = _v0.b.a.move;
						return _Utils_eq(attacker.card.name, used.pokemon) && _Utils_eq(move, used.move);
					} else {
						break _v0$4;
					}
				case 'UsedMoveByAny':
					if (_v0.b.$ === 'UsedAttack') {
						var name = _v0.a.a;
						var move = _v0.b.a.move;
						return _Utils_eq(move, name);
					} else {
						break _v0$4;
					}
				default:
					if (_v0.b.$ === 'CardActivated') {
						var name = _v0.a.a;
						var card = _v0.b.a.card;
						return _Utils_eq(card.name, name);
					} else {
						break _v0$4;
					}
			}
		}
		return false;
	});
var $author$project$CardKnowledge$rulesOf = function (group) {
	return A2(
		$elm$core$List$map,
		function ($) {
			return $.rule;
		},
		A2(
			$elm$core$List$filter,
			function (entry) {
				return A2($author$project$CardKnowledge$matches, entry.appearsAs, group.action);
			},
			$author$project$CardKnowledge$entries));
};
var $author$project$Enrich$has = F2(
	function (rule, group) {
		return A2(
			$elm$core$List$member,
			rule,
			$author$project$CardKnowledge$rulesOf(group));
	});
var $author$project$CardKnowledge$isPairedStadium = function (name) {
	return A2(
		$elm$core$List$member,
		name,
		_List_fromArray(
			['Legendary Pyroduct', 'Legendary Summit', 'Legendary Trench']));
};
var $author$project$Enrich$sameCard = F2(
	function (a, b) {
		return _Utils_eq(a.player, b.player) && _Utils_eq(a.card.id, b.card.id);
	});
var $author$project$Enrich$absorb = F2(
	function (prev, g) {
		var _v0 = _Utils_Tuple2(prev.action, g.action);
		_v0$5:
		while (true) {
			switch (_v0.a.$) {
				case 'UsedAttack':
					if (_v0.b.$ === 'TookDamage') {
						return A2($author$project$Enrich$has, $author$project$CardKnowledge$ExtraDamageToBench, prev) ? $elm$core$Maybe$Just(
							_Utils_update(
								prev,
								{
									details: _Utils_ap(
										prev.details,
										_List_fromArray(
											[
												{action: g.action, bullets: _List_Nil, raw: g.raw}
											]))
								})) : $elm$core$Maybe$Nothing;
					} else {
						break _v0$5;
					}
				case 'PlayedStadium':
					if (_v0.b.$ === 'PlayedStadium') {
						var a = _v0.a.a;
						var b = _v0.b.a;
						return ($author$project$CardKnowledge$isPairedStadium(a.card.name) && (_Utils_eq(a.card.name, b.card.name) && (_Utils_eq(a.player, b.player) && $elm$core$List$isEmpty(prev.details)))) ? $elm$core$Maybe$Just(
							_Utils_update(
								prev,
								{
									details: A2(
										$elm$core$List$cons,
										{action: g.action, bullets: _List_Nil, raw: g.raw},
										g.details)
								})) : $elm$core$Maybe$Nothing;
					} else {
						break _v0$5;
					}
				case 'TookPrize':
					if (_v0.b.$ === 'CardAddedToHand') {
						return $elm$core$Maybe$Just(
							_Utils_update(
								prev,
								{
									details: _Utils_ap(
										prev.details,
										_List_fromArray(
											[
												{action: g.action, bullets: _List_Nil, raw: g.raw}
											]))
								}));
					} else {
						break _v0$5;
					}
				case 'KnockedOut':
					switch (_v0.b.$) {
						case 'CardDiscardedFrom':
							var pokemon = _v0.a.a.pokemon;
							var info = _v0.b.a;
							return A2($author$project$Enrich$sameCard, pokemon, info.pokemon) ? $elm$core$Maybe$Just(
								_Utils_update(
									prev,
									{
										details: _Utils_ap(
											prev.details,
											_List_fromArray(
												[
													$author$project$Enrich$asDetailWithBullets(g)
												]))
									})) : $elm$core$Maybe$Nothing;
						case 'NCardsDiscardedFrom':
							var pokemon = _v0.a.a.pokemon;
							var info = _v0.b.a;
							return A2($author$project$Enrich$sameCard, pokemon, info.pokemon) ? $elm$core$Maybe$Just(
								_Utils_update(
									prev,
									{
										details: _Utils_ap(
											prev.details,
											_List_fromArray(
												[
													$author$project$Enrich$asDetailWithBullets(g)
												]))
									})) : $elm$core$Maybe$Nothing;
						default:
							break _v0$5;
					}
				default:
					break _v0$5;
			}
		}
		return $elm$core$Maybe$Nothing;
	});
var $author$project$Enrich$gatherLatePrizeCards = function (groups) {
	var asDetail = function (g) {
		return {action: g.action, bullets: _List_Nil, raw: g.raw};
	};
	var addedCount = function (g) {
		return $elm$core$List$length(
			A2(
				$elm$core$List$filter,
				function (d) {
					var _v12 = d.action;
					if (_v12.$ === 'CardAddedToHand') {
						return true;
					} else {
						return false;
					}
				},
				g.details));
	};
	var _v0 = A3(
		$elm$core$List$foldl,
		F2(
			function (_v1, _v2) {
				var i = _v1.a;
				var g = _v1.b;
				var open = _v2.a;
				var assigned = _v2.b;
				var _v3 = g.action;
				switch (_v3.$) {
					case 'TookPrize':
						var player = _v3.a.player;
						var count = _v3.a.count;
						return _Utils_Tuple2(
							((count - addedCount(g)) > 0) ? _Utils_ap(
								open,
								_List_fromArray(
									[
										_Utils_Tuple3(
										i,
										player,
										count - addedCount(g))
									])) : open,
							assigned);
					case 'CardAddedToHand':
						var player = _v3.a.player;
						if ($elm$core$List$isEmpty(g.details)) {
							var _v4 = A2(
								$elm$core$List$filter,
								function (_v5) {
									var p = _v5.b;
									var n = _v5.c;
									return _Utils_eq(p, player) && (n > 0);
								},
								open);
							if (_v4.b) {
								var _v6 = _v4.a;
								var target = _v6.a;
								return _Utils_Tuple2(
									A2(
										$elm$core$List$map,
										function (_v7) {
											var j = _v7.a;
											var p = _v7.b;
											var n = _v7.c;
											return _Utils_eq(j, target) ? _Utils_Tuple3(j, p, n - 1) : _Utils_Tuple3(j, p, n);
										},
										open),
									_Utils_ap(
										assigned,
										_List_fromArray(
											[
												_Utils_Tuple2(i, target)
											])));
							} else {
								return _Utils_Tuple2(open, assigned);
							}
						} else {
							return _Utils_Tuple2(open, assigned);
						}
					default:
						return _Utils_Tuple2(open, assigned);
				}
			}),
		_Utils_Tuple2(_List_Nil, _List_Nil),
		A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, groups));
	var moved = _v0.b;
	var lateLinesFor = function (target) {
		return A2(
			$elm$core$List$filterMap,
			function (_v11) {
				var i = _v11.a;
				return A2(
					$elm$core$Maybe$map,
					asDetail,
					$elm$core$List$head(
						A2($elm$core$List$drop, i, groups)));
			},
			A2(
				$elm$core$List$filter,
				function (_v10) {
					var t = _v10.b;
					return _Utils_eq(t, target);
				},
				moved));
	};
	var movedIndexes = A2($elm$core$List$map, $elm$core$Tuple$first, moved);
	return A2(
		$elm$core$List$map,
		function (_v9) {
			var i = _v9.a;
			var g = _v9.b;
			return _Utils_update(
				g,
				{
					details: _Utils_ap(
						g.details,
						lateLinesFor(i))
				});
		},
		A2(
			$elm$core$List$filter,
			function (_v8) {
				var i = _v8.a;
				return !A2($elm$core$List$member, i, movedIndexes);
			},
			A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, groups)));
};
var $author$project$Action$UnknownAction = function (a) {
	return {$: 'UnknownAction', a: a};
};
var $author$project$Action$orTry = F2(
	function (second, first) {
		if (first.$ === 'Just') {
			return first;
		} else {
			return second;
		}
	});
var $author$project$Action$ActiveSpot = {$: 'ActiveSpot'};
var $author$project$Action$Attached = function (a) {
	return {$: 'Attached', a: a};
};
var $author$project$Action$isConnector = function (word) {
	return (word === 'of') || (word === 'at');
};
var $elm$core$String$foldr = _String_foldr;
var $elm$core$String$toList = function (string) {
	return A3($elm$core$String$foldr, $elm$core$List$cons, _List_Nil, string);
};
var $author$project$Action$hasCamelCase = function (word) {
	return A3(
		$elm$core$List$foldl,
		F2(
			function (c, _v0) {
				var prevLower = _v0.a;
				var found = _v0.b;
				return _Utils_Tuple2(
					$elm$core$Char$isLower(c),
					found || ($elm$core$Char$isUpper(c) && prevLower));
			}),
		_Utils_Tuple2(false, false),
		$elm$core$String$toList(word)).b;
};
var $author$project$Action$isNameToken = function (word) {
	return (word === 'ex') || function () {
		var _v0 = $elm$core$String$uncons(word);
		if (_v0.$ === 'Nothing') {
			return false;
		} else {
			var _v1 = _v0.a;
			var c = _v1.a;
			return $elm$core$Char$isUpper(c) && (!$author$project$Action$hasCamelCase(word));
		}
	}();
};
var $author$project$Action$isVersionToken = function (word) {
	var _v0 = A2($elm$core$String$split, '.', word);
	if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
		var major = _v0.a;
		var _v1 = _v0.b;
		var minor = _v1.a;
		return (!$elm$core$String$isEmpty(major)) && ((!$elm$core$String$isEmpty(minor)) && (A2($elm$core$String$all, $elm$core$Char$isDigit, major) && A2($elm$core$String$all, $elm$core$Char$isDigit, minor)));
	} else {
		return false;
	}
};
var $author$project$Action$stripPunct = function (w) {
	return (A2($elm$core$String$endsWith, ',', w) || A2($elm$core$String$endsWith, '.', w)) ? A2($elm$core$String$dropRight, 1, w) : w;
};
var $author$project$Action$collectNameWords = function (words) {
	if (!words.b) {
		return _List_Nil;
	} else {
		var word = words.a;
		var rest = words.b;
		var stripped = $author$project$Action$stripPunct(word);
		if (stripped === 'ex') {
			return _List_fromArray(
				['ex']);
		} else {
			if ($author$project$Action$isNameToken(stripped)) {
				return A2(
					$elm$core$List$cons,
					stripped,
					$author$project$Action$collectNameWords(rest));
			} else {
				if ($author$project$Action$isVersionToken(stripped)) {
					return A2(
						$elm$core$List$cons,
						stripped,
						$author$project$Action$collectNameWords(rest));
				} else {
					if ($author$project$Action$isConnector(word)) {
						if (rest.b) {
							var nextWord = rest.a;
							return $author$project$Action$isNameToken(
								$author$project$Action$stripPunct(nextWord)) ? A2(
								$elm$core$List$cons,
								word,
								$author$project$Action$collectNameWords(rest)) : _List_Nil;
						} else {
							return _List_Nil;
						}
					} else {
						return _List_Nil;
					}
				}
			}
		}
	}
};
var $author$project$Action$extractFirstName = function (content) {
	return A2(
		$elm$core$String$join,
		' ',
		$author$project$Action$collectNameWords(
			$elm$core$String$words(content)));
};
var $author$project$Action$isCardId = function (s) {
	return (!$elm$core$String$isEmpty(s)) && (A2($elm$core$String$contains, '_', s) && A2(
		$elm$core$String$all,
		function (c) {
			return $elm$core$Char$isAlpha(c) || ($elm$core$Char$isDigit(c) || (_Utils_eq(
				c,
				_Utils_chr('_')) || _Utils_eq(
				c,
				_Utils_chr('-'))));
		},
		s));
};
var $author$project$Action$parseCardRef = function (str) {
	var trimmed = $elm$core$String$trim(str);
	if (A2($elm$core$String$startsWith, '(', trimmed)) {
		var _v0 = A2($elm$core$String$split, ')', trimmed);
		if (_v0.b) {
			var id = _v0.a;
			var rest = _v0.b;
			var remainder = A2($elm$core$String$join, ')', rest);
			var rawId = A2($elm$core$String$dropLeft, 1, id);
			var name = $author$project$Action$extractFirstName(
				$elm$core$String$trimLeft(remainder));
			return $author$project$Action$isCardId(rawId) ? $elm$core$Maybe$Just(
				{id: rawId, name: name}) : $elm$core$Maybe$Nothing;
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		var name = $author$project$Action$extractFirstName(trimmed);
		return $elm$core$String$isEmpty(name) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
			{id: name, name: name});
	}
};
var $author$project$Action$tryAttached = function (raw) {
	if (A2($elm$core$String$contains, ' attached ', raw)) {
		var position = A2($elm$core$String$contains, ' on the Bench.', raw) ? $elm$core$Maybe$Just($author$project$Action$BenchSpot) : (A2($elm$core$String$contains, ' in the Active Spot.', raw) ? $elm$core$Maybe$Just($author$project$Action$ActiveSpot) : $elm$core$Maybe$Nothing);
		if (position.$ === 'Nothing') {
			return $elm$core$Maybe$Nothing;
		} else {
			var pos = position.a;
			var _v1 = A2($elm$core$String$split, ' attached ', raw);
			if ((_v1.b && _v1.b.b) && (!_v1.b.b.b)) {
				var player = _v1.a;
				var _v2 = _v1.b;
				var rest = _v2.a;
				var _v3 = A2($elm$core$String$split, ' to ', rest);
				if ((_v3.b && _v3.b.b) && (!_v3.b.b.b)) {
					var itemPart = _v3.a;
					var _v4 = _v3.b;
					var pokemonPart = _v4.a;
					var pokemonCard = $author$project$Action$parseCardRef(pokemonPart);
					var item = $author$project$Action$parseCardRef(itemPart);
					var _v5 = _Utils_Tuple2(item, pokemonCard);
					if ((_v5.a.$ === 'Just') && (_v5.b.$ === 'Just')) {
						var itemCard = _v5.a.a;
						var pCard = _v5.b.a;
						var pokemon = {card: pCard, instance: $elm$core$Maybe$Nothing, player: player};
						return $elm$core$Maybe$Just(
							$author$project$Action$Attached(
								{item: itemCard, player: player, position: pos, target: pokemon}));
					} else {
						return $elm$core$Maybe$Nothing;
					}
				} else {
					return $elm$core$Maybe$Nothing;
				}
			} else {
				return $elm$core$Maybe$Nothing;
			}
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$CardActivated = function (a) {
	return {$: 'CardActivated', a: a};
};
var $author$project$Action$tryCardActivated = function (raw) {
	return A2($elm$core$String$endsWith, ' was activated.', raw) ? A2(
		$elm$core$Maybe$map,
		function (card) {
			return $author$project$Action$CardActivated(
				{card: card});
		},
		$author$project$Action$parseCardRef(raw)) : $elm$core$Maybe$Nothing;
};
var $author$project$Action$CardAddedToHand = function (a) {
	return {$: 'CardAddedToHand', a: a};
};
var $author$project$Action$tryCardAddedToHandHidden = function (raw) {
	if (A2($elm$core$String$startsWith, 'A card was added to ', raw) && A2($elm$core$String$endsWith, '\'s hand.', raw)) {
		var player = A2(
			$elm$core$String$dropRight,
			8,
			A2($elm$core$String$dropLeft, 20, raw));
		return $elm$core$String$isEmpty(player) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
			$author$project$Action$CardAddedToHand(
				{card: $elm$core$Maybe$Nothing, player: player}));
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$tryCardAddedToHandNamed = function (raw) {
	if (A2($elm$core$String$contains, ' was added to ', raw) && (A2($elm$core$String$endsWith, '\'s hand.', raw) && (!A2($elm$core$String$startsWith, 'A card was added to ', raw)))) {
		var _v0 = A2($elm$core$String$split, ' was added to ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var cardPart = _v0.a;
			var _v1 = _v0.b;
			var playerHand = _v1.a;
			var _v2 = $author$project$Action$parseCardRef(cardPart);
			if (_v2.$ === 'Just') {
				var card = _v2.a;
				var player = A2($elm$core$String$dropRight, 8, playerHand);
				return $elm$core$Maybe$Just(
					$author$project$Action$CardAddedToHand(
						{
							card: $elm$core$Maybe$Just(card),
							player: player
						}));
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$CardDiscardedFrom = function (a) {
	return {$: 'CardDiscardedFrom', a: a};
};
var $author$project$Action$parsePokemonRef = function (str) {
	var trimmed = $elm$core$String$trim(str);
	var _v0 = A2($elm$core$String$split, '\'s (', trimmed);
	if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
		var player = _v0.a;
		var _v1 = _v0.b;
		var rest = _v1.a;
		var _v2 = A2($elm$core$String$split, ')', rest);
		if (_v2.b) {
			var id = _v2.a;
			var nameParts = _v2.b;
			var rawId = id;
			var name = $author$project$Action$extractFirstName(
				$elm$core$String$trimLeft(
					A2($elm$core$String$join, ')', nameParts)));
			return $author$project$Action$isCardId(rawId) ? $elm$core$Maybe$Just(
				{
					card: {id: rawId, name: name},
					instance: $elm$core$Maybe$Nothing,
					player: player
				}) : $elm$core$Maybe$Nothing;
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		var _v3 = A2($elm$core$String$split, '\'s ', trimmed);
		if ((_v3.b && _v3.b.b) && (!_v3.b.b.b)) {
			var player = _v3.a;
			var _v4 = _v3.b;
			var rest = _v4.a;
			var name = $author$project$Action$extractFirstName(rest);
			return $elm$core$String$isEmpty(name) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
				{
					card: {id: name, name: name},
					instance: $elm$core$Maybe$Nothing,
					player: player
				});
		} else {
			return $elm$core$Maybe$Nothing;
		}
	}
};
var $author$project$Action$tryCardDiscardedFrom = function (raw) {
	if (A2($elm$core$String$contains, ' was discarded from ', raw)) {
		var _v0 = A2($elm$core$String$split, ' was discarded from ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var cardPart = _v0.a;
			var _v1 = _v0.b;
			var pokemonFull = _v1.a;
			var _v2 = _Utils_Tuple2(
				$author$project$Action$parseCardRef(cardPart),
				$author$project$Action$parsePokemonRef(pokemonFull));
			if ((_v2.a.$ === 'Just') && (_v2.b.$ === 'Just')) {
				var card = _v2.a.a;
				var pokemon = _v2.b.a;
				return $elm$core$Maybe$Just(
					$author$project$Action$CardDiscardedFrom(
						{card: card, pokemon: pokemon}));
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$CardList = function (a) {
	return {$: 'CardList', a: a};
};
var $author$project$Action$tryCardList = function (raw) {
	var parts = A2($elm$core$String$startsWith, '(', raw) ? A2(
		$elm$core$List$indexedMap,
		F2(
			function (i, s) {
				return (!i) ? s : ('(' + s);
			}),
		A2($elm$core$String$split, ', (', raw)) : A2($elm$core$String$split, ', ', raw);
	var cards = A2($elm$core$List$filterMap, $author$project$Action$parseCardRef, parts);
	return (($elm$core$List$length(cards) >= 2) && _Utils_eq(
		$elm$core$List$length(cards),
		$elm$core$List$length(parts))) ? $elm$core$Maybe$Just(
		$author$project$Action$CardList(cards)) : $elm$core$Maybe$Nothing;
};
var $author$project$Action$ChoseOption = function (a) {
	return {$: 'ChoseOption', a: a};
};
var $author$project$Action$tryChoseOption = function (raw) {
	if (A2($elm$core$String$contains, ' chose ', raw) && (!A2($elm$core$String$contains, ' for the opening coin flip', raw))) {
		var _v0 = A2($elm$core$String$split, ' chose ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var option = _v1.a;
			return $elm$core$Maybe$Just(
				$author$project$Action$ChoseOption(
					{
						option: $elm$core$String$trimRight(option),
						player: player
					}));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$CoinFlipChoice = function (a) {
	return {$: 'CoinFlipChoice', a: a};
};
var $author$project$Action$tryCoinFlipChoice = function (raw) {
	if (A2($elm$core$String$endsWith, ' for the opening coin flip.', raw)) {
		var _v0 = A2($elm$core$String$split, ' chose ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var choicePart = _v1.a;
			var choice = A2(
				$elm$core$Maybe$withDefault,
				'',
				$elm$core$List$head(
					A2($elm$core$String$split, ' for', choicePart)));
			return $elm$core$Maybe$Just(
				$author$project$Action$CoinFlipChoice(
					{choice: choice, player: player}));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$CoinFlipResult = function (a) {
	return {$: 'CoinFlipResult', a: a};
};
var $author$project$Action$tryCoinFlipResult = function (raw) {
	if (A2($elm$core$String$contains, ' flipped ', raw)) {
		var _v0 = A2($elm$core$String$split, ' flipped ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			if (A2($elm$core$String$startsWith, 'a coin and it landed on ', rest)) {
				var outcome = $elm$core$String$trim(
					A3(
						$elm$core$String$replace,
						'.',
						'',
						A3($elm$core$String$replace, 'a coin and it landed on ', '', rest)));
				return $elm$core$Maybe$Just(
					$author$project$Action$CoinFlipResult(
						{
							flipped: 1,
							heads: (outcome === 'heads') ? 1 : 0,
							player: player
						}));
			} else {
				var _v2 = A2($elm$core$String$split, ' coins, and ', rest);
				if ((_v2.b && _v2.b.b) && (!_v2.b.b.b)) {
					var flippedStr = _v2.a;
					var _v3 = _v2.b;
					var headsStr = _v3.a;
					var _v4 = _Utils_Tuple2(
						$elm$core$String$toInt(
							$elm$core$String$trim(flippedStr)),
						A2(
							$elm$core$Maybe$andThen,
							$elm$core$String$toInt,
							$elm$core$List$head(
								A2($elm$core$String$split, ' landed', headsStr))));
					if ((_v4.a.$ === 'Just') && (_v4.b.$ === 'Just')) {
						var flipped = _v4.a.a;
						var heads = _v4.b.a;
						return $elm$core$Maybe$Just(
							$author$project$Action$CoinFlipResult(
								{flipped: flipped, heads: heads, player: player}));
					} else {
						return $elm$core$Maybe$Nothing;
					}
				} else {
					return $elm$core$Maybe$Nothing;
				}
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$CoinTossWon = function (a) {
	return {$: 'CoinTossWon', a: a};
};
var $author$project$Action$tryCoinTossWon = function (raw) {
	if (A2($elm$core$String$endsWith, ' won the coin toss.', raw)) {
		var player = A2($elm$core$String$dropRight, 19, raw);
		return $elm$core$String$isEmpty(player) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
			$author$project$Action$CoinTossWon(
				{player: player}));
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$ConditionApplied = function (a) {
	return {$: 'ConditionApplied', a: a};
};
var $author$project$Action$tryConditionApplied = function (raw) {
	if (A2($elm$core$String$contains, ' is now ', raw) && (!A2($elm$core$String$contains, ' is now in the Active Spot.', raw))) {
		var _v0 = A2($elm$core$String$split, ' is now ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var pokemonPart = _v0.a;
			var _v1 = _v0.b;
			var conditionDot = _v1.a;
			var _v2 = $author$project$Action$parsePokemonRef(pokemonPart);
			if (_v2.$ === 'Just') {
				var pokemon = _v2.a;
				var condition = A3(
					$elm$core$String$replace,
					'.',
					'',
					$elm$core$String$trimRight(conditionDot));
				return $elm$core$Maybe$Just(
					$author$project$Action$ConditionApplied(
						{condition: condition, pokemon: pokemon}));
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$ConditionRemoved = function (a) {
	return {$: 'ConditionRemoved', a: a};
};
var $author$project$Action$tryConditionRemoved = function (raw) {
	if (A2($elm$core$String$contains, ' is no longer ', raw)) {
		var _v0 = A2($elm$core$String$split, ' is no longer ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var pokemonPart = _v0.a;
			var _v1 = _v0.b;
			var conditionDot = _v1.a;
			var _v2 = $author$project$Action$parsePokemonRef(pokemonPart);
			if (_v2.$ === 'Just') {
				var pokemon = _v2.a;
				var condition = A3(
					$elm$core$String$replace,
					'.',
					'',
					$elm$core$String$trimRight(conditionDot));
				return $elm$core$Maybe$Just(
					$author$project$Action$ConditionRemoved(
						{condition: condition, pokemon: pokemon}));
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$DamagePrevented = function (a) {
	return {$: 'DamagePrevented', a: a};
};
var $author$project$Action$tryDamagePrevented = function (raw) {
	if (A2($elm$core$String$startsWith, 'Damage to ', raw) && A2($elm$core$String$endsWith, ' was prevented.', raw)) {
		var inner = A2(
			$elm$core$String$dropRight,
			15,
			A2($elm$core$String$dropLeft, 10, raw));
		return A2(
			$elm$core$Maybe$map,
			function (card) {
				return $author$project$Action$DamagePrevented(
					{pokemon: card});
			},
			$author$project$Action$parseCardRef(inner));
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$Devolved = function (a) {
	return {$: 'Devolved', a: a};
};
var $author$project$Action$tryDevolved = function (raw) {
	if (A2($elm$core$String$contains, ' devolved ', raw)) {
		var position = A2($elm$core$String$contains, ' in the Active Spot.', raw) ? $author$project$Action$ActiveSpot : $author$project$Action$BenchSpot;
		var _v0 = A2($elm$core$String$split, ' devolved ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			var _v2 = A2($elm$core$String$split, '\'s (', rest);
			if ((_v2.b && _v2.b.b) && (!_v2.b.b.b)) {
				var owner = _v2.a;
				var _v3 = _v2.b;
				var afterOwner = _v3.a;
				var _v4 = A2($elm$core$String$split, ' to ', '(' + afterOwner);
				if ((_v4.b && _v4.b.b) && (!_v4.b.b.b)) {
					var fromPart = _v4.a;
					var _v5 = _v4.b;
					var toPart = _v5.a;
					var _v6 = _Utils_Tuple2(
						$author$project$Action$parseCardRef(fromPart),
						$author$project$Action$parseCardRef(toPart));
					if ((_v6.a.$ === 'Just') && (_v6.b.$ === 'Just')) {
						var from = _v6.a.a;
						var to = _v6.b.a;
						return $elm$core$Maybe$Just(
							$author$project$Action$Devolved(
								{from: from, instance: $elm$core$Maybe$Nothing, owner: owner, player: player, position: position, to: to}));
					} else {
						return $elm$core$Maybe$Nothing;
					}
				} else {
					return $elm$core$Maybe$Nothing;
				}
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$Discarded = function (a) {
	return {$: 'Discarded', a: a};
};
var $author$project$Action$tryDiscarded = function (raw) {
	if (A2($elm$core$String$contains, ' discarded ', raw) && (A2($elm$core$String$endsWith, ' cards.', raw) && (!A2($elm$core$String$contains, '(', raw)))) {
		var _v0 = A2($elm$core$String$split, ' discarded ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			var countStr = $elm$core$String$trim(
				A3($elm$core$String$replace, ' cards.', '', rest));
			var _v2 = $elm$core$String$toInt(countStr);
			if (_v2.$ === 'Just') {
				var n = _v2.a;
				return $elm$core$Maybe$Just(
					$author$project$Action$Discarded(
						{count: n, player: player}));
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$DiscardedCard = function (a) {
	return {$: 'DiscardedCard', a: a};
};
var $author$project$Action$tryDiscardedCard = function (raw) {
	if (A2($elm$core$String$contains, ' discarded ', raw)) {
		var _v0 = A2($elm$core$String$split, ' discarded ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			return A2(
				$elm$core$Maybe$map,
				function (card) {
					return $author$project$Action$DiscardedCard(
						{card: card, player: player});
				},
				$author$project$Action$parseCardRef(rest));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$Drew = function (a) {
	return {$: 'Drew', a: a};
};
var $author$project$Action$tryDrew = function (raw) {
	if (A2($elm$core$String$contains, ' drew a card.', raw)) {
		var _v0 = A2($elm$core$String$split, ' drew a card.', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			return $elm$core$Maybe$Just(
				$author$project$Action$Drew(
					{card: $elm$core$Maybe$Nothing, player: player}));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		if (A2($elm$core$String$contains, ' drew (', raw) && (!A2($elm$core$String$contains, ' and played it to ', raw))) {
			var _v2 = A2($elm$core$String$split, ' drew ', raw);
			if ((_v2.b && _v2.b.b) && (!_v2.b.b.b)) {
				var player = _v2.a;
				var _v3 = _v2.b;
				var rest = _v3.a;
				return A2(
					$elm$core$Maybe$map,
					function (card) {
						return $author$project$Action$Drew(
							{
								card: $elm$core$Maybe$Just(card),
								player: player
							});
					},
					$author$project$Action$parseCardRef(rest));
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			if (A2($elm$core$String$contains, ' drew ', raw) && ((!A2($elm$core$String$contains, ' drew a card.', raw)) && ((!A2($elm$core$String$contains, ' and played it to ', raw)) && (!A2($elm$core$String$contains, ' drew (', raw))))) {
				var _v4 = A2($elm$core$String$split, ' drew ', raw);
				if ((_v4.b && _v4.b.b) && (!_v4.b.b.b)) {
					var player = _v4.a;
					var _v5 = _v4.b;
					var rest = _v5.a;
					var _v6 = $author$project$Action$parseCardRef(rest);
					if (_v6.$ === 'Just') {
						var card = _v6.a;
						return $elm$core$Maybe$Just(
							$author$project$Action$Drew(
								{
									card: $elm$core$Maybe$Just(card),
									player: player
								}));
					} else {
						return $elm$core$Maybe$Nothing;
					}
				} else {
					return $elm$core$Maybe$Nothing;
				}
			} else {
				return $elm$core$Maybe$Nothing;
			}
		}
	}
};
var $author$project$Action$DrewAndPlayed = function (a) {
	return {$: 'DrewAndPlayed', a: a};
};
var $author$project$Action$tryDrewAndPlayed = function (raw) {
	var toBench = A2($elm$core$String$endsWith, ' to the Bench.', raw);
	var toActive = A2($elm$core$String$endsWith, ' to the Active Spot.', raw);
	if ((toBench || toActive) && (A2($elm$core$String$contains, ' drew ', raw) && A2($elm$core$String$contains, ' and played ', raw))) {
		var _v0 = A2($elm$core$String$split, ' drew ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			var countStr = $elm$core$String$trim(
				A2(
					$elm$core$Maybe$withDefault,
					'',
					$elm$core$List$head(
						A2($elm$core$String$split, ' card', rest))));
			return A2(
				$elm$core$Maybe$map,
				function (n) {
					return $author$project$Action$DrewAndPlayed(
						{
							count: n,
							player: player,
							position: toBench ? $author$project$Action$BenchSpot : $author$project$Action$ActiveSpot
						});
				},
				$elm$core$String$toInt(countStr));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$DrewCard = function (a) {
	return {$: 'DrewCard', a: a};
};
var $author$project$Action$tryDrewCard = function (raw) {
	if (A2($elm$core$String$contains, ' drew ', raw) && A2($elm$core$String$contains, ' and played it to ', raw)) {
		var _v0 = A2($elm$core$String$split, ' drew ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			var andPlayed = A2($elm$core$String$contains, ' and played it to the Active Spot.', rest) ? $elm$core$Maybe$Just($author$project$Action$ActiveSpot) : (A2($elm$core$String$contains, ' and played it to the Bench.', rest) ? $elm$core$Maybe$Just($author$project$Action$BenchSpot) : $elm$core$Maybe$Nothing);
			var _v2 = $author$project$Action$parseCardRef(rest);
			if (_v2.$ === 'Just') {
				var card = _v2.a;
				return $elm$core$Maybe$Just(
					$author$project$Action$DrewCard(
						{andPlayed: andPlayed, card: card, player: player}));
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$DrewCount = function (a) {
	return {$: 'DrewCount', a: a};
};
var $author$project$Action$tryDrewCount = function (raw) {
	if (A2($elm$core$String$contains, ' drew ', raw) && A2($elm$core$String$endsWith, ' cards.', raw)) {
		var _v0 = A2($elm$core$String$split, ' drew ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			var countStr = $elm$core$String$trim(
				A3($elm$core$String$replace, ' cards.', '', rest));
			var _v2 = $elm$core$String$toInt(countStr);
			if (_v2.$ === 'Just') {
				var n = _v2.a;
				return $elm$core$Maybe$Just(
					$author$project$Action$DrewCount(
						{count: n, player: player}));
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$EffectBlocked = function (a) {
	return {$: 'EffectBlocked', a: a};
};
var $author$project$Action$tryEffectBlocked = function (raw) {
	if (A2($elm$core$String$startsWith, 'Effects of ', raw) && A2($elm$core$String$contains, ' did not affect ', raw)) {
		var _v0 = A2($elm$core$String$split, ' did not affect ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var movePart = _v0.a;
			var _v1 = _v0.b;
			var pokemonPart = _v1.a;
			var move = A2($elm$core$String$dropLeft, 11, movePart);
			return A2(
				$elm$core$Maybe$map,
				function (card) {
					return $author$project$Action$EffectBlocked(
						{move: move, pokemon: card});
				},
				$author$project$Action$parseCardRef(pokemonPart));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$Evolved = function (a) {
	return {$: 'Evolved', a: a};
};
var $author$project$Action$tryEvolved = function (raw) {
	if (A2($elm$core$String$contains, ' evolved ', raw)) {
		var position = A2($elm$core$String$contains, ' on the Bench.', raw) ? $elm$core$Maybe$Just($author$project$Action$BenchSpot) : (A2($elm$core$String$contains, ' in the Active Spot.', raw) ? $elm$core$Maybe$Just($author$project$Action$ActiveSpot) : $elm$core$Maybe$Nothing);
		if (position.$ === 'Nothing') {
			return $elm$core$Maybe$Nothing;
		} else {
			var pos = position.a;
			var _v1 = A2($elm$core$String$split, ' evolved ', raw);
			if ((_v1.b && _v1.b.b) && (!_v1.b.b.b)) {
				var player = _v1.a;
				var _v2 = _v1.b;
				var rest = _v2.a;
				var _v3 = A2($elm$core$String$split, ' to ', rest);
				if ((_v3.b && _v3.b.b) && (!_v3.b.b.b)) {
					var fromPart = _v3.a;
					var _v4 = _v3.b;
					var toPart = _v4.a;
					var toCard = $author$project$Action$parseCardRef(toPart);
					var fromCard = $author$project$Action$parseCardRef(fromPart);
					var _v5 = _Utils_Tuple2(fromCard, toCard);
					if ((_v5.a.$ === 'Just') && (_v5.b.$ === 'Just')) {
						var from = _v5.a.a;
						var to = _v5.b.a;
						return $elm$core$Maybe$Just(
							$author$project$Action$Evolved(
								{from: from, instance: $elm$core$Maybe$Nothing, player: player, position: pos, to: to}));
					} else {
						return $elm$core$Maybe$Nothing;
					}
				} else {
					return $elm$core$Maybe$Nothing;
				}
			} else {
				return $elm$core$Maybe$Nothing;
			}
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$GoDecision = function (a) {
	return {$: 'GoDecision', a: a};
};
var $author$project$Action$tryGoDecision = function (raw) {
	if (A2($elm$core$String$contains, ' decided to go ', raw)) {
		var _v0 = A2($elm$core$String$split, ' decided to go ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var choice = _v1.a;
			var first = A2($elm$core$String$startsWith, 'first', choice);
			return $elm$core$Maybe$Just(
				$author$project$Action$GoDecision(
					{first: first, player: player}));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$HealedDamage = function (a) {
	return {$: 'HealedDamage', a: a};
};
var $author$project$Action$tryHealedDamage = function (raw) {
	if (A2($elm$core$String$endsWith, ' damage.', raw) && A2($elm$core$String$contains, ' healed ', raw)) {
		var _v0 = A2($elm$core$String$split, ' healed ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var pokemonPart = _v0.a;
			var _v1 = _v0.b;
			var amountStr = _v1.a;
			var _v2 = $author$project$Action$parsePokemonRef(pokemonPart);
			if (_v2.$ === 'Just') {
				var pokemon = _v2.a;
				return A2(
					$elm$core$Maybe$map,
					function (n) {
						return $author$project$Action$HealedDamage(
							{amount: n, pokemon: pokemon});
					},
					$elm$core$String$toInt(
						$elm$core$String$trim(
							A3($elm$core$String$replace, ' damage.', '', amountStr))));
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$KnockedOut = function (a) {
	return {$: 'KnockedOut', a: a};
};
var $author$project$Action$tryKnockedOut = function (raw) {
	if (A2($elm$core$String$endsWith, ' was Knocked Out!', raw)) {
		var _v0 = $author$project$Action$parsePokemonRef(
			A2($elm$core$String$dropRight, 17, raw));
		if (_v0.$ === 'Just') {
			var pokemon = _v0.a;
			return $elm$core$Maybe$Just(
				$author$project$Action$KnockedOut(
					{pokemon: pokemon}));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$tryMovedCardToDiscard = function (raw) {
	if (A2($elm$core$String$contains, ' moved ', raw) && A2($elm$core$String$endsWith, ' to the discard pile.', raw)) {
		var _v0 = A2($elm$core$String$split, ' moved ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var _v1 = _v0.b;
			var rest = _v1.a;
			var _v2 = A2($elm$core$String$split, '\'s ', rest);
			if ((_v2.b && _v2.b.b) && (!_v2.b.b.b)) {
				var ownerName = _v2.a;
				var _v3 = _v2.b;
				var afterApos = _v3.a;
				return A2(
					$elm$core$Maybe$map,
					function (card) {
						return $author$project$Action$DiscardedCard(
							{card: card, player: ownerName});
					},
					$author$project$Action$parseCardRef(
						A2(
							$elm$core$String$dropRight,
							$elm$core$String$length(' to the discard pile.'),
							afterApos)));
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$MovedDamageCounters = function (a) {
	return {$: 'MovedDamageCounters', a: a};
};
var $author$project$Action$tryMovedDamageCounters = function (raw) {
	if (A2($elm$core$String$contains, ' moved ', raw) && (A2($elm$core$String$contains, 'damage counters', raw) && A2($elm$core$String$contains, ' from ', raw))) {
		var _v0 = A2($elm$core$String$split, ' moved ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var mover = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			var count = A2(
				$elm$core$Maybe$andThen,
				$elm$core$String$toInt,
				$elm$core$List$head(
					A2($elm$core$String$split, ' damage counter', rest)));
			if (count.$ === 'Just') {
				var n = count.a;
				var _v3 = A2($elm$core$String$split, ' from ', rest);
				if ((_v3.b && _v3.b.b) && (!_v3.b.b.b)) {
					var _v4 = _v3.b;
					var fromToStr = _v4.a;
					var _v5 = A2($elm$core$String$split, ' to ', fromToStr);
					if ((_v5.b && _v5.b.b) && (!_v5.b.b.b)) {
						var fromFull = _v5.a;
						var _v6 = _v5.b;
						var toFull = _v6.a;
						var _v7 = _Utils_Tuple2(
							$author$project$Action$parsePokemonRef(fromFull),
							$author$project$Action$parsePokemonRef(
								A3(
									$elm$core$String$replace,
									'.',
									'',
									$elm$core$String$trimRight(toFull))));
						if ((_v7.a.$ === 'Just') && (_v7.b.$ === 'Just')) {
							var fromRef = _v7.a.a;
							var toRef = _v7.b.a;
							return $elm$core$Maybe$Just(
								$author$project$Action$MovedDamageCounters(
									{count: n, from: fromRef, player: mover, to: toRef}));
						} else {
							return $elm$core$Maybe$Nothing;
						}
					} else {
						return $elm$core$Maybe$Nothing;
					}
				} else {
					return $elm$core$Maybe$Nothing;
				}
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$MovedToActive = function (a) {
	return {$: 'MovedToActive', a: a};
};
var $author$project$Action$tryMovedToActive = function (raw) {
	return A2($elm$core$String$endsWith, ' is now in the Active Spot.', raw) ? A2(
		$elm$core$Maybe$map,
		function (pokemon) {
			return $author$project$Action$MovedToActive(
				{pokemon: pokemon});
		},
		$author$project$Action$parsePokemonRef(
			A2($elm$core$String$dropRight, 27, raw))) : $elm$core$Maybe$Nothing;
};
var $author$project$Action$PutOnBottom = function (a) {
	return {$: 'PutOnBottom', a: a};
};
var $author$project$Action$tryMovedToDeck = function (raw) {
	if (A2($elm$core$String$contains, ' moved ', raw) && A2($elm$core$String$endsWith, ' to their deck.', raw)) {
		var _v0 = A2($elm$core$String$split, ' moved ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var mover = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			var _v2 = A2($elm$core$String$split, '\'s ', rest);
			if ((_v2.b && _v2.b.b) && (!_v2.b.b.b)) {
				var _v3 = _v2.b;
				var afterApos = _v3.a;
				var countStr = $elm$core$String$trim(
					A2(
						$elm$core$Maybe$withDefault,
						'',
						$elm$core$List$head(
							A2($elm$core$String$split, ' card', afterApos))));
				var _v4 = $elm$core$String$toInt(countStr);
				if (_v4.$ === 'Just') {
					var n = _v4.a;
					return $elm$core$Maybe$Just(
						$author$project$Action$PutOnBottom(
							{
								card: $elm$core$Maybe$Nothing,
								count: $elm$core$Maybe$Just(n),
								player: mover
							}));
				} else {
					return $elm$core$Maybe$Nothing;
				}
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$MovedToDiscard = function (a) {
	return {$: 'MovedToDiscard', a: a};
};
var $author$project$Action$tryMovedToDiscard = function (raw) {
	if (A2($elm$core$String$contains, ' moved ', raw) && A2($elm$core$String$endsWith, ' to the discard pile.', raw)) {
		var _v0 = A2($elm$core$String$split, ' moved ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var mover = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			var _v2 = A2($elm$core$String$split, '\'s ', rest);
			if ((_v2.b && _v2.b.b) && (!_v2.b.b.b)) {
				var ownerName = _v2.a;
				var _v3 = _v2.b;
				var afterApos = _v3.a;
				var countStr = $elm$core$String$trim(
					A2(
						$elm$core$Maybe$withDefault,
						'',
						$elm$core$List$head(
							A2($elm$core$String$split, ' card', afterApos))));
				var _v4 = $elm$core$String$toInt(countStr);
				if (_v4.$ === 'Just') {
					var n = _v4.a;
					return $elm$core$Maybe$Just(
						$author$project$Action$MovedToDiscard(
							{count: n, mover: mover, owner: ownerName}));
				} else {
					return $elm$core$Maybe$Nothing;
				}
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$MovedToHand = function (a) {
	return {$: 'MovedToHand', a: a};
};
var $author$project$Action$tryMovedToHand = function (raw) {
	if (A2($elm$core$String$contains, ' moved ', raw) && A2($elm$core$String$endsWith, ' to their hand.', raw)) {
		var _v0 = A2($elm$core$String$split, ' moved ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var mover = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			var _v2 = A2($elm$core$String$split, '\'s ', rest);
			if (_v2.b && _v2.b.b) {
				var _v3 = _v2.b;
				var second = _v3.a;
				var moreParts = _v3.b;
				var afterApos = A2(
					$elm$core$String$join,
					'\'s ',
					A2($elm$core$List$cons, second, moreParts));
				if (A2($elm$core$String$startsWith, '(', afterApos)) {
					return A2(
						$elm$core$Maybe$map,
						function (card) {
							return $author$project$Action$MovedToHand(
								{
									card: $elm$core$Maybe$Just(card),
									count: $elm$core$Maybe$Nothing,
									player: mover
								});
						},
						$author$project$Action$parseCardRef(afterApos));
				} else {
					var countStr = $elm$core$String$trim(
						A2(
							$elm$core$Maybe$withDefault,
							'',
							$elm$core$List$head(
								A2($elm$core$String$split, ' card', afterApos))));
					var _v4 = $elm$core$String$toInt(countStr);
					if (_v4.$ === 'Just') {
						var n = _v4.a;
						return $elm$core$Maybe$Just(
							$author$project$Action$MovedToHand(
								{
									card: $elm$core$Maybe$Nothing,
									count: $elm$core$Maybe$Just(n),
									player: mover
								}));
					} else {
						return $elm$core$Maybe$Nothing;
					}
				}
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$MulliganBonus = function (a) {
	return {$: 'MulliganBonus', a: a};
};
var $author$project$Action$tryMulliganBonus = function (raw) {
	if (A2($elm$core$String$contains, ' more cards because ', raw)) {
		var _v0 = A2($elm$core$String$split, ' drew ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			var _v2 = A2($elm$core$String$split, ' more cards because ', rest);
			if ((_v2.b && _v2.b.b) && (!_v2.b.b.b)) {
				var countStr = _v2.a;
				var _v3 = _v2.b;
				var because = _v3.a;
				var _v4 = $elm$core$String$toInt(
					$elm$core$String$trim(countStr));
				if (_v4.$ === 'Just') {
					var count = _v4.a;
					return $elm$core$Maybe$Just(
						$author$project$Action$MulliganBonus(
							{
								because: A3(
									$elm$core$String$replace,
									'.',
									'',
									$elm$core$String$trimRight(because)),
								count: count,
								player: player
							}));
				} else {
					return $elm$core$Maybe$Nothing;
				}
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$MulliganTaken = function (a) {
	return {$: 'MulliganTaken', a: a};
};
var $author$project$Action$tryMulliganTaken = function (raw) {
	if (A2($elm$core$String$contains, ' took a mulligan', raw) || (A2($elm$core$String$contains, ' took ', raw) && A2($elm$core$String$contains, ' mulligan', raw))) {
		var _v0 = A2($elm$core$String$split, ' took ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			var count = A2($elm$core$String$startsWith, 'a mulligan', rest) ? $elm$core$Maybe$Just(1) : A2(
				$elm$core$Maybe$andThen,
				$elm$core$String$toInt,
				$elm$core$List$head(
					A2($elm$core$String$split, ' mulligan', rest)));
			if (count.$ === 'Just') {
				var n = count.a;
				return $elm$core$Maybe$Just(
					$author$project$Action$MulliganTaken(
						{count: n, player: player}));
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$NCardsDiscardedFrom = function (a) {
	return {$: 'NCardsDiscardedFrom', a: a};
};
var $author$project$Action$tryNCardsDiscardedFrom = function (raw) {
	if (A2($elm$core$String$contains, ' cards were discarded from ', raw)) {
		var _v0 = A2($elm$core$String$split, ' cards were discarded from ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var countPart = _v0.a;
			var _v1 = _v0.b;
			var pokemonFull = _v1.a;
			var _v2 = $elm$core$String$toInt(
				$elm$core$String$trim(countPart));
			if (_v2.$ === 'Just') {
				var count = _v2.a;
				var _v3 = $author$project$Action$parsePokemonRef(
					A2($elm$core$String$dropRight, 1, pokemonFull));
				if (_v3.$ === 'Just') {
					var pokemon = _v3.a;
					return $elm$core$Maybe$Just(
						$author$project$Action$NCardsDiscardedFrom(
							{count: count, pokemon: pokemon}));
				} else {
					return $elm$core$Maybe$Nothing;
				}
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$OpeningDraw = function (a) {
	return {$: 'OpeningDraw', a: a};
};
var $author$project$Action$tryOpeningDraw = function (raw) {
	if (A2($elm$core$String$endsWith, ' for the opening hand.', raw)) {
		var _v0 = A2($elm$core$String$split, ' drew ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var countAndRest = _v1.a;
			var countStr = A2(
				$elm$core$Maybe$withDefault,
				'',
				$elm$core$List$head(
					A2($elm$core$String$split, ' cards', countAndRest)));
			var count = function () {
				if (countStr === 'a') {
					return $elm$core$Maybe$Just(1);
				} else {
					return $elm$core$String$toInt(countStr);
				}
			}();
			if (count.$ === 'Just') {
				var n = count.a;
				return $elm$core$Maybe$Just(
					$author$project$Action$OpeningDraw(
						{count: n, player: player}));
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$PlacedDamageCounters = function (a) {
	return {$: 'PlacedDamageCounters', a: a};
};
var $author$project$Action$tryPlacedDamageCounters = function (raw) {
	if (A2($elm$core$String$contains, ' put ', raw) && A2($elm$core$String$contains, 'damage counter', raw)) {
		var _v0 = A2($elm$core$String$split, ' put ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var mover = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			var count = A2($elm$core$String$startsWith, 'a damage counter', rest) ? $elm$core$Maybe$Just(1) : A2(
				$elm$core$Maybe$andThen,
				$elm$core$String$toInt,
				$elm$core$List$head(
					A2($elm$core$String$split, ' damage counter', rest)));
			if (count.$ === 'Just') {
				var n = count.a;
				var _v3 = A2($elm$core$String$split, ' on ', rest);
				if ((_v3.b && _v3.b.b) && (!_v3.b.b.b)) {
					var _v4 = _v3.b;
					var pokemonFull = _v4.a;
					return A2(
						$elm$core$Maybe$map,
						function (pokemon) {
							return $author$project$Action$PlacedDamageCounters(
								{count: n, player: mover, pokemon: pokemon});
						},
						$author$project$Action$parsePokemonRef(pokemonFull));
				} else {
					return $elm$core$Maybe$Nothing;
				}
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$PlayedPokemon = function (a) {
	return {$: 'PlayedPokemon', a: a};
};
var $author$project$Action$tryPlayedPokemon = function (raw) {
	if (A2($elm$core$String$contains, ' played ', raw)) {
		if (A2($elm$core$String$contains, ' to the Active Spot.', raw)) {
			var _v0 = A2($elm$core$String$split, ' played ', raw);
			if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
				var player = _v0.a;
				var _v1 = _v0.b;
				var rest = _v1.a;
				return A2(
					$elm$core$Maybe$map,
					function (card) {
						return $author$project$Action$PlayedPokemon(
							{card: card, player: player, position: $author$project$Action$ActiveSpot});
					},
					$author$project$Action$parseCardRef(rest));
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			if (A2($elm$core$String$contains, ' to the Bench.', raw)) {
				var _v2 = A2($elm$core$String$split, ' played ', raw);
				if ((_v2.b && _v2.b.b) && (!_v2.b.b.b)) {
					var player = _v2.a;
					var _v3 = _v2.b;
					var rest = _v3.a;
					return A2(
						$elm$core$Maybe$map,
						function (card) {
							return $author$project$Action$PlayedPokemon(
								{card: card, player: player, position: $author$project$Action$BenchSpot});
						},
						$author$project$Action$parseCardRef(rest));
				} else {
					return $elm$core$Maybe$Nothing;
				}
			} else {
				return $elm$core$Maybe$Nothing;
			}
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$PlayedStadium = function (a) {
	return {$: 'PlayedStadium', a: a};
};
var $author$project$Action$tryPlayedStadium = function (raw) {
	if (A2($elm$core$String$contains, ' played ', raw) && A2($elm$core$String$contains, ' to the Stadium spot.', raw)) {
		var _v0 = A2($elm$core$String$split, ' played ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			return A2(
				$elm$core$Maybe$map,
				function (card) {
					return $author$project$Action$PlayedStadium(
						{card: card, player: player});
				},
				$author$project$Action$parseCardRef(rest));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$PlayedTrainer = function (a) {
	return {$: 'PlayedTrainer', a: a};
};
var $author$project$Action$tryPlayedTrainer = function (raw) {
	if (A2($elm$core$String$contains, ' played ', raw) && ((!A2($elm$core$String$contains, ' to the Active Spot.', raw)) && ((!A2($elm$core$String$contains, ' to the Bench.', raw)) && ((!A2($elm$core$String$contains, ' to the Stadium spot.', raw)) && ((!A2($elm$core$String$contains, ' played it ', raw)) && (!A2($elm$core$String$contains, ' and played ', raw))))))) {
		var _v0 = A2($elm$core$String$split, ' played ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			return A2(
				$elm$core$Maybe$map,
				function (card) {
					return $author$project$Action$PlayedTrainer(
						{card: card, player: player});
				},
				$author$project$Action$parseCardRef(rest));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$PoisonCheckupDamage = function (a) {
	return {$: 'PoisonCheckupDamage', a: a};
};
var $author$project$Action$tryPoisonCheckupDamage = function (raw) {
	if (A2($elm$core$String$contains, 'damage counter', raw) && A2($elm$core$String$contains, 'Special Condition Poisoned', raw)) {
		var _v0 = A2($elm$core$String$split, ' placed on ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var countPart = _v0.a;
			var _v1 = _v0.b;
			var pokemonAndRest = _v1.a;
			var counters = A2($elm$core$String$startsWith, '1 damage counter', countPart) ? $elm$core$Maybe$Just(1) : A2(
				$elm$core$Maybe$andThen,
				$elm$core$String$toInt,
				$elm$core$List$head(
					A2($elm$core$String$split, ' damage', countPart)));
			if (counters.$ === 'Just') {
				var n = counters.a;
				var _v3 = A2($elm$core$String$split, ' for the Special Condition', pokemonAndRest);
				if ((_v3.b && _v3.b.b) && (!_v3.b.b.b)) {
					var pokemonFull = _v3.a;
					var _v4 = _v3.b;
					return A2(
						$elm$core$Maybe$map,
						function (pokemon) {
							return $author$project$Action$PoisonCheckupDamage(
								{counters: n, pokemon: pokemon});
						},
						$author$project$Action$parsePokemonRef(pokemonFull));
				} else {
					return $elm$core$Maybe$Nothing;
				}
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$tryPutOnBottom = function (raw) {
	if (A2($elm$core$String$contains, ' put ', raw) && A2($elm$core$String$contains, ' on the bottom of their deck.', raw)) {
		var _v0 = A2($elm$core$String$split, ' put ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			if (A2($elm$core$String$startsWith, '(', rest)) {
				return A2(
					$elm$core$Maybe$map,
					function (card) {
						return $author$project$Action$PutOnBottom(
							{
								card: $elm$core$Maybe$Just(card),
								count: $elm$core$Maybe$Nothing,
								player: player
							});
					},
					$author$project$Action$parseCardRef(rest));
			} else {
				var countStr = $elm$core$String$trim(
					A2(
						$elm$core$Maybe$withDefault,
						'',
						$elm$core$List$head(
							A2($elm$core$String$split, ' card', rest))));
				if (countStr === 'a') {
					return $elm$core$Maybe$Just(
						$author$project$Action$PutOnBottom(
							{
								card: $elm$core$Maybe$Nothing,
								count: $elm$core$Maybe$Just(1),
								player: player
							}));
				} else {
					var _v3 = $elm$core$String$toInt(countStr);
					if (_v3.$ === 'Just') {
						var n = _v3.a;
						return $elm$core$Maybe$Just(
							$author$project$Action$PutOnBottom(
								{
									card: $elm$core$Maybe$Nothing,
									count: $elm$core$Maybe$Just(n),
									player: player
								}));
					} else {
						return $elm$core$Maybe$Nothing;
					}
				}
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$PutOnTop = function (a) {
	return {$: 'PutOnTop', a: a};
};
var $author$project$Action$tryPutOnTop = function (raw) {
	if (A2($elm$core$String$contains, ' put ', raw) && A2($elm$core$String$contains, ' on top of their deck.', raw)) {
		var _v0 = A2($elm$core$String$split, ' put ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			return A2(
				$elm$core$Maybe$map,
				function (card) {
					return $author$project$Action$PutOnTop(
						{card: card, player: player});
				},
				$author$project$Action$parseCardRef(rest));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$Retreated = function (a) {
	return {$: 'Retreated', a: a};
};
var $author$project$Action$tryRetreated = function (raw) {
	if (A2($elm$core$String$contains, ' retreated ', raw) && A2($elm$core$String$endsWith, ' to the Bench.', raw)) {
		var _v0 = A2($elm$core$String$split, ' retreated ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			return A2(
				$elm$core$Maybe$map,
				function (card) {
					return $author$project$Action$Retreated(
						{card: card, instance: $elm$core$Maybe$Nothing, player: player});
				},
				$author$project$Action$parseCardRef(rest));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$ShuffledCards = function (a) {
	return {$: 'ShuffledCards', a: a};
};
var $author$project$Action$tryShuffledCards = function (raw) {
	if (A2($elm$core$String$endsWith, ' shuffled their cards.', raw)) {
		var player = A2($elm$core$String$dropRight, 22, raw);
		return $elm$core$String$isEmpty(player) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
			$author$project$Action$ShuffledCards(
				{player: player}));
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$ShuffledDeck = function (a) {
	return {$: 'ShuffledDeck', a: a};
};
var $author$project$Action$tryShuffledDeck = function (raw) {
	if (A2($elm$core$String$endsWith, ' shuffled their deck.', raw)) {
		var player = A2($elm$core$String$dropRight, 21, raw);
		return $elm$core$String$isEmpty(player) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
			$author$project$Action$ShuffledDeck(
				{player: player}));
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$ShuffledInto = function (a) {
	return {$: 'ShuffledInto', a: a};
};
var $author$project$Action$tryShuffledInto = function (raw) {
	if (A2($elm$core$String$contains, ' shuffled ', raw) && A2($elm$core$String$endsWith, ' into their deck.', raw)) {
		var _v0 = A2($elm$core$String$split, ' shuffled ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			var content = $elm$core$String$trim(
				A3($elm$core$String$replace, ' into their deck.', '', rest));
			if (A2($elm$core$String$startsWith, '(', content)) {
				return A2(
					$elm$core$Maybe$map,
					function (card) {
						return $author$project$Action$ShuffledInto(
							{
								card: $elm$core$Maybe$Just(card),
								count: $elm$core$Maybe$Nothing,
								player: player
							});
					},
					$author$project$Action$parseCardRef(content));
			} else {
				if (content === 'a card') {
					return $elm$core$Maybe$Just(
						$author$project$Action$ShuffledInto(
							{
								card: $elm$core$Maybe$Nothing,
								count: $elm$core$Maybe$Just(1),
								player: player
							}));
				} else {
					var _v2 = A2(
						$elm$core$Maybe$andThen,
						$elm$core$String$toInt,
						$elm$core$List$head(
							A2($elm$core$String$split, ' ', content)));
					if (_v2.$ === 'Just') {
						var n = _v2.a;
						return $elm$core$Maybe$Just(
							$author$project$Action$ShuffledInto(
								{
									card: $elm$core$Maybe$Nothing,
									count: $elm$core$Maybe$Just(n),
									player: player
								}));
					} else {
						return A2(
							$elm$core$Maybe$map,
							function (card) {
								return $author$project$Action$ShuffledInto(
									{
										card: $elm$core$Maybe$Just(card),
										count: $elm$core$Maybe$Nothing,
										player: player
									});
							},
							$author$project$Action$parseCardRef(content));
					}
				}
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$SpecialConditionImmune = function (a) {
	return {$: 'SpecialConditionImmune', a: a};
};
var $author$project$Action$trySpecialConditionImmune = function (raw) {
	return A2($elm$core$String$endsWith, ' cannot be affected by Special Conditions.', raw) ? A2(
		$elm$core$Maybe$map,
		function (card) {
			return $author$project$Action$SpecialConditionImmune(
				{pokemon: card});
		},
		$author$project$Action$parseCardRef(raw)) : $elm$core$Maybe$Nothing;
};
var $author$project$Action$tryStadiumHalfAttached = function (raw) {
	if (A2($elm$core$String$contains, ' attached ', raw) && (A2($elm$core$String$endsWith, '.', raw) && ((!A2($elm$core$String$contains, ' on the Bench.', raw)) && (!A2($elm$core$String$contains, ' in the Active Spot.', raw))))) {
		var _v0 = A2($elm$core$String$split, ' attached ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			var _v2 = A2($elm$core$String$split, ' to ', rest);
			if ((_v2.b && _v2.b.b) && (!_v2.b.b.b)) {
				var itemPart = _v2.a;
				var _v3 = _v2.b;
				var targetPart = _v3.a;
				var _v4 = _Utils_Tuple2(
					$author$project$Action$parseCardRef(itemPart),
					$author$project$Action$parseCardRef(targetPart));
				if ((_v4.a.$ === 'Just') && (_v4.b.$ === 'Just')) {
					var item = _v4.a.a;
					var target = _v4.b.a;
					return (_Utils_eq(item.name, target.name) && (!_Utils_eq(item.id, target.id))) ? $elm$core$Maybe$Just(
						$author$project$Action$PlayedStadium(
							{card: item, player: player})) : $elm$core$Maybe$Nothing;
				} else {
					return $elm$core$Maybe$Nothing;
				}
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$Switched = function (a) {
	return {$: 'Switched', a: a};
};
var $author$project$Action$trySwitched = function (raw) {
	if (A2($elm$core$String$contains, ' was switched with ', raw) && A2($elm$core$String$endsWith, ' to become the Active Pokémon.', raw)) {
		var withoutSuffix = A2($elm$core$String$dropRight, 30, raw);
		var _v0 = A2($elm$core$String$split, ' was switched with ', withoutSuffix);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var fromFull = _v0.a;
			var _v1 = _v0.b;
			var toFull = _v1.a;
			var _v2 = _Utils_Tuple2(
				$author$project$Action$parsePokemonRef(fromFull),
				$author$project$Action$parsePokemonRef(toFull));
			if ((_v2.a.$ === 'Just') && (_v2.b.$ === 'Just')) {
				var fromRef = _v2.a.a;
				var toRef = _v2.b.a;
				return $elm$core$Maybe$Just(
					$author$project$Action$Switched(
						{from: fromRef.card, fromInstance: $elm$core$Maybe$Nothing, player: fromRef.player, to: toRef.card, toInstance: $elm$core$Maybe$Nothing}));
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$Timeout = function (a) {
	return {$: 'Timeout', a: a};
};
var $author$project$Action$tryTimeout = function (raw) {
	if (A2($elm$core$String$endsWith, ' didn\'t take an action in time.', raw)) {
		var player = A2($elm$core$String$dropRight, 31, raw);
		return $elm$core$String$isEmpty(player) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
			$author$project$Action$Timeout(
				{player: player}));
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$TookDamage = function (a) {
	return {$: 'TookDamage', a: a};
};
var $author$project$Action$tryTookDamage = function (raw) {
	if (A2($elm$core$String$endsWith, ' damage.', raw) && (A2($elm$core$String$contains, ' took ', raw) && A2($elm$core$String$contains, '\'s (', raw))) {
		var _v0 = A2($elm$core$String$split, ' took ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var pokemonPart = _v0.a;
			var _v1 = _v0.b;
			var amountDamage = _v1.a;
			var _v2 = $author$project$Action$parsePokemonRef(pokemonPart);
			if (_v2.$ === 'Just') {
				var pokemon = _v2.a;
				var amountStr = $elm$core$String$trim(
					A3(
						$elm$core$String$replace,
						' less',
						'',
						A3(
							$elm$core$String$replace,
							' more',
							'',
							A3($elm$core$String$replace, ' damage.', '', amountDamage))));
				var _v3 = $elm$core$String$toInt(amountStr);
				if (_v3.$ === 'Just') {
					var amount = _v3.a;
					return $elm$core$Maybe$Just(
						$author$project$Action$TookDamage(
							{amount: amount, pokemon: pokemon}));
				} else {
					return $elm$core$Maybe$Nothing;
				}
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$TookPrize = function (a) {
	return {$: 'TookPrize', a: a};
};
var $author$project$Action$tryTookPrize = function (raw) {
	if (A2($elm$core$String$contains, ' Prize card', raw) && A2($elm$core$String$contains, ' took ', raw)) {
		var _v0 = A2($elm$core$String$split, ' took ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			var count = A2($elm$core$String$startsWith, 'a Prize', rest) ? $elm$core$Maybe$Just(1) : A2(
				$elm$core$Maybe$andThen,
				$elm$core$String$toInt,
				$elm$core$List$head(
					A2($elm$core$String$split, ' Prize', rest)));
			if (count.$ === 'Just') {
				var n = count.a;
				return $elm$core$Maybe$Just(
					$author$project$Action$TookPrize(
						{count: n, player: player}));
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$TurnEnded = function (a) {
	return {$: 'TurnEnded', a: a};
};
var $author$project$Action$tryTurnEnded = function (raw) {
	if (A2($elm$core$String$endsWith, ' ended their turn.', raw)) {
		var player = A2($elm$core$String$dropRight, 18, raw);
		return $elm$core$String$isEmpty(player) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
			$author$project$Action$TurnEnded(
				{player: player}));
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$UsedAttack = function (a) {
	return {$: 'UsedAttack', a: a};
};
var $author$project$Action$Resistance = F2(
	function (a, b) {
		return {$: 'Resistance', a: a, b: b};
	});
var $author$project$Action$Weakness = F2(
	function (a, b) {
		return {$: 'Weakness', a: a, b: b};
	});
var $author$project$Action$parseModifierSentence = function (sentence) {
	if (A2($elm$core$String$contains, ' because of ', sentence)) {
		var amount = A2($elm$core$String$contains, ' more damage', sentence) ? A2(
			$elm$core$Maybe$andThen,
			$elm$core$String$toInt,
			$elm$core$List$head(
				$elm$core$List$reverse(
					$elm$core$String$words(
						A2(
							$elm$core$Maybe$withDefault,
							'',
							$elm$core$List$head(
								A2($elm$core$String$split, ' more damage', sentence))))))) : (A2($elm$core$String$contains, ' less damage', sentence) ? A2(
			$elm$core$Maybe$andThen,
			function (s) {
				return $elm$core$String$toInt(
					A3($elm$core$String$replace, '-', '', s));
			},
			$elm$core$List$head(
				$elm$core$List$reverse(
					$elm$core$String$words(
						A2(
							$elm$core$Maybe$withDefault,
							'',
							$elm$core$List$head(
								A2($elm$core$String$split, ' less damage', sentence))))))) : $elm$core$Maybe$Nothing);
		var afterBecause = $elm$core$String$trim(
			A3(
				$elm$core$String$replace,
				'.',
				'',
				$elm$core$String$trimRight(
					A2(
						$elm$core$Maybe$withDefault,
						'',
						$elm$core$List$head(
							$elm$core$List$reverse(
								A2($elm$core$String$split, ' because of ', sentence)))))));
		if (amount.$ === 'Just') {
			var n = amount.a;
			if (A2($elm$core$String$contains, 'Weakness', afterBecause)) {
				var typeName = A3($elm$core$String$replace, ' Weakness', '', afterBecause);
				return $elm$core$Maybe$Just(
					A2($author$project$Action$Weakness, typeName, n));
			} else {
				if (A2($elm$core$String$contains, 'Resistance', afterBecause)) {
					var typeName = A3($elm$core$String$replace, ' Resistance', '', afterBecause);
					return $elm$core$Maybe$Just(
						A2($author$project$Action$Resistance, typeName, n));
				} else {
					return $elm$core$Maybe$Nothing;
				}
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $elm$core$List$tail = function (list) {
	if (list.b) {
		var x = list.a;
		var xs = list.b;
		return $elm$core$Maybe$Just(xs);
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$parseDamageAndModifier = function (str) {
	var parts = A2($elm$core$String$split, '.', str);
	var modifier = A2(
		$elm$core$Maybe$andThen,
		$author$project$Action$parseModifierSentence,
		A2(
			$elm$core$Maybe$andThen,
			$elm$core$List$head,
			$elm$core$List$tail(parts)));
	var damageStr = $elm$core$String$trim(
		A3(
			$elm$core$String$replace,
			' damage',
			'',
			A2(
				$elm$core$Maybe$withDefault,
				'',
				$elm$core$List$head(parts))));
	var damage = A2(
		$elm$core$Maybe$withDefault,
		0,
		$elm$core$String$toInt(damageStr));
	return _Utils_Tuple2(damage, modifier);
};
var $author$project$Action$tryUsedAttack = function (raw) {
	var stripTrailingDot = function (s) {
		return A2($elm$core$String$endsWith, '.', s) ? A2($elm$core$String$dropRight, 1, s) : s;
	};
	var _v0 = A2($elm$core$String$split, ' used ', raw);
	if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
		var attackerPart = _v0.a;
		var _v1 = _v0.b;
		var rest = _v1.a;
		var _v2 = $author$project$Action$parsePokemonRef(attackerPart);
		if (_v2.$ === 'Just') {
			var attacker = _v2.a;
			var _v3 = A2($elm$core$String$split, ' on ', rest);
			if ((_v3.b && _v3.b.b) && (!_v3.b.b.b)) {
				var move = _v3.a;
				var _v4 = _v3.b;
				var targetAndDamage = _v4.a;
				var _v5 = A2($elm$core$String$split, ' for ', targetAndDamage);
				if ((_v5.b && _v5.b.b) && (!_v5.b.b.b)) {
					var targetPart = _v5.a;
					var _v6 = _v5.b;
					var damageAndMore = _v6.a;
					var _v7 = $author$project$Action$parsePokemonRef(targetPart);
					if (_v7.$ === 'Just') {
						var defender = _v7.a;
						var _v8 = $author$project$Action$parseDamageAndModifier(damageAndMore);
						var damage = _v8.a;
						var modifier = _v8.b;
						return $elm$core$Maybe$Just(
							$author$project$Action$UsedAttack(
								{
									attacker: attacker,
									modifier: modifier,
									move: move,
									target: $elm$core$Maybe$Just(
										{damage: damage, defender: defender})
								}));
					} else {
						return $elm$core$Maybe$Just(
							$author$project$Action$UsedAttack(
								{
									attacker: attacker,
									modifier: $elm$core$Maybe$Nothing,
									move: stripTrailingDot(rest),
									target: $elm$core$Maybe$Nothing
								}));
					}
				} else {
					return $elm$core$Maybe$Nothing;
				}
			} else {
				return $elm$core$Maybe$Just(
					$author$project$Action$UsedAttack(
						{
							attacker: attacker,
							modifier: $elm$core$Maybe$Nothing,
							move: stripTrailingDot(
								$elm$core$String$trimRight(rest)),
							target: $elm$core$Maybe$Nothing
						}));
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$parseAction = function (raw) {
	return A2(
		$elm$core$Maybe$withDefault,
		$author$project$Action$UnknownAction(raw),
		A2(
			$author$project$Action$orTry,
			$author$project$Action$tryCardList(raw),
			A2(
				$author$project$Action$orTry,
				$author$project$Action$tryTimeout(raw),
				A2(
					$author$project$Action$orTry,
					$author$project$Action$tryChoseOption(raw),
					A2(
						$author$project$Action$orTry,
						$author$project$Action$tryCoinFlipResult(raw),
						A2(
							$author$project$Action$orTry,
							$author$project$Action$tryMovedCardToDiscard(raw),
							A2(
								$author$project$Action$orTry,
								$author$project$Action$tryMovedToDiscard(raw),
								A2(
									$author$project$Action$orTry,
									$author$project$Action$tryMovedToHand(raw),
									A2(
										$author$project$Action$orTry,
										$author$project$Action$tryMovedDamageCounters(raw),
										A2(
											$author$project$Action$orTry,
											$author$project$Action$tryPlacedDamageCounters(raw),
											A2(
												$author$project$Action$orTry,
												$author$project$Action$tryMovedToDeck(raw),
												A2(
													$author$project$Action$orTry,
													$author$project$Action$tryPutOnBottom(raw),
													A2(
														$author$project$Action$orTry,
														$author$project$Action$tryPutOnTop(raw),
														A2(
															$author$project$Action$orTry,
															$author$project$Action$tryShuffledInto(raw),
															A2(
																$author$project$Action$orTry,
																$author$project$Action$tryShuffledCards(raw),
																A2(
																	$author$project$Action$orTry,
																	$author$project$Action$tryShuffledDeck(raw),
																	A2(
																		$author$project$Action$orTry,
																		$author$project$Action$tryDiscardedCard(raw),
																		A2(
																			$author$project$Action$orTry,
																			$author$project$Action$tryDiscarded(raw),
																			A2(
																				$author$project$Action$orTry,
																				$author$project$Action$tryDrewCount(raw),
																				A2(
																					$author$project$Action$orTry,
																					$author$project$Action$tryDrewAndPlayed(raw),
																					A2(
																						$author$project$Action$orTry,
																						$author$project$Action$tryDrewCard(raw),
																						A2(
																							$author$project$Action$orTry,
																							$author$project$Action$tryDrew(raw),
																							A2(
																								$author$project$Action$orTry,
																								$author$project$Action$tryEffectBlocked(raw),
																								A2(
																									$author$project$Action$orTry,
																									$author$project$Action$tryDamagePrevented(raw),
																									A2(
																										$author$project$Action$orTry,
																										$author$project$Action$tryPoisonCheckupDamage(raw),
																										A2(
																											$author$project$Action$orTry,
																											$author$project$Action$tryTookPrize(raw),
																											A2(
																												$author$project$Action$orTry,
																												$author$project$Action$tryMulliganTaken(raw),
																												A2(
																													$author$project$Action$orTry,
																													$author$project$Action$tryMulliganBonus(raw),
																													A2(
																														$author$project$Action$orTry,
																														$author$project$Action$tryGoDecision(raw),
																														A2(
																															$author$project$Action$orTry,
																															$author$project$Action$tryCoinTossWon(raw),
																															A2(
																																$author$project$Action$orTry,
																																$author$project$Action$tryCoinFlipChoice(raw),
																																A2(
																																	$author$project$Action$orTry,
																																	$author$project$Action$tryOpeningDraw(raw),
																																	A2(
																																		$author$project$Action$orTry,
																																		$author$project$Action$trySpecialConditionImmune(raw),
																																		A2(
																																			$author$project$Action$orTry,
																																			$author$project$Action$tryCardAddedToHandHidden(raw),
																																			A2(
																																				$author$project$Action$orTry,
																																				$author$project$Action$tryCardAddedToHandNamed(raw),
																																				A2(
																																					$author$project$Action$orTry,
																																					$author$project$Action$tryNCardsDiscardedFrom(raw),
																																					A2(
																																						$author$project$Action$orTry,
																																						$author$project$Action$tryCardDiscardedFrom(raw),
																																						A2(
																																							$author$project$Action$orTry,
																																							$author$project$Action$tryCardActivated(raw),
																																							A2(
																																								$author$project$Action$orTry,
																																								$author$project$Action$tryHealedDamage(raw),
																																								A2(
																																									$author$project$Action$orTry,
																																									$author$project$Action$tryTookDamage(raw),
																																									A2(
																																										$author$project$Action$orTry,
																																										$author$project$Action$tryConditionRemoved(raw),
																																										A2(
																																											$author$project$Action$orTry,
																																											$author$project$Action$tryConditionApplied(raw),
																																											A2(
																																												$author$project$Action$orTry,
																																												$author$project$Action$tryMovedToActive(raw),
																																												A2(
																																													$author$project$Action$orTry,
																																													$author$project$Action$trySwitched(raw),
																																													A2(
																																														$author$project$Action$orTry,
																																														$author$project$Action$tryRetreated(raw),
																																														A2(
																																															$author$project$Action$orTry,
																																															$author$project$Action$tryAttached(raw),
																																															A2(
																																																$author$project$Action$orTry,
																																																$author$project$Action$tryDevolved(raw),
																																																A2(
																																																	$author$project$Action$orTry,
																																																	$author$project$Action$tryEvolved(raw),
																																																	A2(
																																																		$author$project$Action$orTry,
																																																		$author$project$Action$tryPlayedTrainer(raw),
																																																		A2(
																																																			$author$project$Action$orTry,
																																																			$author$project$Action$tryStadiumHalfAttached(raw),
																																																			A2(
																																																				$author$project$Action$orTry,
																																																				$author$project$Action$tryPlayedStadium(raw),
																																																				A2(
																																																					$author$project$Action$orTry,
																																																					$author$project$Action$tryPlayedPokemon(raw),
																																																					A2(
																																																						$author$project$Action$orTry,
																																																						$author$project$Action$tryUsedAttack(raw),
																																																						A2(
																																																							$author$project$Action$orTry,
																																																							$author$project$Action$tryTurnEnded(raw),
																																																							$author$project$Action$tryKnockedOut(raw)))))))))))))))))))))))))))))))))))))))))))))))))))))));
};
var $author$project$Action$collectBullets = F2(
	function (lines, acc) {
		collectBullets:
		while (true) {
			if (lines.b && (lines.a.$ === 'BulletLine')) {
				var raw = lines.a.a;
				var rest = lines.b;
				var $temp$lines = rest,
					$temp$acc = A2(
					$elm$core$List$cons,
					{
						action: $author$project$Action$parseAction(raw),
						raw: raw
					},
					acc);
				lines = $temp$lines;
				acc = $temp$acc;
				continue collectBullets;
			} else {
				return _Utils_Tuple2(
					$elm$core$List$reverse(acc),
					lines);
			}
		}
	});
var $author$project$Action$collectDetails = F2(
	function (lines, acc) {
		collectDetails:
		while (true) {
			if (!lines.b) {
				return _Utils_Tuple2(
					$elm$core$List$reverse(acc),
					_List_Nil);
			} else {
				switch (lines.a.$) {
					case 'TopLine':
						return _Utils_Tuple2(
							$elm$core$List$reverse(acc),
							lines);
					case 'DetailLine':
						var raw = lines.a.a;
						var rest = lines.b;
						var _v1 = A2($author$project$Action$collectBullets, rest, _List_Nil);
						var bullets = _v1.a;
						var remaining = _v1.b;
						var detail = {
							action: $author$project$Action$parseAction(raw),
							bullets: bullets,
							raw: raw
						};
						var $temp$lines = remaining,
							$temp$acc = A2($elm$core$List$cons, detail, acc);
						lines = $temp$lines;
						acc = $temp$acc;
						continue collectDetails;
					default:
						var raw = lines.a.a;
						var rest = lines.b;
						var detail = {
							action: $author$project$Action$parseAction(raw),
							bullets: _List_Nil,
							raw: raw
						};
						var $temp$lines = rest,
							$temp$acc = A2($elm$core$List$cons, detail, acc);
						lines = $temp$lines;
						acc = $temp$acc;
						continue collectDetails;
				}
			}
		}
	});
var $author$project$Action$groupHelp = F2(
	function (lines, acc) {
		groupHelp:
		while (true) {
			if (!lines.b) {
				return $elm$core$List$reverse(acc);
			} else {
				if (lines.a.$ === 'TopLine') {
					var raw = lines.a.a;
					var rest = lines.b;
					var action = $author$project$Action$parseAction(raw);
					var _v1 = A2($author$project$Action$collectDetails, rest, _List_Nil);
					var details = _v1.a;
					var remaining = _v1.b;
					var $temp$lines = remaining,
						$temp$acc = A2(
						$elm$core$List$cons,
						{action: action, choicePoints: _List_Nil, details: details, effects: _List_Nil, moves: _List_Nil, problems: _List_Nil, raw: raw, targets: _List_Nil},
						acc);
					lines = $temp$lines;
					acc = $temp$acc;
					continue groupHelp;
				} else {
					var rest = lines.b;
					var $temp$lines = rest,
						$temp$acc = acc;
					lines = $temp$lines;
					acc = $temp$acc;
					continue groupHelp;
				}
			}
		}
	});
var $author$project$Action$groupLines = function (lines) {
	return A2($author$project$Action$groupHelp, lines, _List_Nil);
};
var $author$project$Enrich$takeWhileList = F2(
	function (pred, list) {
		if (list.b) {
			var x = list.a;
			var rest = list.b;
			return pred(x) ? A2(
				$elm$core$List$cons,
				x,
				A2($author$project$Enrich$takeWhileList, pred, rest)) : _List_Nil;
		} else {
			return _List_Nil;
		}
	});
var $author$project$Enrich$pullEarlierPrizeLines = F2(
	function (prize, acc) {
		var _v0 = prize.action;
		if (_v0.$ === 'TookPrize') {
			var player = _v0.a.player;
			var count = _v0.a.count;
			var isEarlierLine = function (g) {
				var _v1 = g.action;
				if (_v1.$ === 'CardAddedToHand') {
					var a = _v1.a;
					return _Utils_eq(a.player, player) && $elm$core$List$isEmpty(g.details);
				} else {
					return false;
				}
			};
			var taken = A2(
				$author$project$Enrich$takeWhileList,
				isEarlierLine,
				A2($elm$core$List$take, count, acc));
			var asDetail = function (g) {
				return {action: g.action, bullets: _List_Nil, raw: g.raw};
			};
			return _Utils_Tuple2(
				_Utils_update(
					prize,
					{
						details: _Utils_ap(
							A2(
								$elm$core$List$map,
								asDetail,
								$elm$core$List$reverse(taken)),
							prize.details)
					}),
				A2(
					$elm$core$List$drop,
					$elm$core$List$length(taken),
					acc));
		} else {
			return _Utils_Tuple2(prize, acc);
		}
	});
var $author$project$Enrich$groupSection = function (lines) {
	return $author$project$Enrich$gatherLatePrizeCards(
		$elm$core$List$reverse(
			A3(
				$elm$core$List$foldl,
				F2(
					function (g, acc) {
						var _v0 = g.action;
						if (_v0.$ === 'TookPrize') {
							var _v1 = A2($author$project$Enrich$pullEarlierPrizeLines, g, acc);
							var withEarlier = _v1.a;
							var rest = _v1.b;
							return A2($elm$core$List$cons, withEarlier, rest);
						} else {
							if (acc.b) {
								var prev = acc.a;
								var rest = acc.b;
								var _v3 = A2($author$project$Enrich$absorb, prev, g);
								if (_v3.$ === 'Just') {
									var merged = _v3.a;
									return A2($elm$core$List$cons, merged, rest);
								} else {
									return A2($elm$core$List$cons, g, acc);
								}
							} else {
								return _List_fromArray(
									[g]);
							}
						}
					}),
				_List_Nil,
				$author$project$Action$groupLines(lines))));
};
var $author$project$Main$sectionLines = function (section) {
	switch (section.$) {
		case 'SetupSection':
			var lines = section.a;
			return lines;
		case 'TurnSection':
			var lines = section.b;
			return lines;
		case 'CheckupSection':
			var lines = section.a;
			return lines;
		default:
			return _List_Nil;
	}
};
var $author$project$Main$collectAllGroups = F3(
	function (replay, sectionIndex, groupIndex) {
		return $elm$core$List$concat(
			A2(
				$elm$core$List$indexedMap,
				F2(
					function (si, section) {
						var isSetup = function () {
							if (section.$ === 'SetupSection') {
								return true;
							} else {
								return false;
							}
						}();
						var groups = $author$project$Enrich$groupSection(
							$author$project$Main$sectionLines(section));
						var wanted = (_Utils_cmp(si, sectionIndex) < 0) ? groups : (_Utils_eq(si, sectionIndex) ? A2($elm$core$List$take, groupIndex + 1, groups) : _List_Nil);
						return A2(
							$elm$core$List$indexedMap,
							F2(
								function (gi, g) {
									return {group: gi, isSetup: isSetup, raw: g, section: si};
								}),
							wanted);
					}),
				replay.sections));
	});
var $author$project$Main$decodeChoices = function (raw) {
	return $elm$core$Dict$fromList(
		A2(
			$elm$core$List$filterMap,
			function (entry) {
				var _v0 = A2(
					$elm$core$String$split,
					':',
					$elm$core$String$trim(entry));
				if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
					var key = _v0.a;
					var _v1 = _v0.b;
					var value = _v1.a;
					return (($elm$core$List$length(
						A2($elm$core$String$split, '.', key)) === 4) && A2(
						$elm$core$List$all,
						function (part) {
							return !_Utils_eq(
								$elm$core$String$toInt(part),
								$elm$core$Maybe$Nothing);
						},
						A2($elm$core$String$split, '.', key))) ? A2(
						$elm$core$Maybe$map,
						function (v) {
							return _Utils_Tuple2(key, v);
						},
						$elm$core$String$toInt(value)) : $elm$core$Maybe$Nothing;
				} else {
					return $elm$core$Maybe$Nothing;
				}
			},
			A2($elm$core$String$split, ',', raw)));
};
var $author$project$Main$applyActionToAttachments = F2(
	function (action, state) {
		switch (action.$) {
			case 'Attached':
				var item = action.a.item;
				var target = action.a.target;
				var _v1 = target.instance;
				if (_v1.$ === 'Just') {
					var iid = _v1.a;
					return A2(
						$elm$core$List$any,
						function (e) {
							return _Utils_eq(e.instanceId, iid);
						},
						state) ? A2(
						$elm$core$List$map,
						function (e) {
							return _Utils_eq(e.instanceId, iid) ? _Utils_update(
								e,
								{
									items: A2($elm$core$List$cons, item, e.items)
								}) : e;
						},
						state) : _Utils_ap(
						state,
						_List_fromArray(
							[
								{
								instanceId: iid,
								items: _List_fromArray(
									[item])
							}
							]));
				} else {
					return state;
				}
			case 'KnockedOut':
				var pokemon = action.a.pokemon;
				var _v2 = pokemon.instance;
				if (_v2.$ === 'Just') {
					var iid = _v2.a;
					return A2(
						$elm$core$List$filter,
						function (e) {
							return !_Utils_eq(e.instanceId, iid);
						},
						state);
				} else {
					return state;
				}
			default:
				return state;
		}
	});
var $author$project$Main$removeFirstByName = F2(
	function (name, list) {
		if (!list.b) {
			return _List_Nil;
		} else {
			var c = list.a;
			var rest = list.b;
			return _Utils_eq(c.name, name) ? rest : A2(
				$elm$core$List$cons,
				c,
				A2($author$project$Main$removeFirstByName, name, rest));
		}
	});
var $author$project$Main$removeAttachment = F3(
	function (iid, cardName, state) {
		return A2(
			$elm$core$List$map,
			function (e) {
				return _Utils_eq(e.instanceId, iid) ? _Utils_update(
					e,
					{
						items: A2($author$project$Main$removeFirstByName, cardName, e.items)
					}) : e;
			},
			state);
	});
var $author$project$Main$applyGroupToAttachments = F2(
	function (group, state) {
		var afterActions = A3(
			$elm$core$List$foldl,
			F2(
				function (detail, s) {
					return A3(
						$elm$core$List$foldl,
						F2(
							function (bullet, bs) {
								return A2($author$project$Main$applyActionToAttachments, bullet.action, bs);
							}),
						A2($author$project$Main$applyActionToAttachments, detail.action, s),
						detail.bullets);
				}),
			A2($author$project$Main$applyActionToAttachments, group.action, state),
			group.details);
		return A3(
			$elm$core$List$foldl,
			F2(
				function (effect, st) {
					if (effect.$ === 'CardDetached') {
						var iid = effect.a;
						var card = effect.b;
						return A3($author$project$Main$removeAttachment, iid, card.name, st);
					} else {
						return st;
					}
				}),
			afterActions,
			group.effects);
	});
var $author$project$Main$addDamageHp = F3(
	function (key, amount, state) {
		var current = A2(
			$elm$core$Maybe$withDefault,
			0,
			A2($elm$core$Dict$get, key, state));
		var next = current + amount;
		return (next <= 0) ? A2($elm$core$Dict$remove, key, state) : A3($elm$core$Dict$insert, key, next, state);
	});
var $author$project$Main$applyGroupToDamage = F2(
	function (group, state) {
		var preventedIds = A2(
			$elm$core$List$filterMap,
			function (d) {
				var _v4 = d.action;
				if (_v4.$ === 'DamagePrevented') {
					var pokemon = _v4.a.pokemon;
					return $elm$core$Maybe$Just(pokemon.id);
				} else {
					return $elm$core$Maybe$Nothing;
				}
			},
			group.details);
		var add = F3(
			function (maybeIid, amount, st) {
				if (maybeIid.$ === 'Just') {
					var iid = maybeIid.a;
					return A3($author$project$Main$addDamageHp, iid, amount, st);
				} else {
					return st;
				}
			});
		var apply = F2(
			function (action, st) {
				switch (action.$) {
					case 'UsedAttack':
						var target = action.a.target;
						if (target.$ === 'Just') {
							var defender = target.a.defender;
							var damage = target.a.damage;
							return A2($elm$core$List$member, defender.card.id, preventedIds) ? st : A3(add, defender.instance, damage, st);
						} else {
							return st;
						}
					case 'TookDamage':
						var pokemon = action.a.pokemon;
						var amount = action.a.amount;
						return A3(add, pokemon.instance, amount, st);
					case 'PoisonCheckupDamage':
						var pokemon = action.a.pokemon;
						var counters = action.a.counters;
						return A3(add, pokemon.instance, counters * 10, st);
					case 'HealedDamage':
						var pokemon = action.a.pokemon;
						var amount = action.a.amount;
						return A3(add, pokemon.instance, -amount, st);
					case 'PlacedDamageCounters':
						var pokemon = action.a.pokemon;
						var count = action.a.count;
						return A3(add, pokemon.instance, count * 10, st);
					case 'MovedDamageCounters':
						var count = action.a.count;
						var from = action.a.from;
						var to = action.a.to;
						return A3(
							add,
							to.instance,
							count * 10,
							A3(add, from.instance, -(count * 10), st));
					case 'KnockedOut':
						var pokemon = action.a.pokemon;
						var _v2 = pokemon.instance;
						if (_v2.$ === 'Just') {
							var iid = _v2.a;
							return A2($elm$core$Dict$remove, iid, st);
						} else {
							return st;
						}
					default:
						return st;
				}
			});
		return A3(
			$elm$core$List$foldl,
			F2(
				function (detail, st) {
					return A2(apply, detail.action, st);
				}),
			A2(apply, group.action, state),
			group.details);
	});
var $author$project$Main$discardAdd = F4(
	function (red, player, cards, state) {
		return _Utils_eq(player, red) ? _Utils_update(
			state,
			{
				red: _Utils_ap(state.red, cards)
			}) : _Utils_update(
			state,
			{
				blue: _Utils_ap(state.blue, cards)
			});
	});
var $author$project$Main$removeFirstById = F2(
	function (targetId, list) {
		if (!list.b) {
			return _List_Nil;
		} else {
			var c = list.a;
			var rest = list.b;
			return _Utils_eq(c.id, targetId) ? rest : A2(
				$elm$core$List$cons,
				c,
				A2($author$project$Main$removeFirstById, targetId, rest));
		}
	});
var $author$project$Main$discardRemove = F4(
	function (red, player, cards, state) {
		var removeAll = function (pile) {
			return A3(
				$elm$core$List$foldl,
				F2(
					function (c, acc) {
						return A2($author$project$Main$removeFirstById, c.id, acc);
					}),
				pile,
				cards);
		};
		return _Utils_eq(player, red) ? _Utils_update(
			state,
			{
				red: removeAll(state.red)
			}) : _Utils_update(
			state,
			{
				blue: removeAll(state.blue)
			});
	});
var $author$project$Main$applyGroupToDiscard = F3(
	function (red, discard, group) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (m, d) {
					var afterRemove = _Utils_eq(m.from, $author$project$Action$ZDiscard) ? A4($author$project$Main$discardRemove, red, m.player, m.cards, d) : d;
					return _Utils_eq(m.to, $author$project$Action$ZDiscard) ? A4($author$project$Main$discardAdd, red, m.player, m.cards, afterRemove) : afterRemove;
				}),
			discard,
			group.moves);
	});
var $author$project$Main$addCard = F4(
	function (red, player, card, hand) {
		return _Utils_eq(player, red) ? _Utils_update(
			hand,
			{
				red: _Utils_ap(
					hand.red,
					_List_fromArray(
						[card]))
			}) : _Utils_update(
			hand,
			{
				blue: _Utils_ap(
					hand.blue,
					_List_fromArray(
						[card]))
			});
	});
var $author$project$Main$addKnownCards = F4(
	function (red, player, cards, hand) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (c, h) {
					return A4(
						$author$project$Main$addCard,
						red,
						player,
						$elm$core$Maybe$Just(c),
						h);
				}),
			hand,
			cards);
	});
var $author$project$Main$addUnknowns = F4(
	function (red, player, n, hand) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (_v0, h) {
					return A4($author$project$Main$addCard, red, player, $elm$core$Maybe$Nothing, h);
				}),
			hand,
			A2($elm$core$List$repeat, n, _Utils_Tuple0));
	});
var $author$project$Main$orElseMaybe = F2(
	function (fallback, primary) {
		if (primary.$ === 'Just') {
			return primary;
		} else {
			return fallback;
		}
	});
var $author$project$Main$removeCard = F4(
	function (red, player, card, hand) {
		var removeFirst = F2(
			function (matches, list) {
				if (!list.b) {
					return $elm$core$Maybe$Nothing;
				} else {
					var x = list.a;
					var rest = list.b;
					return matches(x) ? $elm$core$Maybe$Just(rest) : A2(
						$elm$core$Maybe$map,
						function (r) {
							return A2($elm$core$List$cons, x, r);
						},
						A2(removeFirst, matches, rest));
				}
			});
		var isName = function (slot) {
			return _Utils_eq(
				A2(
					$elm$core$Maybe$map,
					function ($) {
						return $.name;
					},
					slot),
				$elm$core$Maybe$Just(card.name));
		};
		var isId = function (slot) {
			return _Utils_eq(
				A2(
					$elm$core$Maybe$map,
					function ($) {
						return $.id;
					},
					slot),
				$elm$core$Maybe$Just(card.id));
		};
		var isHidden = function (slot) {
			return _Utils_eq(slot, $elm$core$Maybe$Nothing);
		};
		var attempt = function (list) {
			return A2(
				$elm$core$Maybe$withDefault,
				list,
				A2(
					$author$project$Main$orElseMaybe,
					A2(removeFirst, isHidden, list),
					A2(
						$author$project$Main$orElseMaybe,
						A2(removeFirst, isName, list),
						A2(removeFirst, isId, list))));
		};
		return _Utils_eq(player, red) ? _Utils_update(
			hand,
			{
				red: attempt(hand.red)
			}) : _Utils_update(
			hand,
			{
				blue: attempt(hand.blue)
			});
	});
var $author$project$Main$removeN = F4(
	function (red, player, n, hand) {
		var dropLast = F2(
			function (count, list) {
				return A2(
					$elm$core$List$take,
					A2(
						$elm$core$Basics$max,
						0,
						$elm$core$List$length(list) - count),
					list);
			});
		return _Utils_eq(player, red) ? _Utils_update(
			hand,
			{
				red: A2(dropLast, n, hand.red)
			}) : _Utils_update(
			hand,
			{
				blue: A2(dropLast, n, hand.blue)
			});
	});
var $author$project$Main$applyMoveToHand = F3(
	function (red, m, hand) {
		var afterRemove = _Utils_eq(m.from, $author$project$Action$ZHand) ? ($elm$core$List$isEmpty(m.cards) ? A4($author$project$Main$removeN, red, m.player, m.count, hand) : A3(
			$elm$core$List$foldl,
			F2(
				function (c, h) {
					return A4($author$project$Main$removeCard, red, m.player, c, h);
				}),
			hand,
			m.cards)) : hand;
		return _Utils_eq(m.to, $author$project$Action$ZHand) ? ($elm$core$List$isEmpty(m.cards) ? A4($author$project$Main$addUnknowns, red, m.player, m.count, afterRemove) : A4($author$project$Main$addKnownCards, red, m.player, m.cards, afterRemove)) : afterRemove;
	});
var $author$project$Main$applyGroupToHand = F3(
	function (red, hand, group) {
		return A3(
			$elm$core$List$foldl,
			$author$project$Main$applyMoveToHand(red),
			hand,
			group.moves);
	});
var $author$project$Instances$clearActiveIf = F3(
	function (player, iid, state) {
		return _Utils_eq(
			A2($elm$core$Dict$get, player, state.active),
			$elm$core$Maybe$Just(iid)) ? _Utils_update(
			state,
			{
				active: A2($elm$core$Dict$remove, player, state.active)
			}) : state;
	});
var $author$project$Instances$appendToBench = F3(
	function (player, iid, state) {
		return _Utils_update(
			state,
			{
				bench: A3(
					$elm$core$Dict$update,
					player,
					function (ex) {
						return $elm$core$Maybe$Just(
							_Utils_ap(
								A2($elm$core$Maybe$withDefault, _List_Nil, ex),
								_List_fromArray(
									[iid])));
					},
					state.bench)
			});
	});
var $author$project$Instances$setActive = F3(
	function (player, iid, state) {
		return _Utils_update(
			state,
			{
				active: A3($elm$core$Dict$insert, player, iid, state.active)
			});
	});
var $author$project$Instances$enterPlay = F4(
	function (player, card, position, state) {
		var iid = state.nextId;
		var s1 = _Utils_update(
			state,
			{
				cards: A3($elm$core$Dict$insert, iid, card, state.cards),
				nextId: iid + 1
			});
		if (position.$ === 'BenchSpot') {
			return A3($author$project$Instances$appendToBench, player, iid, s1);
		} else {
			return A3($author$project$Instances$setActive, player, iid, s1);
		}
	});
var $author$project$Instances$forgetMoved = F2(
	function (player, state) {
		return _Utils_update(
			state,
			{
				lastMoved: A2(
					$elm$core$Dict$filter,
					F2(
						function (_v0, _v1) {
							var owner = _v0.a;
							return !_Utils_eq(owner, player);
						}),
					state.lastMoved)
			});
	});
var $author$project$Instances$removeFromBench = F3(
	function (player, iid, state) {
		return _Utils_update(
			state,
			{
				bench: A3(
					$elm$core$Dict$update,
					player,
					$elm$core$Maybe$map(
						$elm$core$List$filter(
							function (i) {
								return !_Utils_eq(i, iid);
							})),
					state.bench)
			});
	});
var $author$project$Instances$prependToBench = F3(
	function (player, iid, state) {
		var withoutIid = A3($author$project$Instances$removeFromBench, player, iid, state);
		return _Utils_update(
			withoutIid,
			{
				bench: A3(
					$elm$core$Dict$update,
					player,
					function (ex) {
						return $elm$core$Maybe$Just(
							A2(
								$elm$core$List$cons,
								iid,
								A2($elm$core$Maybe$withDefault, _List_Nil, ex)));
					},
					withoutIid.bench)
			});
	});
var $author$project$Instances$retireInstance = F3(
	function (player, iid, state) {
		return A3(
			$author$project$Instances$removeFromBench,
			player,
			iid,
			A3($author$project$Instances$clearActiveIf, player, iid, state));
	});
var $author$project$Instances$applyActionToInstances = F2(
	function (action, state) {
		switch (action.$) {
			case 'PlayedPokemon':
				var player = action.a.player;
				var card = action.a.card;
				var position = action.a.position;
				return A4($author$project$Instances$enterPlay, player, card, position, state);
			case 'DrewCard':
				var player = action.a.player;
				var card = action.a.card;
				var andPlayed = action.a.andPlayed;
				if (andPlayed.$ === 'Just') {
					var pos = andPlayed.a;
					return A4($author$project$Instances$enterPlay, player, card, pos, state);
				} else {
					return state;
				}
			case 'KnockedOut':
				var pokemon = action.a.pokemon;
				var _v2 = pokemon.instance;
				if (_v2.$ === 'Just') {
					var iid = _v2.a;
					return A3($author$project$Instances$retireInstance, pokemon.player, iid, state);
				} else {
					return state;
				}
			case 'Evolved':
				var from = action.a.from;
				var to = action.a.to;
				var instance = action.a.instance;
				if (instance.$ === 'Just') {
					var iid = instance.a;
					return _Utils_update(
						state,
						{
							cards: A3($elm$core$Dict$insert, iid, to, state.cards),
							evolvedFrom: A3(
								$elm$core$Dict$insert,
								iid,
								A2(
									$elm$core$List$cons,
									from,
									A2($author$project$Instances$preEvolutions, state, iid)),
								state.evolvedFrom)
						});
				} else {
					return state;
				}
			case 'Devolved':
				var to = action.a.to;
				var instance = action.a.instance;
				if (instance.$ === 'Just') {
					var iid = instance.a;
					return _Utils_update(
						state,
						{
							cards: A3($elm$core$Dict$insert, iid, to, state.cards),
							evolvedFrom: A3(
								$elm$core$Dict$insert,
								iid,
								A2(
									$elm$core$List$drop,
									1,
									A2($author$project$Instances$preEvolutions, state, iid)),
								state.evolvedFrom)
						});
				} else {
					return state;
				}
			case 'MovedToActive':
				var pokemon = action.a.pokemon;
				var _v5 = pokemon.instance;
				if (_v5.$ === 'Just') {
					var iid = _v5.a;
					return _Utils_eq(
						A2($elm$core$Dict$get, pokemon.player, state.active),
						$elm$core$Maybe$Just(iid)) ? state : A3(
						$author$project$Instances$setActive,
						pokemon.player,
						iid,
						A3(
							$author$project$Instances$removeFromBench,
							pokemon.player,
							iid,
							A2($author$project$Instances$forgetMoved, pokemon.player, state)));
				} else {
					return state;
				}
			case 'Switched':
				var player = action.a.player;
				var to = action.a.to;
				var fromInstance = action.a.fromInstance;
				var toInstance = action.a.toInstance;
				var outgoing = function (s) {
					if (toInstance.$ === 'Just') {
						var t = toInstance.a;
						return $elm$core$String$isEmpty(to.id) ? s : A3(
							$author$project$Instances$prependToBench,
							player,
							t,
							A3(
								$author$project$Instances$clearActiveIf,
								player,
								t,
								_Utils_update(
									s,
									{
										lastMoved: A3(
											$elm$core$Dict$insert,
											_Utils_Tuple2(player, to.id),
											t,
											s.lastMoved)
									})));
					} else {
						return s;
					}
				};
				var incoming = function (s) {
					if (fromInstance.$ === 'Just') {
						var f = fromInstance.a;
						return A3(
							$author$project$Instances$setActive,
							player,
							f,
							A3(
								$author$project$Instances$removeFromBench,
								player,
								f,
								A2($author$project$Instances$forgetMoved, player, s)));
					} else {
						return s;
					}
				};
				return outgoing(
					incoming(state));
			case 'Retreated':
				var player = action.a.player;
				var card = action.a.card;
				var instance = action.a.instance;
				if (instance.$ === 'Just') {
					var iid = instance.a;
					return A3(
						$author$project$Instances$prependToBench,
						player,
						iid,
						A3(
							$author$project$Instances$clearActiveIf,
							player,
							iid,
							_Utils_update(
								state,
								{
									lastMoved: A3(
										$elm$core$Dict$insert,
										_Utils_Tuple2(player, card.id),
										iid,
										state.lastMoved)
								})));
				} else {
					return state;
				}
			default:
				return state;
		}
	});
var $author$project$Instances$detailCardList = function (detail) {
	return $elm$core$List$concat(
		A2(
			$elm$core$List$filterMap,
			function (b) {
				var _v0 = b.action;
				if (_v0.$ === 'CardList') {
					var cards = _v0.a;
					return $elm$core$Maybe$Just(cards);
				} else {
					return $elm$core$Maybe$Nothing;
				}
			},
			detail.bullets));
};
var $author$project$Instances$applyDetailToInstances = F2(
	function (detail, state) {
		var _v0 = detail.action;
		if (_v0.$ === 'DrewAndPlayed') {
			var player = _v0.a.player;
			var position = _v0.a.position;
			if (position.$ === 'BenchSpot') {
				return A3(
					$elm$core$List$foldl,
					F2(
						function (card, s) {
							return A4($author$project$Instances$enterPlay, player, card, position, s);
						}),
					state,
					$author$project$Instances$detailCardList(detail));
			} else {
				return state;
			}
		} else {
			return A2($author$project$Instances$applyActionToInstances, detail.action, state);
		}
	});
var $author$project$Instances$applyEffectToInstances = F2(
	function (effect, state) {
		if (effect.$ === 'LeftPlay') {
			var player = effect.a;
			var iid = effect.b;
			return A3($author$project$Instances$retireInstance, player, iid, state);
		} else {
			return state;
		}
	});
var $author$project$Instances$applyGroupToInstances = F2(
	function (group, state) {
		var s1 = A2($author$project$Instances$applyActionToInstances, group.action, state);
		var s2 = A3(
			$elm$core$List$foldl,
			F2(
				function (detail, s) {
					return A3(
						$elm$core$List$foldl,
						F2(
							function (bullet, bs) {
								return A2($author$project$Instances$applyActionToInstances, bullet.action, bs);
							}),
						A2($author$project$Instances$applyDetailToInstances, detail, s),
						detail.bullets);
				}),
			s1,
			group.details);
		return A3($elm$core$List$foldl, $author$project$Instances$applyEffectToInstances, s2, group.effects);
	});
var $author$project$Action$ZBuried = {$: 'ZBuried'};
var $author$project$Action$ZPrizes = {$: 'ZPrizes'};
var $author$project$Main$pilesBuriedDelta = F4(
	function (red, player, delta, piles) {
		return _Utils_eq(player, red) ? _Utils_update(
			piles,
			{
				buriedRed: A2($elm$core$Basics$max, 0, piles.buriedRed + delta)
			}) : _Utils_update(
			piles,
			{
				buriedBlue: A2($elm$core$Basics$max, 0, piles.buriedBlue + delta)
			});
	});
var $author$project$Main$pilesDeckDelta = F4(
	function (red, player, delta, piles) {
		return _Utils_eq(player, red) ? _Utils_update(
			piles,
			{deckRed: piles.deckRed + delta}) : _Utils_update(
			piles,
			{deckBlue: piles.deckBlue + delta});
	});
var $author$project$Main$pilesDiscardDelta = F4(
	function (red, player, delta, piles) {
		return _Utils_eq(player, red) ? _Utils_update(
			piles,
			{discardRed: piles.discardRed + delta}) : _Utils_update(
			piles,
			{discardBlue: piles.discardBlue + delta});
	});
var $author$project$Main$pilesPrizeDelta = F4(
	function (red, player, delta, piles) {
		return _Utils_eq(player, red) ? _Utils_update(
			piles,
			{prizesRed: piles.prizesRed + delta}) : _Utils_update(
			piles,
			{prizesBlue: piles.prizesBlue + delta});
	});
var $author$project$Main$applyMoveToPiles = F3(
	function (red, m, piles) {
		var delta = function (zone) {
			return (_Utils_eq(m.to, zone) ? m.count : 0) - (_Utils_eq(m.from, zone) ? m.count : 0);
		};
		return A4(
			$author$project$Main$pilesBuriedDelta,
			red,
			m.player,
			delta($author$project$Action$ZBuried),
			A4(
				$author$project$Main$pilesPrizeDelta,
				red,
				m.player,
				delta($author$project$Action$ZPrizes),
				A4(
					$author$project$Main$pilesDiscardDelta,
					red,
					m.player,
					delta($author$project$Action$ZDiscard),
					A4(
						$author$project$Main$pilesDeckDelta,
						red,
						m.player,
						delta($author$project$Action$ZDeck),
						piles))));
	});
var $author$project$Main$applyGroupToPiles = F3(
	function (red, piles, group) {
		return A3(
			$elm$core$List$foldl,
			$author$project$Main$applyMoveToPiles(red),
			piles,
			group.moves);
	});
var $author$project$Action$ZStadium = {$: 'ZStadium'};
var $author$project$Main$applyGroupToStadium = F2(
	function (stadium, group) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (m, st) {
					if (_Utils_eq(m.to, $author$project$Action$ZStadium)) {
						var _v0 = _Utils_Tuple2(
							st,
							$elm$core$List$head(m.cards));
						_v0$2:
						while (true) {
							if (_v0.a.$ === 'Just') {
								if (_v0.b.$ === 'Just') {
									var current = _v0.a.a;
									var card = _v0.b.a;
									return (_Utils_eq(card.name, current.card.name) && ((!_Utils_eq(card.id, current.card.id)) && (!A2(
										$elm$core$List$any,
										function (c) {
											return _Utils_eq(c.id, card.id);
										},
										current.others)))) ? $elm$core$Maybe$Just(
										_Utils_update(
											current,
											{
												others: _Utils_ap(
													current.others,
													_List_fromArray(
														[card]))
											})) : $elm$core$Maybe$Just(
										{card: card, others: _List_Nil, player: m.player});
								} else {
									break _v0$2;
								}
							} else {
								if (_v0.b.$ === 'Just') {
									var _v1 = _v0.a;
									var card = _v0.b.a;
									return $elm$core$Maybe$Just(
										{card: card, others: _List_Nil, player: m.player});
								} else {
									break _v0$2;
								}
							}
						}
						return st;
					} else {
						if (_Utils_eq(m.from, $author$project$Action$ZStadium)) {
							var _v2 = _Utils_Tuple2(
								st,
								$elm$core$List$head(m.cards));
							if ((_v2.a.$ === 'Just') && (_v2.b.$ === 'Just')) {
								var current = _v2.a.a;
								var card = _v2.b.a;
								var _v3 = A2(
									$elm$core$List$filter,
									function (c) {
										return !_Utils_eq(c.id, card.id);
									},
									$author$project$Main$stadiumCards(current));
								if (!_v3.b) {
									return $elm$core$Maybe$Nothing;
								} else {
									var first = _v3.a;
									var rest = _v3.b;
									return (_Utils_cmp(
										$elm$core$List$length(rest) + 1,
										$elm$core$List$length(
											$author$project$Main$stadiumCards(current))) < 0) ? $elm$core$Maybe$Just(
										_Utils_update(
											current,
											{card: first, others: rest})) : st;
								}
							} else {
								return st;
							}
						} else {
							return st;
						}
					}
				}),
			stadium,
			group.moves);
	});
var $author$project$Main$breakdownText = function (b) {
	return A2(
		$elm$core$String$join,
		', ',
		_List_fromArray(
			[
				'deck ' + $elm$core$String$fromInt(b.deck),
				'prizes ' + $elm$core$String$fromInt(b.prizes),
				'hand ' + $elm$core$String$fromInt(b.hand),
				'active ' + $elm$core$String$fromInt(b.active),
				'bench ' + $elm$core$String$fromInt(b.bench),
				'attached ' + $elm$core$String$fromInt(b.attached),
				'discard ' + $elm$core$String$fromInt(b.discard),
				'stadium ' + $elm$core$String$fromInt(b.stadium),
				'buried ' + $elm$core$String$fromInt(b.buried)
			]));
};
var $author$project$Instances$instancesOf = F2(
	function (state, player) {
		return _Utils_ap(
			A2(
				$elm$core$Maybe$withDefault,
				_List_Nil,
				A2(
					$elm$core$Maybe$map,
					$elm$core$List$singleton,
					A2($elm$core$Dict$get, player, state.active))),
			A2($author$project$Instances$benchIds, state, player));
	});
var $author$project$Main$cardCounts = F2(
	function (players, known) {
		var side = F2(
			function (player, isRed) {
				var stadium = function () {
					var _v0 = known.stadiumCard;
					if (_v0.$ === 'Just') {
						var st = _v0.a;
						return _Utils_eq(
							_Utils_eq(st.player, players.red),
							isRed) ? $elm$core$List$length(
							$author$project$Main$stadiumCards(st)) : 0;
					} else {
						return 0;
					}
				}();
				var prizes = isRed ? known.piles.prizesRed : known.piles.prizesBlue;
				var hand = $elm$core$List$length(
					isRed ? known.hand.red : known.hand.blue);
				var discard = isRed ? known.piles.discardRed : known.piles.discardBlue;
				var deck = isRed ? known.piles.deckRed : known.piles.deckBlue;
				var buried = isRed ? known.piles.buriedRed : known.piles.buriedBlue;
				var bench = $elm$core$List$length(
					A2($author$project$Instances$benchSlots, known.instances, player));
				var attached = $elm$core$List$sum(
					A2(
						$elm$core$List$map,
						function (iid) {
							return $elm$core$List$length(
								A2($author$project$Main$lookupAttachments, known.attachments, iid));
						},
						A2($author$project$Instances$instancesOf, known.instances, player)));
				var active = _Utils_eq(
					A2($author$project$Instances$activeSlot, known.instances, player),
					$elm$core$Maybe$Nothing) ? 0 : 1;
				return {active: active, attached: attached, bench: bench, buried: buried, deck: deck, discard: discard, hand: hand, prizes: prizes, stadium: stadium, total: (((((((deck + prizes) + hand) + active) + bench) + attached) + discard) + stadium) + buried};
			});
		return {
			blue: A2(side, players.blue, false),
			red: A2(side, players.red, true)
		};
	});
var $author$project$Enrich$deckTopAfter = F2(
	function (before, group) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (action, tops) {
					switch (action.$) {
						case 'PutOnTop':
							var player = action.a.player;
							var card = action.a.card;
							return A3($elm$core$Dict$insert, player, card.id, tops);
						case 'DrewCount':
							var player = action.a.player;
							return A2($elm$core$Dict$remove, player, tops);
						case 'DrewCard':
							var player = action.a.player;
							return A2($elm$core$Dict$remove, player, tops);
						case 'Drew':
							var player = action.a.player;
							return A2($elm$core$Dict$remove, player, tops);
						case 'ShuffledDeck':
							var player = action.a.player;
							return A2($elm$core$Dict$remove, player, tops);
						case 'ShuffledInto':
							var player = action.a.player;
							return A2($elm$core$Dict$remove, player, tops);
						case 'DiscardedCard':
							var player = action.a.player;
							return A2($elm$core$Dict$remove, player, tops);
						default:
							return tops;
					}
				}),
			before,
			A2(
				$elm$core$List$cons,
				group.action,
				A2(
					$elm$core$List$map,
					function ($) {
						return $.action;
					},
					group.details)));
	});
var $author$project$Main$cardIsInHand = F4(
	function (red, player, cardId, hand) {
		var playerHand = _Utils_eq(player, red) ? hand.red : hand.blue;
		return A2(
			$elm$core$List$any,
			function (slot) {
				if (slot.$ === 'Just') {
					var c = slot.a;
					return _Utils_eq(c.id, cardId);
				} else {
					return false;
				}
			},
			playerHand);
	});
var $elm$core$Set$member = F2(
	function (key, _v0) {
		var dict = _v0.a;
		return A2($elm$core$Dict$member, key, dict);
	});
var $author$project$Main$enrichContext = F4(
	function (players, isSetup, groupChoices, known) {
		var red = players.red;
		var handOf = function (player) {
			return _Utils_eq(player, red) ? known.hand.red : known.hand.blue;
		};
		var discardOf = function (player) {
			return _Utils_eq(player, red) ? known.discard.red : known.discard.blue;
		};
		return {
			attachedCards: function (iid) {
				return A2(
					$elm$core$List$concatMap,
					function ($) {
						return $.items;
					},
					A2(
						$elm$core$List$filter,
						function (e) {
							return _Utils_eq(e.instanceId, iid);
						},
						known.attachments));
			},
			attachmentCount: F2(
				function (iid, cardName) {
					return $elm$core$List$length(
						A2(
							$elm$core$List$filter,
							function (c) {
								return _Utils_eq(c.name, cardName);
							},
							A2(
								$elm$core$List$concatMap,
								function ($) {
									return $.items;
								},
								A2(
									$elm$core$List$filter,
									function (e) {
										return _Utils_eq(e.instanceId, iid);
									},
									known.attachments))));
				}),
			damageOf: function (iid) {
				return A2(
					$elm$core$Maybe$withDefault,
					0,
					A2($elm$core$Dict$get, iid, known.damage));
			},
			deckTop: function (player) {
				return A2($elm$core$Dict$get, player, known.deckTop);
			},
			discardHas: F2(
				function (player, cardId) {
					return A2(
						$elm$core$List$any,
						function (c) {
							return _Utils_eq(c.id, cardId);
						},
						discardOf(player));
				}),
			groupChoices: groupChoices,
			handHas: F2(
				function (player, cardId) {
					return A4($author$project$Main$cardIsInHand, red, player, cardId, known.hand);
				}),
			handIdByName: F2(
				function (player, name) {
					return A2(
						$elm$core$Maybe$map,
						function ($) {
							return $.id;
						},
						$elm$core$List$head(
							A2(
								$elm$core$List$filter,
								function (c) {
									return _Utils_eq(c.name, name) && (!_Utils_eq(c.id, c.name));
								},
								A2(
									$elm$core$List$filterMap,
									$elm$core$Basics$identity,
									handOf(player)))));
				}),
			handSize: function (player) {
				return $elm$core$List$length(
					handOf(player));
			},
			instances: known.instances,
			isPreEvo: function (cardId) {
				return A2($elm$core$Set$member, cardId, known.preEvo);
			},
			isSetup: isSetup,
			players: players,
			stadiumName: known.stadium
		};
	});
var $author$project$Action$LeftPlay = F2(
	function (a, b) {
		return {$: 'LeftPlay', a: a, b: b};
	});
var $author$project$Action$ZActive = {$: 'ZActive'};
var $author$project$Action$ZBench = {$: 'ZBench'};
var $author$project$Enrich$setRoleInstance = F3(
	function (role, iid, action) {
		var set = function (ref) {
			return _Utils_update(
				ref,
				{
					instance: $elm$core$Maybe$Just(iid)
				});
		};
		var _v0 = _Utils_Tuple2(role, action);
		_v0$15:
		while (true) {
			switch (_v0.a) {
				case 1:
					switch (_v0.b.$) {
						case 'UsedAttack':
							var u = _v0.b.a;
							return $author$project$Action$UsedAttack(
								_Utils_update(
									u,
									{
										target: A2(
											$elm$core$Maybe$map,
											function (t) {
												return _Utils_update(
													t,
													{
														defender: set(t.defender)
													});
											},
											u.target)
									}));
						case 'MovedDamageCounters':
							var d = _v0.b.a;
							return $author$project$Action$MovedDamageCounters(
								_Utils_update(
									d,
									{
										to: set(d.to)
									}));
						default:
							break _v0$15;
					}
				case 0:
					switch (_v0.b.$) {
						case 'Attached':
							var a = _v0.b.a;
							return $author$project$Action$Attached(
								_Utils_update(
									a,
									{
										target: set(a.target)
									}));
						case 'Evolved':
							var e = _v0.b.a;
							return $author$project$Action$Evolved(
								_Utils_update(
									e,
									{
										instance: $elm$core$Maybe$Just(iid)
									}));
						case 'Devolved':
							var d = _v0.b.a;
							return $author$project$Action$Devolved(
								_Utils_update(
									d,
									{
										instance: $elm$core$Maybe$Just(iid)
									}));
						case 'KnockedOut':
							var k = _v0.b.a;
							return $author$project$Action$KnockedOut(
								{
									pokemon: set(k.pokemon)
								});
						case 'TookDamage':
							var d = _v0.b.a;
							return $author$project$Action$TookDamage(
								_Utils_update(
									d,
									{
										pokemon: set(d.pokemon)
									}));
						case 'PoisonCheckupDamage':
							var d = _v0.b.a;
							return $author$project$Action$PoisonCheckupDamage(
								_Utils_update(
									d,
									{
										pokemon: set(d.pokemon)
									}));
						case 'HealedDamage':
							var d = _v0.b.a;
							return $author$project$Action$HealedDamage(
								_Utils_update(
									d,
									{
										pokemon: set(d.pokemon)
									}));
						case 'PlacedDamageCounters':
							var d = _v0.b.a;
							return $author$project$Action$PlacedDamageCounters(
								_Utils_update(
									d,
									{
										pokemon: set(d.pokemon)
									}));
						case 'MovedDamageCounters':
							var d = _v0.b.a;
							return $author$project$Action$MovedDamageCounters(
								_Utils_update(
									d,
									{
										from: set(d.from)
									}));
						case 'MovedToActive':
							var m = _v0.b.a;
							return $author$project$Action$MovedToActive(
								{
									pokemon: set(m.pokemon)
								});
						case 'Switched':
							var sw = _v0.b.a;
							return $author$project$Action$Switched(
								_Utils_update(
									sw,
									{
										fromInstance: $elm$core$Maybe$Just(iid)
									}));
						case 'CardDiscardedFrom':
							var d = _v0.b.a;
							return $author$project$Action$CardDiscardedFrom(
								_Utils_update(
									d,
									{
										pokemon: set(d.pokemon)
									}));
						case 'NCardsDiscardedFrom':
							var d = _v0.b.a;
							return $author$project$Action$NCardsDiscardedFrom(
								_Utils_update(
									d,
									{
										pokemon: set(d.pokemon)
									}));
						default:
							break _v0$15;
					}
				default:
					break _v0$15;
			}
		}
		return action;
	});
var $author$project$Enrich$applyChoices = F2(
	function (ctx, group) {
		var inPlay = function (iid) {
			return A2(
				$elm$core$List$member,
				iid,
				A2($author$project$Instances$instancesOf, ctx.instances, ctx.players.red)) || A2(
				$elm$core$List$member,
				iid,
				A2($author$project$Instances$instancesOf, ctx.instances, ctx.players.blue));
		};
		var choices = ctx.groupChoices;
		var applyAt = F2(
			function (line, action) {
				return A3(
					$elm$core$Dict$foldl,
					F3(
						function (_v0, iid, acc) {
							var l = _v0.a;
							var role = _v0.b;
							return (_Utils_eq(l, line) && inPlay(iid)) ? A3($author$project$Enrich$setRoleInstance, role, iid, acc) : acc;
						}),
					action,
					choices);
			});
		return _Utils_update(
			group,
			{
				action: A2(applyAt, 0, group.action),
				details: A2(
					$elm$core$List$indexedMap,
					F2(
						function (i, d) {
							return _Utils_update(
								d,
								{
									action: A2(applyAt, i + 1, d.action)
								});
						}),
					group.details)
			});
	});
var $author$project$Enrich$instancesOf = F2(
	function (state, player) {
		return $elm$core$List$sort(
			A2($author$project$Instances$instancesOf, state, player));
	});
var $author$project$Enrich$attachHolders = F6(
	function (ctx, fromActive, taken, player, item, receiving) {
		var left = function (iid) {
			return A2(ctx.attachmentCount, iid, item.name) - A2(
				$elm$core$Maybe$withDefault,
				0,
				A2(
					$elm$core$Dict$get,
					_Utils_Tuple2(iid, item.name),
					taken));
		};
		var holders = A2(
			$elm$core$List$filter,
			function (iid) {
				return (!_Utils_eq(
					$elm$core$Maybe$Just(iid),
					receiving)) && (left(iid) > 0);
			},
			A2($author$project$Enrich$instancesOf, ctx.instances, player));
		var activeInstance = A2(
			$elm$core$Maybe$map,
			function ($) {
				return $.instance;
			},
			A2($author$project$Instances$activeSlot, ctx.instances, player));
		return fromActive ? _Utils_ap(
			A2(
				$elm$core$List$filter,
				function (iid) {
					return _Utils_eq(
						$elm$core$Maybe$Just(iid),
						activeInstance);
				},
				holders),
			A2(
				$elm$core$List$filter,
				function (iid) {
					return !_Utils_eq(
						$elm$core$Maybe$Just(iid),
						activeInstance);
				},
				holders)) : holders;
	});
var $author$project$Instances$cardIs = F3(
	function (state, cardId, iid) {
		return A2(
			$elm$core$Maybe$withDefault,
			false,
			A2(
				$elm$core$Maybe$map,
				function (c) {
					return _Utils_eq(c.id, cardId);
				},
				A2($elm$core$Dict$get, iid, state.cards)));
	});
var $author$project$Instances$activeOf = F3(
	function (state, player, cardId) {
		return A2(
			$elm$core$Maybe$andThen,
			function (iid) {
				return A3($author$project$Instances$cardIs, state, cardId, iid) ? $elm$core$Maybe$Just(iid) : $elm$core$Maybe$Nothing;
			},
			A2($elm$core$Dict$get, player, state.active));
	});
var $author$project$Instances$benchOf = F3(
	function (state, player, cardId) {
		return A2(
			$elm$core$List$filter,
			A2($author$project$Instances$cardIs, state, cardId),
			A2($author$project$Instances$benchIds, state, player));
	});
var $author$project$Enrich$copiesInPlay = F3(
	function (ctx, player, cardId) {
		return $elm$core$List$length(
			A2(
				$elm$core$List$filterMap,
				$elm$core$Basics$identity,
				_List_fromArray(
					[
						A3($author$project$Instances$activeOf, ctx.instances, player, cardId)
					]))) + $elm$core$List$length(
			A3($author$project$Instances$benchOf, ctx.instances, player, cardId));
	});
var $author$project$Enrich$isActiveAttachGroup = $author$project$Enrich$has($author$project$CardKnowledge$AttachesFromActive);
var $author$project$Enrich$isBoardAttachGroup = function (group) {
	return A2($author$project$Enrich$has, $author$project$CardKnowledge$AttachesFromBoard, group) || A2($author$project$Enrich$has, $author$project$CardKnowledge$AttachesFromActive, group);
};
var $author$project$Enrich$orElse = F2(
	function (fallback, primary) {
		if (primary.$ === 'Just') {
			return primary;
		} else {
			return fallback;
		}
	});
var $author$project$Enrich$attachSourceRun = F3(
	function (ctx, choices, group) {
		if (!$author$project$Enrich$isBoardAttachGroup(group)) {
			return _List_Nil;
		} else {
			var step = F2(
				function (_v2, _v3) {
					var line = _v2.a;
					var detail = _v2.b;
					var taken = _v3.a;
					var steps = _v3.b;
					var _v0 = detail.action;
					if (_v0.$ === 'Attached') {
						var player = _v0.a.player;
						var item = _v0.a.item;
						var target = _v0.a.target;
						var receiver = (A3($author$project$Enrich$copiesInPlay, ctx, target.player, target.card.id) === 1) ? target.instance : $elm$core$Maybe$Nothing;
						var holders = A6(
							$author$project$Enrich$attachHolders,
							ctx,
							$author$project$Enrich$isActiveAttachGroup(group),
							taken,
							player,
							item,
							target.instance);
						var chosen = A2(
							$elm$core$Maybe$andThen,
							function (iid) {
								return A2($elm$core$List$member, iid, holders) ? $elm$core$Maybe$Just(iid) : $elm$core$Maybe$Nothing;
							},
							A2(
								$elm$core$Dict$get,
								_Utils_Tuple2(line, 1),
								choices));
						var source = A2(
							$author$project$Enrich$orElse,
							$elm$core$List$head(holders),
							chosen);
						var taken2 = function () {
							if (source.$ === 'Just') {
								var iid = source.a;
								return A3(
									$elm$core$Dict$insert,
									_Utils_Tuple2(iid, item.name),
									A2(
										$elm$core$Maybe$withDefault,
										0,
										A2(
											$elm$core$Dict$get,
											_Utils_Tuple2(iid, item.name),
											taken)) + 1,
									taken);
							} else {
								return taken;
							}
						}();
						var allHolders = A6(
							$author$project$Enrich$attachHolders,
							ctx,
							$author$project$Enrich$isActiveAttachGroup(group),
							taken,
							player,
							item,
							$elm$core$Maybe$Nothing);
						return _Utils_Tuple2(
							taken2,
							_Utils_ap(
								steps,
								_List_fromArray(
									[
										{allHolders: allHolders, holders: holders, item: item, line: line, player: player, receiver: receiver, source: source}
									])));
					} else {
						return _Utils_Tuple2(taken, steps);
					}
				});
			return A3(
				$elm$core$List$foldl,
				step,
				_Utils_Tuple2($elm$core$Dict$empty, _List_Nil),
				A2(
					$elm$core$List$indexedMap,
					F2(
						function (i, d) {
							return _Utils_Tuple2(i + 1, d);
						}),
					group.details)).b;
		}
	});
var $author$project$Enrich$attachSourceChoices = F2(
	function (ctx, group) {
		var state = ctx.instances;
		var slotText = F2(
			function (player, iid) {
				return (_Utils_eq(
					$elm$core$Maybe$Just(iid),
					A2(
						$elm$core$Maybe$map,
						function ($) {
							return $.instance;
						},
						A2($author$project$Instances$activeSlot, state, player))) ? 'Active' : ('Bench ' + $elm$core$String$fromInt(
					1 + A2(
						$elm$core$Maybe$withDefault,
						0,
						A2(
							$elm$core$Maybe$map,
							$elm$core$Tuple$first,
							$elm$core$List$head(
								A2(
									$elm$core$List$filter,
									function (_v3) {
										var i = _v3.b;
										return _Utils_eq(i, iid);
									},
									A2(
										$elm$core$List$indexedMap,
										$elm$core$Tuple$pair,
										A2($author$project$Instances$benchIds, state, player))))))))) + (' · ' + A2(
					$elm$core$Maybe$withDefault,
					'?',
					A2(
						$elm$core$Maybe$map,
						function ($) {
							return $.name;
						},
						A2($author$project$Instances$cardOf, state, iid))));
			});
		var signature = F2(
			function (player, iid) {
				return _Utils_Tuple2(
					A2(
						$elm$core$Maybe$map,
						function ($) {
							return $.id;
						},
						A2($author$project$Instances$cardOf, state, iid)),
					_Utils_Tuple2(
						_Utils_eq(
							$elm$core$Maybe$Just(iid),
							A2(
								$elm$core$Maybe$map,
								function ($) {
									return $.instance;
								},
								A2($author$project$Instances$activeSlot, state, player))),
						_Utils_Tuple2(
							$elm$core$List$sort(
								A2(
									$elm$core$List$map,
									function ($) {
										return $.id;
									},
									ctx.attachedCards(iid))),
							ctx.damageOf(iid))));
			});
		var guessed = $elm$core$Dict$fromList(
			A2(
				$elm$core$List$map,
				function (st) {
					return _Utils_Tuple2(st.line, st.source);
				},
				A3($author$project$Enrich$attachSourceRun, ctx, $elm$core$Dict$empty, group)));
		var distinct = F2(
			function (player, holders) {
				return A3(
					$elm$core$List$foldl,
					F2(
						function (iid, acc) {
							return A2(
								$elm$core$List$any,
								function (kept) {
									return _Utils_eq(
										A2(signature, player, kept),
										A2(signature, player, iid));
								},
								acc) ? acc : _Utils_ap(
								acc,
								_List_fromArray(
									[iid]));
						}),
					_List_Nil,
					holders);
			});
		var activeHolder = function (st) {
			return A2(
				$elm$core$Maybe$andThen,
				function (iid) {
					return A2($elm$core$List$member, iid, st.allHolders) ? $elm$core$Maybe$Just(iid) : $elm$core$Maybe$Nothing;
				},
				A2(
					$elm$core$Maybe$map,
					function ($) {
						return $.instance;
					},
					A2($author$project$Instances$activeSlot, state, st.player)));
		};
		return A2(
			$elm$core$List$filterMap,
			function (st) {
				var fromOthers = function (holders) {
					return A2(
						$elm$core$List$filter,
						function (iid) {
							return !_Utils_eq(
								$elm$core$Maybe$Just(iid),
								st.receiver);
						},
						holders);
				};
				var offered = function () {
					var _v2 = activeHolder(st);
					if (_v2.$ === 'Just') {
						var active = _v2.a;
						return $author$project$Enrich$isActiveAttachGroup(group) ? _List_fromArray(
							[active]) : fromOthers(st.allHolders);
					} else {
						return fromOthers(st.allHolders);
					}
				}();
				var _v0 = _Utils_Tuple2(
					A2(distinct, st.player, offered),
					st.source);
				if ((_v0.a.b && _v0.a.b.b) && (_v0.b.$ === 'Just')) {
					var options = _v0.a;
					var _v1 = options.b;
					var chosen = _v0.b.a;
					return $elm$core$Maybe$Just(
						{
							candidates: A2(
								$elm$core$List$map,
								function (iid) {
									return {
										attached: $elm$core$List$length(
											ctx.attachedCards(iid)),
										instance: iid,
										slot: A2(slotText, st.player, iid)
									};
								},
								options),
							card: st.item,
							chosen: chosen,
							decided: A2(
								$elm$core$Dict$member,
								_Utils_Tuple2(st.line, 1),
								ctx.groupChoices),
							guess: A2(
								$elm$core$Maybe$withDefault,
								chosen,
								A2(
									$elm$core$Maybe$andThen,
									$elm$core$Basics$identity,
									A2($elm$core$Dict$get, st.line, guessed))),
							label: 'Moved ' + (st.item.name + ' from which Pokémon?'),
							line: st.line,
							player: st.player,
							role: 1
						});
				} else {
					return $elm$core$Maybe$Nothing;
				}
			},
			A3($author$project$Enrich$attachSourceRun, ctx, ctx.groupChoices, group));
	});
var $author$project$Enrich$removeOne = F2(
	function (card, list) {
		if (!list.b) {
			return $elm$core$Maybe$Nothing;
		} else {
			var x = list.a;
			var rest = list.b;
			return _Utils_eq(x.name, card.name) ? $elm$core$Maybe$Just(rest) : A2(
				$elm$core$Maybe$map,
				function (r) {
					return A2($elm$core$List$cons, x, r);
				},
				A2($author$project$Enrich$removeOne, card, rest));
		}
	});
var $author$project$Enrich$subsetOf = F2(
	function (small, big) {
		subsetOf:
		while (true) {
			if (!small.b) {
				return true;
			} else {
				var c = small.a;
				var rest = small.b;
				var _v1 = A2($author$project$Enrich$removeOne, c, big);
				if (_v1.$ === 'Just') {
					var remaining = _v1.a;
					var $temp$small = rest,
						$temp$big = remaining;
					small = $temp$small;
					big = $temp$big;
					continue subsetOf;
				} else {
					return false;
				}
			}
		}
	});
var $author$project$Enrich$fittingKnockOut = F4(
	function (attachedOf, underOf, listed, copies) {
		var covered = function (iid) {
			return A2(
				$author$project$Enrich$subsetOf,
				attachedOf(iid),
				listed);
		};
		var exact = function (iid) {
			return covered(iid) && A2(
				$author$project$Enrich$subsetOf,
				listed,
				_Utils_ap(
					attachedOf(iid),
					underOf(iid)));
		};
		var _v0 = A2($elm$core$List$filter, exact, copies);
		if (_v0.b) {
			var matching = _v0;
			return matching;
		} else {
			var _v1 = A2($elm$core$List$filter, covered, copies);
			if (_v1.b) {
				var matching = _v1;
				return matching;
			} else {
				return copies;
			}
		}
	});
var $author$project$Enrich$roleInstance = F2(
	function (role, action) {
		var _v0 = _Utils_Tuple2(role, action);
		_v0$15:
		while (true) {
			switch (_v0.a) {
				case 1:
					switch (_v0.b.$) {
						case 'UsedAttack':
							var u = _v0.b.a;
							return A2(
								$elm$core$Maybe$andThen,
								function (t) {
									return t.defender.instance;
								},
								u.target);
						case 'MovedDamageCounters':
							var d = _v0.b.a;
							return d.to.instance;
						default:
							break _v0$15;
					}
				case 0:
					switch (_v0.b.$) {
						case 'Attached':
							var a = _v0.b.a;
							return a.target.instance;
						case 'Evolved':
							var e = _v0.b.a;
							return e.instance;
						case 'Devolved':
							var d = _v0.b.a;
							return d.instance;
						case 'KnockedOut':
							var k = _v0.b.a;
							return k.pokemon.instance;
						case 'TookDamage':
							var d = _v0.b.a;
							return d.pokemon.instance;
						case 'PoisonCheckupDamage':
							var d = _v0.b.a;
							return d.pokemon.instance;
						case 'HealedDamage':
							var d = _v0.b.a;
							return d.pokemon.instance;
						case 'PlacedDamageCounters':
							var d = _v0.b.a;
							return d.pokemon.instance;
						case 'MovedDamageCounters':
							var d = _v0.b.a;
							return d.from.instance;
						case 'MovedToActive':
							var m = _v0.b.a;
							return m.pokemon.instance;
						case 'Switched':
							var sw = _v0.b.a;
							return sw.fromInstance;
						case 'CardDiscardedFrom':
							var d = _v0.b.a;
							return d.pokemon.instance;
						case 'NCardsDiscardedFrom':
							var d = _v0.b.a;
							return d.pokemon.instance;
						default:
							break _v0$15;
					}
				default:
					break _v0$15;
			}
		}
		return $elm$core$Maybe$Nothing;
	});
var $author$project$Enrich$choicePoint = F7(
	function (ctx, line, now, post, guessAction, finalAction, info) {
		var state = function () {
			var _v16 = info.kind;
			if (_v16.$ === 'AtLine') {
				return now;
			} else {
				return post;
			}
		}();
		var notJustMoved = function (copies_) {
			var _v14 = _Utils_Tuple2(
				info.notJustMoved,
				A2(
					$elm$core$Dict$get,
					_Utils_Tuple2(info.player, info.card.id),
					state.lastMoved));
			if (_v14.a && (_v14.b.$ === 'Just')) {
				var moved = _v14.b.a;
				var _v15 = A2(
					$elm$core$List$filter,
					function (iid) {
						return !_Utils_eq(iid, moved);
					},
					copies_);
				if (!_v15.b) {
					return copies_;
				} else {
					var others = _v15;
					return others;
				}
			} else {
				return copies_;
			}
		};
		var holdsAny = function (iid) {
			return A2(
				$elm$core$List$any,
				function (c) {
					return A2(
						$elm$core$List$any,
						function (a) {
							return _Utils_eq(a.name, c.name);
						},
						ctx.attachedCards(iid)) || A2(
						$elm$core$List$any,
						function (p) {
							return _Utils_eq(p.id, c.id);
						},
						A2($author$project$Instances$preEvolutions, state, iid));
				},
				info.mustHold);
		};
		var holdsAll = function (iid) {
			return A2(
				$author$project$Enrich$subsetOf,
				info.mustHold,
				_Utils_ap(
					ctx.attachedCards(iid),
					A2($author$project$Instances$preEvolutions, state, iid)));
		};
		var decided = A2(
			$elm$core$Dict$member,
			_Utils_Tuple2(line, info.role),
			ctx.groupChoices);
		var benchIds = A2($author$project$Instances$benchIds, state, info.player);
		var activeId = A3($author$project$Instances$activeOf, state, info.player, info.card.id);
		var positioned = function () {
			var _v13 = info.where_;
			switch (_v13.$) {
				case 'Anywhere':
					return _Utils_ap(
						A2(
							$elm$core$List$filterMap,
							$elm$core$Basics$identity,
							_List_fromArray(
								[activeId])),
						A3($author$project$Instances$benchOf, state, info.player, info.card.id));
				case 'ActiveOnly':
					return A2(
						$elm$core$List$filterMap,
						$elm$core$Basics$identity,
						_List_fromArray(
							[activeId]));
				default:
					return A3($author$project$Instances$benchOf, state, info.player, info.card.id);
			}
		}();
		var holdingCopies = function () {
			if ($elm$core$List$isEmpty(info.mustHold)) {
				return positioned;
			} else {
				var _v11 = A2($elm$core$List$filter, holdsAll, positioned);
				if (_v11.b) {
					var fitting = _v11;
					return fitting;
				} else {
					var _v12 = A2($elm$core$List$filter, holdsAny, positioned);
					if (!_v12.b) {
						return positioned;
					} else {
						var fitting = _v12;
						return fitting;
					}
				}
			}
		}();
		var damaged = function () {
			if (info.minDamage <= 0) {
				return holdingCopies;
			} else {
				var _v10 = A2(
					$elm$core$List$filter,
					function (iid) {
						return _Utils_cmp(
							ctx.damageOf(iid),
							info.minDamage) > -1;
					},
					holdingCopies);
				if (!_v10.b) {
					return holdingCopies;
				} else {
					var enough = _v10;
					return enough;
				}
			}
		}();
		var devolvable = function () {
			var _v8 = info.devolvesTo;
			if (_v8.$ === 'Nothing') {
				return damaged;
			} else {
				var toCard = _v8.a;
				var _v9 = A2(
					$elm$core$List$filter,
					function (iid) {
						return _Utils_eq(
							A2(
								$elm$core$Maybe$map,
								function ($) {
									return $.id;
								},
								$elm$core$List$head(
									A2($author$project$Instances$preEvolutions, state, iid))),
							$elm$core$Maybe$Just(toCard.id));
					},
					damaged);
				if (!_v9.b) {
					return damaged;
				} else {
					var matching = _v9;
					return matching;
				}
			}
		}();
		var notExcluded = notJustMoved(
			function () {
				var _v7 = info.exclude;
				if (_v7.$ === 'Nothing') {
					return devolvable;
				} else {
					var other = _v7.a;
					return A2(
						$elm$core$List$filter,
						function (iid) {
							return !_Utils_eq(iid, other);
						},
						devolvable);
				}
			}());
		var copies = function () {
			var _v6 = info.coveredBy;
			if (_v6.$ === 'Nothing') {
				return notExcluded;
			} else {
				var listedCards_ = _v6.a;
				return A4(
					$author$project$Enrich$fittingKnockOut,
					ctx.attachedCards,
					$author$project$Instances$preEvolutions(state),
					listedCards_,
					holdingCopies);
			}
		}();
		var slotOf = function (iid) {
			return _Utils_eq(
				$elm$core$Maybe$Just(iid),
				activeId) ? 'Active' : ('Bench ' + $elm$core$String$fromInt(
				1 + A2(
					$elm$core$Maybe$withDefault,
					0,
					A2(
						$elm$core$Maybe$map,
						$elm$core$Tuple$first,
						$elm$core$List$head(
							A2(
								$elm$core$List$filter,
								function (_v5) {
									var i = _v5.b;
									return _Utils_eq(i, iid);
								},
								A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, benchIds)))))));
		};
		var _v0 = _Utils_Tuple2(
			copies,
			A2($author$project$Enrich$roleInstance, info.role, finalAction));
		if ((_v0.a.b && _v0.a.b.b) && (_v0.b.$ === 'Just')) {
			var _v1 = _v0.a;
			var _v2 = _v1.b;
			var chosen = _v0.b.a;
			var signature = function (iid) {
				return _Utils_Tuple2(
					_Utils_eq(
						iid,
						A2($elm$core$Maybe$withDefault, -1, activeId)),
					_Utils_Tuple3(
						A2(
							$elm$core$List$map,
							function ($) {
								return $.name;
							},
							A2($author$project$Instances$preEvolutions, state, iid)),
						$elm$core$List$sort(
							A2(
								$elm$core$List$map,
								function ($) {
									return $.name;
								},
								ctx.attachedCards(iid))),
						ctx.damageOf(iid)));
			};
			var guess = A2(
				$elm$core$Maybe$withDefault,
				chosen,
				A2($author$project$Enrich$roleInstance, info.role, guessAction));
			var distinct = A3(
				$elm$core$List$foldl,
				F2(
					function (iid, acc) {
						return A2(
							$elm$core$List$any,
							function (kept) {
								return _Utils_eq(
									signature(kept),
									signature(iid));
							},
							acc) ? ((_Utils_eq(iid, chosen) || _Utils_eq(iid, guess)) ? A2(
							$elm$core$List$map,
							function (kept) {
								return _Utils_eq(
									signature(kept),
									signature(iid)) ? iid : kept;
							},
							acc) : acc) : _Utils_ap(
							acc,
							_List_fromArray(
								[iid]));
					}),
				_List_Nil,
				copies);
			if (distinct.b && distinct.b.b) {
				var _v4 = distinct.b;
				return $elm$core$Maybe$Just(
					{
						candidates: A2(
							$elm$core$List$map,
							function (iid) {
								return {
									attached: $elm$core$List$length(
										ctx.attachedCards(iid)),
									instance: iid,
									slot: slotOf(iid)
								};
							},
							distinct),
						card: info.card,
						chosen: chosen,
						decided: decided,
						guess: guess,
						label: 'Which ' + (info.card.name + '?'),
						line: line,
						player: info.player,
						role: info.role
					});
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	});
var $author$project$Enrich$ActiveOnly = {$: 'ActiveOnly'};
var $author$project$Enrich$Anywhere = {$: 'Anywhere'};
var $author$project$Enrich$BenchOnly = {$: 'BenchOnly'};
var $author$project$Enrich$countersWhereOf = function (group) {
	return A2($author$project$Enrich$has, $author$project$CardKnowledge$CountersOnActive, group) ? $author$project$Enrich$ActiveOnly : (A2($author$project$Enrich$has, $author$project$CardKnowledge$CountersOnBench, group) ? $author$project$Enrich$BenchOnly : $author$project$Enrich$Anywhere);
};
var $author$project$Enrich$defenderOwnerOf = function (action) {
	if (action.$ === 'UsedAttack') {
		var target = action.a.target;
		return A2(
			$elm$core$Maybe$map,
			function (t) {
				return t.defender.player;
			},
			target);
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Enrich$isOwnDiscard = F3(
	function (topAction, lineAction, info) {
		var sameAs = F2(
			function (player, card) {
				return _Utils_eq(player, info.player) && _Utils_eq(card.id, info.card.id);
			});
		var isDiscard = function () {
			switch (lineAction.$) {
				case 'CardDiscardedFrom':
					return true;
				case 'NCardsDiscardedFrom':
					return true;
				default:
					return false;
			}
		}();
		return isDiscard && function () {
			switch (topAction.$) {
				case 'KnockedOut':
					var pokemon = topAction.a.pokemon;
					return A2(sameAs, pokemon.player, pokemon.card);
				case 'Retreated':
					var player = topAction.a.player;
					var card = topAction.a.card;
					return A2(sameAs, player, card);
				default:
					return false;
			}
		}();
	});
var $author$project$Enrich$listedCards = function (detail) {
	return A2(
		$elm$core$List$concatMap,
		function (b) {
			return A2(
				$elm$core$List$filterMap,
				$author$project$Action$parseCardRef,
				A2($elm$core$String$split, ', ', b.raw));
		},
		detail.bullets);
};
var $author$project$Enrich$listedInGroup = function (group) {
	return _Utils_ap(
		A2(
			$elm$core$List$concatMap,
			function (d) {
				var _v0 = d.action;
				switch (_v0.$) {
					case 'CardDiscardedFrom':
						var card = _v0.a.card;
						return _List_fromArray(
							[card]);
					case 'NCardsDiscardedFrom':
						return $author$project$Enrich$listedCards(d);
					default:
						return _List_Nil;
				}
			},
			group.details),
		function () {
			var _v1 = group.action;
			if (_v1.$ === 'CardDiscardedFrom') {
				var card = _v1.a.card;
				return _List_fromArray(
					[card]);
			} else {
				return _List_Nil;
			}
		}());
};
var $author$project$Enrich$notOnItsHolder = F4(
	function (soleHolders, line, action, info) {
		var _v0 = _Utils_Tuple2(action, info.role);
		if ((_v0.a.$ === 'Attached') && (!_v0.b)) {
			var _v1 = A2($elm$core$Dict$get, line, soleHolders);
			if (_v1.$ === 'Just') {
				var holder = _v1.a;
				return _Utils_update(
					info,
					{
						exclude: $elm$core$Maybe$Just(holder)
					});
			} else {
				return info;
			}
		} else {
			return info;
		}
	});
var $author$project$Enrich$AfterGroup = {$: 'AfterGroup'};
var $author$project$Enrich$AtLine = {$: 'AtLine'};
var $author$project$Enrich$roleInfos = F5(
	function (defenderOwner, countersAt, groupListed, listed, action) {
		var positional = function (position) {
			switch (position.$) {
				case 'ActiveSpot':
					return $author$project$Enrich$ActiveOnly;
				case 'BenchSpot':
					return $author$project$Enrich$BenchOnly;
				default:
					return $author$project$Enrich$Anywhere;
			}
		};
		var info = F4(
			function (role, ref, kind, where__) {
				return {card: ref.card, coveredBy: $elm$core$Maybe$Nothing, devolvesTo: $elm$core$Maybe$Nothing, exclude: $elm$core$Maybe$Nothing, kind: kind, minDamage: 0, mustHold: _List_Nil, notJustMoved: false, player: ref.player, role: role, where_: where__};
			});
		var holding = F2(
			function (cards, i) {
				return _Utils_update(
					i,
					{mustHold: cards});
			});
		switch (action.$) {
			case 'Attached':
				var a = action.a;
				return _List_fromArray(
					[
						A4(
						info,
						0,
						a.target,
						$author$project$Enrich$AfterGroup,
						positional(a.position))
					]);
			case 'Evolved':
				var e = action.a;
				return _List_fromArray(
					[
						A4(
						info,
						0,
						{card: e.from, instance: $elm$core$Maybe$Nothing, player: e.player},
						$author$project$Enrich$AtLine,
						positional(e.position))
					]);
			case 'Devolved':
				var d = action.a;
				return _List_fromArray(
					[
						function (i) {
						return _Utils_update(
							i,
							{
								devolvesTo: $elm$core$Maybe$Just(d.to)
							});
					}(
						A4(
							info,
							0,
							{card: d.from, instance: $elm$core$Maybe$Nothing, player: d.owner},
							$author$project$Enrich$AtLine,
							positional(d.position)))
					]);
			case 'UsedAttack':
				var u = action.a;
				var _v1 = u.target;
				if (_v1.$ === 'Just') {
					var t = _v1.a;
					return _List_fromArray(
						[
							A4(info, 1, t.defender, $author$project$Enrich$AfterGroup, $author$project$Enrich$ActiveOnly)
						]);
				} else {
					return _List_Nil;
				}
			case 'KnockedOut':
				var k = action.a;
				return _List_fromArray(
					[
						function (i) {
						return _Utils_update(
							i,
							{
								coveredBy: $elm$core$Maybe$Just(groupListed)
							});
					}(
						A4(info, 0, k.pokemon, $author$project$Enrich$AtLine, $author$project$Enrich$Anywhere))
					]);
			case 'TookDamage':
				var d = action.a;
				return _List_fromArray(
					[
						A4(
						info,
						0,
						d.pokemon,
						$author$project$Enrich$AfterGroup,
						_Utils_eq(
							defenderOwner,
							$elm$core$Maybe$Just(d.pokemon.player)) ? $author$project$Enrich$BenchOnly : $author$project$Enrich$Anywhere)
					]);
			case 'PoisonCheckupDamage':
				var d = action.a;
				return _List_fromArray(
					[
						A4(info, 0, d.pokemon, $author$project$Enrich$AfterGroup, $author$project$Enrich$ActiveOnly)
					]);
			case 'HealedDamage':
				var d = action.a;
				return _List_fromArray(
					[
						A4(info, 0, d.pokemon, $author$project$Enrich$AfterGroup, $author$project$Enrich$Anywhere)
					]);
			case 'PlacedDamageCounters':
				var d = action.a;
				return _List_fromArray(
					[
						A4(info, 0, d.pokemon, $author$project$Enrich$AfterGroup, countersAt)
					]);
			case 'MovedDamageCounters':
				var d = action.a;
				return _List_fromArray(
					[
						function (i) {
						return _Utils_update(
							i,
							{minDamage: d.count * 10});
					}(
						A4(info, 0, d.from, $author$project$Enrich$AfterGroup, $author$project$Enrich$Anywhere)),
						function (i) {
						return _Utils_update(
							i,
							{exclude: d.from.instance});
					}(
						A4(info, 1, d.to, $author$project$Enrich$AfterGroup, $author$project$Enrich$Anywhere))
					]);
			case 'MovedToActive':
				var m = action.a;
				return _List_fromArray(
					[
						function (i) {
						return _Utils_update(
							i,
							{notJustMoved: true});
					}(
						A4(info, 0, m.pokemon, $author$project$Enrich$AtLine, $author$project$Enrich$BenchOnly))
					]);
			case 'Switched':
				var sw = action.a;
				return _List_fromArray(
					[
						function (i) {
						return _Utils_update(
							i,
							{notJustMoved: true});
					}(
						A4(
							info,
							0,
							{card: sw.from, instance: $elm$core$Maybe$Nothing, player: sw.player},
							$author$project$Enrich$AtLine,
							$author$project$Enrich$BenchOnly))
					]);
			case 'CardDiscardedFrom':
				var d = action.a;
				return _List_fromArray(
					[
						A2(
						holding,
						_List_fromArray(
							[d.card]),
						A4(info, 0, d.pokemon, $author$project$Enrich$AtLine, $author$project$Enrich$Anywhere))
					]);
			case 'NCardsDiscardedFrom':
				var d = action.a;
				return _List_fromArray(
					[
						A2(
						holding,
						listed,
						A4(info, 0, d.pokemon, $author$project$Enrich$AtLine, $author$project$Enrich$Anywhere))
					]);
			default:
				return _List_Nil;
		}
	});
var $author$project$Enrich$soleHoldersOf = F2(
	function (ctx, group) {
		var withoutTargets = function (action) {
			if (action.$ === 'Attached') {
				var a = action.a;
				var target = a.target;
				return $author$project$Action$Attached(
					_Utils_update(
						a,
						{
							target: _Utils_update(
								target,
								{instance: $elm$core$Maybe$Nothing})
						}));
			} else {
				return action;
			}
		};
		var blind = _Utils_update(
			group,
			{
				details: A2(
					$elm$core$List$map,
					function (d) {
						return _Utils_update(
							d,
							{
								action: withoutTargets(d.action)
							});
					},
					group.details)
			});
		return $elm$core$Dict$fromList(
			A2(
				$elm$core$List$filterMap,
				function (st) {
					return A2(
						$elm$core$Maybe$map,
						function (iid) {
							return _Utils_Tuple2(st.line, iid);
						},
						st.source);
				},
				A3($author$project$Enrich$attachSourceRun, ctx, ctx.groupChoices, blind)));
	});
var $author$project$Enrich$choicePointsOf = F5(
	function (ctx, guessed, group, post, lineStates) {
		var listedOf = function (g) {
			return A2(
				$elm$core$List$cons,
				_List_Nil,
				A2($elm$core$List$map, $author$project$Enrich$listedCards, g.details));
		};
		var actionsOf = function (g) {
			return A2(
				$elm$core$List$cons,
				g.action,
				A2(
					$elm$core$List$map,
					function ($) {
						return $.action;
					},
					g.details));
		};
		var pairs = A4(
			$elm$core$List$map3,
			F3(
				function (a, b, l) {
					return _Utils_Tuple3(a, b, l);
				}),
			actionsOf(guessed),
			actionsOf(group),
			listedOf(group));
		var soleHolders = A2($author$project$Enrich$soleHoldersOf, ctx, group);
		var onePokemon = A2($author$project$Enrich$has, $author$project$CardKnowledge$AttachesToOnePokemon, group);
		var newestCopy = A2($author$project$Enrich$has, $author$project$CardKnowledge$AttachesToNewestCopy, group);
		var laterAttachToSame = F2(
			function (line, action) {
				if (action.$ === 'Attached') {
					var target = action.a.target;
					return A2(
						$elm$core$List$any,
						function (_v12) {
							var earlier = _v12.b;
							if (earlier.$ === 'Attached') {
								var e = earlier.a;
								return _Utils_eq(e.target.player, target.player) && _Utils_eq(e.target.card.id, target.card.id);
							} else {
								return false;
							}
						},
						A2($elm$core$List$take, line, pairs));
				} else {
					return false;
				}
			});
		var isAttach = function (action) {
			if (action.$ === 'Attached') {
				return true;
			} else {
				return false;
			}
		};
		var identicalHitsOnAllCopies = F3(
			function (line, info, action) {
				switch (action.$) {
					case 'TookDamage':
						var pokemon = action.a.pokemon;
						var amount = action.a.amount;
						var sameHit = function (a) {
							if (a.$ === 'TookDamage') {
								var h = a.a;
								return _Utils_eq(h.pokemon.player, pokemon.player) && (_Utils_eq(h.pokemon.card.id, pokemon.card.id) && _Utils_eq(h.amount, amount));
							} else {
								return false;
							}
						};
						var hits = $elm$core$List$length(
							A2(
								$elm$core$List$filter,
								function (_v6) {
									var a = _v6.b;
									return sameHit(a);
								},
								pairs));
						return (!A2(
							$elm$core$Dict$member,
							_Utils_Tuple2(line, info.role),
							ctx.groupChoices)) && ((A3($author$project$Enrich$copiesInPlay, ctx, pokemon.player, pokemon.card.id) >= 2) && (_Utils_cmp(
							hits,
							A3($author$project$Enrich$copiesInPlay, ctx, pokemon.player, pokemon.card.id)) > -1));
					case 'PlacedDamageCounters':
						var pokemon = action.a.pokemon;
						var count = action.a.count;
						var sameHit = function (a) {
							if (a.$ === 'PlacedDamageCounters') {
								var h = a.a;
								return _Utils_eq(h.pokemon.player, pokemon.player) && (_Utils_eq(h.pokemon.card.id, pokemon.card.id) && _Utils_eq(h.count, count));
							} else {
								return false;
							}
						};
						var hits = $elm$core$List$length(
							A2(
								$elm$core$List$filter,
								function (_v8) {
									var a = _v8.b;
									return sameHit(a);
								},
								pairs));
						return (!A2(
							$elm$core$Dict$member,
							_Utils_Tuple2(line, info.role),
							ctx.groupChoices)) && ((A3($author$project$Enrich$copiesInPlay, ctx, pokemon.player, pokemon.card.id) >= 2) && (_Utils_cmp(
							hits,
							A3($author$project$Enrich$copiesInPlay, ctx, pokemon.player, pokemon.card.id)) > -1));
					default:
						return false;
				}
			});
		var earlierAttachments = F2(
			function (line, iid) {
				return A2(
					$elm$core$List$filterMap,
					function (_v3) {
						var finalAction = _v3.b;
						if (finalAction.$ === 'Attached') {
							var item = finalAction.a.item;
							var target = finalAction.a.target;
							return _Utils_eq(
								target.instance,
								$elm$core$Maybe$Just(iid)) ? $elm$core$Maybe$Just(item) : $elm$core$Maybe$Nothing;
						} else {
							return $elm$core$Maybe$Nothing;
						}
					},
					A2($elm$core$List$take, line, pairs));
			});
		var ctxAfterEarlierLines = function (line) {
			return _Utils_update(
				ctx,
				{
					attachedCards: function (iid) {
						return _Utils_ap(
							ctx.attachedCards(iid),
							A2(earlierAttachments, line, iid));
					}
				});
		};
		return $elm$core$List$concat(
			A2(
				$elm$core$List$indexedMap,
				F2(
					function (line, _v0) {
						var guessAction = _v0.a;
						var finalAction = _v0.b;
						var listed = _v0.c;
						var now = A2(
							$elm$core$Maybe$withDefault,
							ctx.instances,
							$elm$core$List$head(
								A2($elm$core$List$drop, line, lineStates)));
						return A2(
							$elm$core$List$filterMap,
							A6(
								$author$project$Enrich$choicePoint,
								ctxAfterEarlierLines(line),
								line,
								now,
								post,
								guessAction,
								finalAction),
							A2(
								$elm$core$List$filter,
								function (info) {
									return !A3(identicalHitsOnAllCopies, line, info, finalAction);
								},
								A2(
									$elm$core$List$filter,
									function (_v2) {
										return !(onePokemon && A2(laterAttachToSame, line, finalAction));
									},
									A2(
										$elm$core$List$filter,
										function (_v1) {
											return !(newestCopy && isAttach(finalAction));
										},
										A2(
											$elm$core$List$filter,
											function (info) {
												return !((line > 0) && A3($author$project$Enrich$isOwnDiscard, group.action, finalAction, info));
											},
											A2(
												$elm$core$List$map,
												A3($author$project$Enrich$notOnItsHolder, soleHolders, line, finalAction),
												A5(
													$author$project$Enrich$roleInfos,
													$author$project$Enrich$defenderOwnerOf(group.action),
													$author$project$Enrich$countersWhereOf(group),
													$author$project$Enrich$listedInGroup(group),
													listed,
													finalAction)))))));
					}),
				pairs));
	});
var $author$project$Enrich$correctDevolutionOwners = function (group) {
	var step = F2(
		function (detail, _v2) {
			var owners = _v2.a;
			var acc = _v2.b;
			var _v0 = detail.action;
			switch (_v0.$) {
				case 'Devolved':
					var d = _v0.a;
					return _Utils_Tuple2(
						A3($elm$core$Dict$insert, d.from.id, d.owner, owners),
						_Utils_ap(
							acc,
							_List_fromArray(
								[detail])));
				case 'MovedToHand':
					var info = _v0.a;
					var card = info.card;
					var _v1 = A2(
						$elm$core$Maybe$andThen,
						function (c) {
							return A2($elm$core$Dict$get, c.id, owners);
						},
						card);
					if (_v1.$ === 'Just') {
						var owner = _v1.a;
						return (!_Utils_eq(owner, info.player)) ? _Utils_Tuple2(
							owners,
							_Utils_ap(
								acc,
								_List_fromArray(
									[
										_Utils_update(
										detail,
										{
											action: $author$project$Action$MovedToHand(
												_Utils_update(
													info,
													{player: owner})),
											raw: A3($elm$core$String$replace, info.player, owner, detail.raw)
										})
									]))) : _Utils_Tuple2(
							owners,
							_Utils_ap(
								acc,
								_List_fromArray(
									[detail])));
					} else {
						return _Utils_Tuple2(
							owners,
							_Utils_ap(
								acc,
								_List_fromArray(
									[detail])));
					}
				default:
					return _Utils_Tuple2(
						owners,
						_Utils_ap(
							acc,
							_List_fromArray(
								[detail])));
			}
		});
	return _Utils_update(
		group,
		{
			details: A3(
				$elm$core$List$foldl,
				step,
				_Utils_Tuple2($elm$core$Dict$empty, _List_Nil),
				group.details).b
		});
};
var $author$project$Enrich$isActive = F3(
	function (ctx, player, cardId) {
		return !_Utils_eq(
			A3($author$project$Instances$activeOf, ctx.instances, player, cardId),
			$elm$core$Maybe$Nothing);
	});
var $author$project$Enrich$onBench = F3(
	function (ctx, player, cardId) {
		return !$elm$core$List$isEmpty(
			A3($author$project$Instances$benchOf, ctx.instances, player, cardId));
	});
var $author$project$Enrich$correctDiscardOwners = F2(
	function (ctx, group) {
		var retarget = F3(
			function (oldPlayer, newPlayer, raw) {
				return A3($elm$core$String$replace, ' from ' + (oldPlayer + '\'s'), ' from ' + (newPlayer + '\'s'), raw);
			});
		var otherPlayerOf = function (player) {
			return _Utils_eq(player, ctx.players.red) ? ctx.players.blue : ctx.players.red;
		};
		var onField = F2(
			function (player, cardId) {
				return A3($author$project$Enrich$onBench, ctx, player, cardId) || A3($author$project$Enrich$isActive, ctx, player, cardId);
			});
		var fixedOwner = function (pokemon) {
			return A2(onField, pokemon.player, pokemon.card.id) ? $elm$core$Maybe$Nothing : (A2(
				onField,
				otherPlayerOf(pokemon.player),
				pokemon.card.id) ? $elm$core$Maybe$Just(
				otherPlayerOf(pokemon.player)) : $elm$core$Maybe$Nothing);
		};
		var fixAction = F2(
			function (raw, action) {
				switch (action.$) {
					case 'CardDiscardedFrom':
						var card = action.a.card;
						var pokemon = action.a.pokemon;
						var _v3 = fixedOwner(pokemon);
						if (_v3.$ === 'Just') {
							var owner = _v3.a;
							return _Utils_Tuple2(
								$author$project$Action$CardDiscardedFrom(
									{
										card: card,
										pokemon: _Utils_update(
											pokemon,
											{player: owner})
									}),
								A3(retarget, pokemon.player, owner, raw));
						} else {
							return _Utils_Tuple2(action, raw);
						}
					case 'NCardsDiscardedFrom':
						var pokemon = action.a.pokemon;
						var count = action.a.count;
						var _v4 = fixedOwner(pokemon);
						if (_v4.$ === 'Just') {
							var owner = _v4.a;
							return _Utils_Tuple2(
								$author$project$Action$NCardsDiscardedFrom(
									{
										count: count,
										pokemon: _Utils_update(
											pokemon,
											{player: owner})
									}),
								A3(retarget, pokemon.player, owner, raw));
						} else {
							return _Utils_Tuple2(action, raw);
						}
					default:
						return _Utils_Tuple2(action, raw);
				}
			});
		var fixDetail = function (detail) {
			var _v1 = A2(fixAction, detail.raw, detail.action);
			var action = _v1.a;
			var raw = _v1.b;
			return _Utils_update(
				detail,
				{action: action, raw: raw});
		};
		var _v0 = A2(fixAction, group.raw, group.action);
		var topAction = _v0.a;
		var topRaw = _v0.b;
		return _Utils_update(
			group,
			{
				action: topAction,
				details: A2($elm$core$List$map, fixDetail, group.details),
				raw: topRaw
			});
	});
var $author$project$Enrich$correctDetailPlayer = F2(
	function (players, detail) {
		var replacePlayer = F3(
			function (from, to, raw) {
				return A2($elm$core$String$startsWith, from + ' ', raw) ? _Utils_ap(
					to,
					A2(
						$elm$core$String$dropLeft,
						$elm$core$String$length(from),
						raw)) : raw;
			});
		var hasRevealedCards = A2(
			$elm$core$List$any,
			function (b) {
				var _v3 = b.action;
				if (_v3.$ === 'CardList') {
					return true;
				} else {
					return false;
				}
			},
			detail.bullets);
		var correctPlayer = hasRevealedCards ? players.red : players.blue;
		var _v0 = detail.action;
		switch (_v0.$) {
			case 'DrewCount':
				var player = _v0.a.player;
				var count = _v0.a.count;
				return (!_Utils_eq(player, correctPlayer)) ? _Utils_update(
					detail,
					{
						action: $author$project$Action$DrewCount(
							{count: count, player: correctPlayer}),
						raw: A3(replacePlayer, player, correctPlayer, detail.raw)
					}) : detail;
			case 'ShuffledInto':
				var player = _v0.a.player;
				var card = _v0.a.card;
				var count = _v0.a.count;
				if (card.$ === 'Nothing') {
					return (!_Utils_eq(player, correctPlayer)) ? _Utils_update(
						detail,
						{
							action: $author$project$Action$ShuffledInto(
								{card: $elm$core$Maybe$Nothing, count: count, player: correctPlayer}),
							raw: A3(replacePlayer, player, correctPlayer, detail.raw)
						}) : detail;
				} else {
					return detail;
				}
			case 'PutOnBottom':
				var player = _v0.a.player;
				var card = _v0.a.card;
				var count = _v0.a.count;
				if (card.$ === 'Nothing') {
					return (!_Utils_eq(player, correctPlayer)) ? _Utils_update(
						detail,
						{
							action: $author$project$Action$PutOnBottom(
								{card: $elm$core$Maybe$Nothing, count: count, player: correctPlayer}),
							raw: A3(
								$elm$core$String$replace,
								player + '\'s',
								correctPlayer + '\'s',
								A3(replacePlayer, player, correctPlayer, detail.raw))
						}) : detail;
				} else {
					return detail;
				}
			default:
				return detail;
		}
	});
var $author$project$Enrich$isDeckAttachAbilityGroup = $author$project$Enrich$has($author$project$CardKnowledge$AttachesFromDeck);
var $author$project$Enrich$correctGroupPlayers = F2(
	function (ctx, group) {
		var singleShuffledIntoPlayer = function () {
			var shufflePlayers = A2(
				$elm$core$List$filterMap,
				function (d) {
					var _v13 = d.action;
					if (_v13.$ === 'ShuffledInto') {
						var player = _v13.a.player;
						return $elm$core$Maybe$Just(player);
					} else {
						return $elm$core$Maybe$Nothing;
					}
				},
				group.details);
			if (shufflePlayers.b && (!shufflePlayers.b.b)) {
				var p = shufflePlayers.a;
				return $elm$core$Maybe$Just(p);
			} else {
				return $elm$core$Maybe$Nothing;
			}
		}();
		var singleDrewPlayer = function () {
			var drewDetails = A2(
				$elm$core$List$filterMap,
				function (d) {
					var _v11 = d.action;
					if (_v11.$ === 'DrewCount') {
						var player = _v11.a.player;
						return $elm$core$Maybe$Just(player);
					} else {
						return $elm$core$Maybe$Nothing;
					}
				},
				group.details);
			if (drewDetails.b && (!drewDetails.b.b)) {
				var p = drewDetails.a;
				return $elm$core$Maybe$Just(p);
			} else {
				return $elm$core$Maybe$Nothing;
			}
		}();
		var shuffleDeckPlayer = $elm$core$List$head(
			A2(
				$elm$core$List$filterMap,
				function (d) {
					var _v9 = d.action;
					if (_v9.$ === 'ShuffledDeck') {
						var player = _v9.a.player;
						return $elm$core$Maybe$Just(player);
					} else {
						return $elm$core$Maybe$Nothing;
					}
				},
				group.details));
		var players = ctx.players;
		var playerHasPokemonOnBench = F2(
			function (p, cardId) {
				return A3($author$project$Enrich$onBench, ctx, p, cardId);
			});
		var playerHasPokemonActive = F2(
			function (p, cardId) {
				return A3($author$project$Enrich$isActive, ctx, p, cardId);
			});
		var otherPlayer = function (p) {
			return _Utils_eq(p, players.red) ? players.blue : players.red;
		};
		var hasRevealedShuffleFor = function (player) {
			return A2(
				$elm$core$List$any,
				function (d) {
					var _v7 = d.action;
					if (_v7.$ === 'ShuffledInto') {
						var info = _v7.a;
						return _Utils_eq(info.player, player) && A2(
							$elm$core$List$any,
							function (b) {
								var _v8 = b.action;
								if (_v8.$ === 'CardList') {
									return true;
								} else {
									return false;
								}
							},
							d.bullets);
					} else {
						return false;
					}
				},
				group.details);
		};
		var groupAttachPlayer = $elm$core$List$head(
			A2(
				$elm$core$List$filterMap,
				function (d) {
					var _v6 = d.action;
					if (_v6.$ === 'Attached') {
						var player = _v6.a.player;
						return $elm$core$Maybe$Just(player);
					} else {
						return $elm$core$Maybe$Nothing;
					}
				},
				group.details));
		var correctDetail = function (detail) {
			var _v0 = detail.action;
			switch (_v0.$) {
				case 'DrewCount':
					var player = _v0.a.player;
					var count = _v0.a.count;
					if (shuffleDeckPlayer.$ === 'Just') {
						var sp = shuffleDeckPlayer.a;
						if (!_Utils_eq(player, sp)) {
							var raw = A3($elm$core$String$replace, player + ' drew', sp + ' drew', detail.raw);
							return _Utils_update(
								detail,
								{
									action: $author$project$Action$DrewCount(
										{count: count, player: sp}),
									raw: raw
								});
						} else {
							return detail;
						}
					} else {
						return (_Utils_eq(
							singleDrewPlayer,
							$elm$core$Maybe$Just(player)) && hasRevealedShuffleFor(player)) ? detail : A2($author$project$Enrich$correctDetailPlayer, players, detail);
					}
				case 'ShuffledInto':
					var player = _v0.a.player;
					var card = _v0.a.card;
					return _Utils_eq(card, $elm$core$Maybe$Nothing) ? ((_Utils_eq(
						singleDrewPlayer,
						$elm$core$Maybe$Just(player)) && hasRevealedShuffleFor(player)) ? detail : (_Utils_eq(
						singleShuffledIntoPlayer,
						$elm$core$Maybe$Just(player)) ? detail : A2($author$project$Enrich$correctDetailPlayer, players, detail))) : detail;
				case 'PutOnBottom':
					var card = _v0.a.card;
					return _Utils_eq(card, $elm$core$Maybe$Nothing) ? A2($author$project$Enrich$correctDetailPlayer, players, detail) : detail;
				case 'ShuffledDeck':
					var player = _v0.a.player;
					if (groupAttachPlayer.$ === 'Just') {
						var ap = groupAttachPlayer.a;
						return (!_Utils_eq(ap, player)) ? _Utils_update(
							detail,
							{
								action: $author$project$Action$ShuffledDeck(
									{player: ap}),
								raw: A3($elm$core$String$replace, player + ' shuffled', ap + ' shuffled', detail.raw)
							}) : detail;
					} else {
						return detail;
					}
				case 'ShuffledCards':
					var player = _v0.a.player;
					var correctPlayer = function () {
						if (groupAttachPlayer.$ === 'Just') {
							var ap = groupAttachPlayer.a;
							return $elm$core$Maybe$Just(ap);
						} else {
							if ($author$project$Enrich$isDeckAttachAbilityGroup(group)) {
								var _v5 = group.action;
								if (_v5.$ === 'UsedAttack') {
									var attacker = _v5.a.attacker;
									return $elm$core$Maybe$Just(attacker.player);
								} else {
									return $elm$core$Maybe$Nothing;
								}
							} else {
								return $elm$core$Maybe$Nothing;
							}
						}
					}();
					if (correctPlayer.$ === 'Just') {
						var ap = correctPlayer.a;
						return (!_Utils_eq(ap, player)) ? _Utils_update(
							detail,
							{
								action: $author$project$Action$ShuffledCards(
									{player: ap}),
								raw: A3($elm$core$String$replace, player + ' shuffled', ap + ' shuffled', detail.raw)
							}) : detail;
					} else {
						return detail;
					}
				case 'MovedDamageCounters':
					var player = _v0.a.player;
					var count = _v0.a.count;
					var from = _v0.a.from;
					var to = _v0.a.to;
					var correctPokemon = function (pokemon) {
						var other = otherPlayer(pokemon.player);
						return A2(playerHasPokemonOnBench, pokemon.player, pokemon.card.id) ? pokemon : (A2(playerHasPokemonActive, pokemon.player, pokemon.card.id) ? pokemon : (A2(playerHasPokemonOnBench, other, pokemon.card.id) ? _Utils_update(
							pokemon,
							{player: other}) : (A2(playerHasPokemonActive, other, pokemon.card.id) ? _Utils_update(
							pokemon,
							{player: other}) : pokemon)));
					};
					var correctedFrom = correctPokemon(from);
					var correctedTo = correctPokemon(to);
					var correctedRaw = ((!_Utils_eq(correctedTo.player, to.player)) ? A2($elm$core$String$replace, ' to ' + (to.player + '\'s'), ' to ' + (correctedTo.player + '\'s')) : $elm$core$Basics$identity)(
						((!_Utils_eq(correctedFrom.player, from.player)) ? A2($elm$core$String$replace, ' from ' + (from.player + '\'s'), ' from ' + (correctedFrom.player + '\'s')) : $elm$core$Basics$identity)(detail.raw));
					return (_Utils_eq(correctedFrom, from) && _Utils_eq(correctedTo, to)) ? detail : _Utils_update(
						detail,
						{
							action: $author$project$Action$MovedDamageCounters(
								{count: count, from: correctedFrom, player: player, to: correctedTo}),
							raw: correctedRaw
						});
				case 'PlacedDamageCounters':
					var player = _v0.a.player;
					var pokemon = _v0.a.pokemon;
					var count = _v0.a.count;
					var other = otherPlayer(pokemon.player);
					var correctedPlayer = A2(playerHasPokemonOnBench, pokemon.player, pokemon.card.id) ? pokemon.player : (A2(playerHasPokemonActive, pokemon.player, pokemon.card.id) ? pokemon.player : (A2(playerHasPokemonOnBench, other, pokemon.card.id) ? other : (A2(playerHasPokemonActive, other, pokemon.card.id) ? other : pokemon.player)));
					return _Utils_eq(correctedPlayer, pokemon.player) ? detail : _Utils_update(
						detail,
						{
							action: $author$project$Action$PlacedDamageCounters(
								{
									count: count,
									player: player,
									pokemon: _Utils_update(
										pokemon,
										{player: correctedPlayer})
								}),
							raw: A3($elm$core$String$replace, ' on ' + (pokemon.player + '\'s'), ' on ' + (correctedPlayer + '\'s'), detail.raw)
						});
				default:
					return detail;
			}
		};
		return _Utils_update(
			group,
			{
				details: A2($elm$core$List$map, correctDetail, group.details)
			});
	});
var $author$project$Enrich$reattribute = F2(
	function (user, detail) {
		var swap = function (from) {
			return (!_Utils_eq(from, user)) ? A3($elm$core$String$replace, from + ' ', user + ' ', detail.raw) : detail.raw;
		};
		var _v0 = detail.action;
		switch (_v0.$) {
			case 'DrewAndPlayed':
				var info = _v0.a;
				return _Utils_update(
					detail,
					{
						action: $author$project$Action$DrewAndPlayed(
							_Utils_update(
								info,
								{player: user})),
						raw: swap(info.player)
					});
			case 'DrewCard':
				var info = _v0.a;
				return _Utils_update(
					detail,
					{
						action: $author$project$Action$DrewCard(
							_Utils_update(
								info,
								{player: user})),
						raw: swap(info.player)
					});
			case 'DrewCount':
				var info = _v0.a;
				return _Utils_update(
					detail,
					{
						action: $author$project$Action$DrewCount(
							_Utils_update(
								info,
								{player: user})),
						raw: swap(info.player)
					});
			case 'Drew':
				var info = _v0.a;
				return _Utils_update(
					detail,
					{
						action: $author$project$Action$Drew(
							_Utils_update(
								info,
								{player: user})),
						raw: swap(info.player)
					});
			default:
				return detail;
		}
	});
var $author$project$Enrich$correctStadiumActivation = F2(
	function (ctx, group) {
		var _v0 = group.action;
		if (_v0.$ === 'PlayedTrainer') {
			var player = _v0.a.player;
			var card = _v0.a.card;
			return (_Utils_eq(card.id, card.name) && _Utils_eq(
				ctx.stadiumName,
				$elm$core$Maybe$Just(card.name))) ? _Utils_update(
				group,
				{
					details: A2(
						$elm$core$List$map,
						$author$project$Enrich$reattribute(player),
						group.details)
				}) : group;
		} else {
			return group;
		}
	});
var $author$project$Action$CardDetached = F2(
	function (a, b) {
		return {$: 'CardDetached', a: a, b: b};
	});
var $author$project$Enrich$benchShuffleTargets = F3(
	function (ctx, owner, listed) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (card, _v0) {
					var taken = _v0.a;
					var found = _v0.b;
					var _v1 = A2(
						$elm$core$List$filter,
						function (iid) {
							return !A2($elm$core$List$member, iid, taken);
						},
						A3($author$project$Instances$benchOf, ctx.instances, owner, card.id));
					if (_v1.b) {
						var iid = _v1.a;
						return _Utils_Tuple2(
							A2($elm$core$List$cons, iid, taken),
							_Utils_ap(
								found,
								_List_fromArray(
									[
										_Utils_Tuple2(iid, card)
									])));
					} else {
						return _Utils_Tuple2(taken, found);
					}
				}),
			_Utils_Tuple2(_List_Nil, _List_Nil),
			listed).b;
	});
var $author$project$Enrich$benchShuffleDetachments = F2(
	function (ctx, group) {
		return A2($author$project$Enrich$has, $author$project$CardKnowledge$ShufflesOpponentBench, group) ? A2(
			$elm$core$List$concatMap,
			function (d) {
				var _v0 = d.action;
				if (_v0.$ === 'ShuffledInto') {
					var player = _v0.a.player;
					return A2(
						$elm$core$List$concatMap,
						function (_v1) {
							var iid = _v1.a;
							return A2(
								$elm$core$List$map,
								$author$project$Action$CardDetached(iid),
								ctx.attachedCards(iid));
						},
						A3(
							$author$project$Enrich$benchShuffleTargets,
							ctx,
							player,
							$author$project$Enrich$listedCards(d)));
				} else {
					return _List_Nil;
				}
			},
			group.details) : _List_Nil;
	});
var $author$project$Enrich$attachSourcesOf = F2(
	function (ctx, group) {
		return $elm$core$Dict$fromList(
			A2(
				$elm$core$List$filterMap,
				function (st) {
					return A2(
						$elm$core$Maybe$map,
						function (iid) {
							return _Utils_Tuple2(st.line, iid);
						},
						st.source);
				},
				A3($author$project$Enrich$attachSourceRun, ctx, ctx.groupChoices, group)));
	});
var $author$project$Enrich$boardAttachDetachments = F2(
	function (ctx, group) {
		var sources = A2($author$project$Enrich$attachSourcesOf, ctx, group);
		return A2(
			$elm$core$List$filterMap,
			function (_v0) {
				var i = _v0.a;
				var d = _v0.b;
				var _v1 = d.action;
				if (_v1.$ === 'Attached') {
					var item = _v1.a.item;
					return A2(
						$elm$core$Maybe$map,
						function (iid) {
							return A2($author$project$Action$CardDetached, iid, item);
						},
						A2($elm$core$Dict$get, i + 1, sources));
				} else {
					return $elm$core$Maybe$Nothing;
				}
			},
			A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, group.details));
	});
var $author$project$Enrich$detachCards = F4(
	function (ctx, pokemon, cards, state) {
		var _v0 = pokemon.instance;
		if (_v0.$ === 'Nothing') {
			return state;
		} else {
			var preferred = _v0.a;
			var sameCopies = _Utils_ap(
				A2(
					$elm$core$List$filterMap,
					$elm$core$Basics$identity,
					_List_fromArray(
						[
							A3($author$project$Instances$activeOf, ctx.instances, pokemon.player, pokemon.card.id)
						])),
				A3($author$project$Instances$benchOf, ctx.instances, pokemon.player, pokemon.card.id));
			var playerInstances = _Utils_ap(
				sameCopies,
				A2(
					$elm$core$List$filter,
					function (iid) {
						return !A2($elm$core$List$member, iid, sameCopies);
					},
					A2($author$project$Enrich$instancesOf, ctx.instances, pokemon.player)));
			var available = F3(
				function (taken, iid, cardId) {
					return A2(ctx.attachmentCount, iid, cardId) - A2(
						$elm$core$Maybe$withDefault,
						0,
						A2(
							$elm$core$Dict$get,
							_Utils_Tuple2(iid, cardId),
							taken));
				});
			var one = F2(
				function (card, _v2) {
					var taken = _v2.a;
					var effects = _v2.b;
					var holder = (A3(available, taken, preferred, card.name) > 0) ? $elm$core$Maybe$Just(preferred) : $elm$core$List$head(
						A2(
							$elm$core$List$filter,
							function (iid) {
								return A3(available, taken, iid, card.name) > 0;
							},
							playerInstances));
					if (holder.$ === 'Just') {
						var iid = holder.a;
						return _Utils_Tuple2(
							A3(
								$elm$core$Dict$insert,
								_Utils_Tuple2(iid, card.name),
								A2(
									$elm$core$Maybe$withDefault,
									0,
									A2(
										$elm$core$Dict$get,
										_Utils_Tuple2(iid, card.name),
										taken)) + 1,
								taken),
							A2(
								$elm$core$List$cons,
								A2($author$project$Action$CardDetached, iid, card),
								effects));
					} else {
						return _Utils_Tuple2(taken, effects);
					}
				});
			return A3($elm$core$List$foldl, one, state, cards);
		}
	});
var $author$project$Enrich$detachments = F2(
	function (ctx, group) {
		var step = F2(
			function (_v1, _v2) {
				var action = _v1.a;
				var cards = _v1.b;
				var taken = _v2.a;
				var effects = _v2.b;
				switch (action.$) {
					case 'CardDiscardedFrom':
						var card = action.a.card;
						var pokemon = action.a.pokemon;
						return A4(
							$author$project$Enrich$detachCards,
							ctx,
							pokemon,
							_List_fromArray(
								[card]),
							_Utils_Tuple2(taken, effects));
					case 'NCardsDiscardedFrom':
						var pokemon = action.a.pokemon;
						return A4(
							$author$project$Enrich$detachCards,
							ctx,
							pokemon,
							cards,
							_Utils_Tuple2(taken, effects));
					default:
						return _Utils_Tuple2(taken, effects);
				}
			});
		var discards = A2(
			$elm$core$List$cons,
			_Utils_Tuple2(group.action, _List_Nil),
			A2(
				$elm$core$List$map,
				function (d) {
					return _Utils_Tuple2(
						d.action,
						$author$project$Enrich$listedCards(d));
				},
				group.details));
		return $elm$core$List$reverse(
			A3(
				$elm$core$List$foldl,
				step,
				_Utils_Tuple2($elm$core$Dict$empty, _List_Nil),
				discards).b);
	});
var $author$project$Action$LeftActiveSpot = function (a) {
	return {$: 'LeftActiveSpot', a: a};
};
var $author$project$Enrich$effectsOf = function (action) {
	switch (action.$) {
		case 'Retreated':
			var player = action.a.player;
			var card = action.a.card;
			var instance = action.a.instance;
			return _List_fromArray(
				[
					$author$project$Action$LeftActiveSpot(
					{card: card, instance: instance, player: player})
				]);
		case 'Switched':
			var player = action.a.player;
			var to = action.a.to;
			var toInstance = action.a.toInstance;
			return $elm$core$String$isEmpty(to.id) ? _List_Nil : _List_fromArray(
				[
					$author$project$Action$LeftActiveSpot(
					{card: to, instance: toInstance, player: player})
				]);
		case 'KnockedOut':
			var pokemon = action.a.pokemon;
			return _List_fromArray(
				[
					$author$project$Action$LeftActiveSpot(pokemon)
				]);
		default:
			return _List_Nil;
	}
};
var $author$project$Enrich$ReturnedAttached = F2(
	function (a, b) {
		return {$: 'ReturnedAttached', a: a, b: b};
	});
var $author$project$Enrich$ReturnedBuried = function (a) {
	return {$: 'ReturnedBuried', a: a};
};
var $author$project$Enrich$ReturnedPokemon = F2(
	function (a, b) {
		return {$: 'ReturnedPokemon', a: a, b: b};
	});
var $author$project$Enrich$ReturnedUnknown = function (a) {
	return {$: 'ReturnedUnknown', a: a};
};
var $author$project$Enrich$classifyReturned = F3(
	function (ctx, player, cards) {
		var inPlay = function (card) {
			return A2(
				$author$project$Enrich$orElse,
				$elm$core$List$head(
					A3($author$project$Instances$benchOf, ctx.instances, player, card.id)),
				A3($author$project$Instances$activeOf, ctx.instances, player, card.id));
		};
		var holder = function (card) {
			return $elm$core$List$head(
				A2(
					$elm$core$List$filter,
					function (iid) {
						return A2(ctx.attachmentCount, iid, card.name) > 0;
					},
					A2($author$project$Enrich$instancesOf, ctx.instances, player)));
		};
		var one = function (card) {
			if (ctx.isPreEvo(card.id)) {
				return $author$project$Enrich$ReturnedBuried(card);
			} else {
				var _v0 = inPlay(card);
				if (_v0.$ === 'Just') {
					var iid = _v0.a;
					return A2($author$project$Enrich$ReturnedPokemon, iid, card);
				} else {
					var _v1 = holder(card);
					if (_v1.$ === 'Just') {
						var iid = _v1.a;
						return A2($author$project$Enrich$ReturnedAttached, iid, card);
					} else {
						return $author$project$Enrich$ReturnedUnknown(card);
					}
				}
			}
		};
		return A2($elm$core$List$map, one, cards);
	});
var $author$project$Enrich$isBoardReturnGroup = $author$project$Enrich$has($author$project$CardKnowledge$ReturnsFromBoardToHand);
var $author$project$Enrich$maybeToList = function (m) {
	if (m.$ === 'Just') {
		var x = m.a;
		return _List_fromArray(
			[x]);
	} else {
		return _List_Nil;
	}
};
var $author$project$Enrich$returnEffects = F2(
	function (ctx, group) {
		return $author$project$Enrich$isBoardReturnGroup(group) ? A2(
			$elm$core$List$concatMap,
			function (d) {
				var _v0 = d.action;
				if (_v0.$ === 'MovedToHand') {
					var player = _v0.a.player;
					var card = _v0.a.card;
					return A2(
						$elm$core$List$filterMap,
						function (r) {
							switch (r.$) {
								case 'ReturnedPokemon':
									var iid = r.a;
									return $elm$core$Maybe$Just(
										A2($author$project$Action$LeftPlay, player, iid));
								case 'ReturnedAttached':
									var iid = r.a;
									var c = r.b;
									return $elm$core$Maybe$Just(
										A2($author$project$Action$CardDetached, iid, c));
								default:
									return $elm$core$Maybe$Nothing;
							}
						},
						A3(
							$author$project$Enrich$classifyReturned,
							ctx,
							player,
							_Utils_ap(
								$author$project$Enrich$maybeToList(card),
								$author$project$Enrich$listedCards(d))));
				} else {
					return _List_Nil;
				}
			},
			group.details) : _List_Nil;
	});
var $author$project$Enrich$attachedShuffle = F4(
	function (ctx, preferred, player, cards) {
		var step = F2(
			function (card, _v2) {
				var taken = _v2.a;
				var found = _v2.b;
				var holder = $elm$core$List$head(
					A2(
						$elm$core$List$filter,
						function (iid) {
							return (A2(ctx.attachmentCount, iid, card.name) - A2(
								$elm$core$Maybe$withDefault,
								0,
								A2(
									$elm$core$Dict$get,
									_Utils_Tuple2(iid, card.name),
									taken))) > 0;
						},
						_Utils_ap(
							A2(
								$elm$core$List$filterMap,
								$elm$core$Basics$identity,
								_List_fromArray(
									[preferred])),
							A2(
								$elm$core$List$filter,
								function (i) {
									return !_Utils_eq(
										$elm$core$Maybe$Just(i),
										preferred);
								},
								A2($author$project$Enrich$instancesOf, ctx.instances, player)))));
				if (holder.$ === 'Just') {
					var iid = holder.a;
					return _Utils_Tuple2(
						A3(
							$elm$core$Dict$insert,
							_Utils_Tuple2(iid, card.name),
							A2(
								$elm$core$Maybe$withDefault,
								0,
								A2(
									$elm$core$Dict$get,
									_Utils_Tuple2(iid, card.name),
									taken)) + 1,
							taken),
						_Utils_ap(
							found,
							_List_fromArray(
								[
									_Utils_Tuple2(iid, card)
								])));
				} else {
					return _Utils_Tuple2(taken, found);
				}
			});
		var _v0 = A3(
			$elm$core$List$foldl,
			step,
			_Utils_Tuple2($elm$core$Dict$empty, _List_Nil),
			cards);
		var result = _v0.b;
		return ((!$elm$core$List$isEmpty(cards)) && (_Utils_eq(
			$elm$core$List$length(result),
			$elm$core$List$length(cards)) && (!A2(
			$elm$core$List$any,
			function (c) {
				return A2(ctx.handHas, player, c.id);
			},
			cards)))) ? result : _List_Nil;
	});
var $author$project$Enrich$attackerInstance = function (group) {
	var _v0 = group.action;
	if (_v0.$ === 'UsedAttack') {
		var attacker = _v0.a.attacker;
		return attacker.instance;
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Enrich$isDiscardShuffleGroup = $author$project$Enrich$has($author$project$CardKnowledge$ShufflesFromDiscard);
var $author$project$Enrich$pokemonAbilityPlayedCardId = function (group) {
	var _v0 = group.action;
	switch (_v0.$) {
		case 'PlayedTrainer':
			var card = _v0.a.card;
			return $elm$core$Maybe$Just(card.id);
		case 'UsedAttack':
			var attacker = _v0.a.attacker;
			return $elm$core$Maybe$Just(attacker.card.id);
		default:
			return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Enrich$isPokemonAbilityGroup = function (group) {
	var _v0 = $author$project$Enrich$pokemonAbilityPlayedCardId(group);
	if (_v0.$ === 'Nothing') {
		return false;
	} else {
		var cardId = _v0.a;
		var orderIsAbility = function () {
			var _v3 = group.action;
			if (_v3.$ === 'PlayedTrainer') {
				var indexed = A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, group.details);
				var firstIndexWhere = function (pred) {
					return $elm$core$List$head(
						A2(
							$elm$core$List$filterMap,
							function (_v7) {
								var i = _v7.a;
								var d = _v7.b;
								return pred(d.action) ? $elm$core$Maybe$Just(i) : $elm$core$Maybe$Nothing;
							},
							indexed));
				};
				var firstShuffleIndex = firstIndexWhere(
					function (a) {
						if (a.$ === 'ShuffledInto') {
							return true;
						} else {
							return false;
						}
					});
				var firstDrewIndex = firstIndexWhere(
					function (a) {
						if (a.$ === 'DrewCount') {
							return true;
						} else {
							return false;
						}
					});
				var _v4 = _Utils_Tuple2(firstDrewIndex, firstShuffleIndex);
				if ((_v4.a.$ === 'Just') && (_v4.b.$ === 'Just')) {
					var di = _v4.a.a;
					var si = _v4.b.a;
					return _Utils_cmp(di, si) < 0;
				} else {
					return true;
				}
			} else {
				return true;
			}
		}();
		var hasMatchingShuffleBack = A2(
			$elm$core$List$any,
			function (d) {
				var _v1 = d.action;
				if (_v1.$ === 'ShuffledInto') {
					var info = _v1.a;
					return _Utils_eq(info.card, $elm$core$Maybe$Nothing) && A2(
						$elm$core$List$any,
						function (b) {
							var _v2 = b.action;
							if (_v2.$ === 'CardList') {
								var cards = _v2.a;
								return A2(
									$elm$core$List$any,
									function (c) {
										return _Utils_eq(c.id, cardId);
									},
									cards);
							} else {
								return false;
							}
						},
						d.bullets);
				} else {
					return false;
				}
			},
			group.details);
		return hasMatchingShuffleBack && orderIsAbility;
	}
};
var $author$project$Enrich$shuffleDetachments = F2(
	function (ctx, group) {
		return ($author$project$Enrich$isPokemonAbilityGroup(group) || $author$project$Enrich$isDiscardShuffleGroup(group)) ? _List_Nil : A2(
			$elm$core$List$concatMap,
			function (d) {
				var _v0 = d.action;
				if (_v0.$ === 'ShuffledInto') {
					var player = _v0.a.player;
					var card = _v0.a.card;
					return _Utils_eq(card, $elm$core$Maybe$Nothing) ? A2(
						$elm$core$List$map,
						function (_v1) {
							var iid = _v1.a;
							var c = _v1.b;
							return A2($author$project$Action$CardDetached, iid, c);
						},
						A4(
							$author$project$Enrich$attachedShuffle,
							ctx,
							$author$project$Enrich$attackerInstance(group),
							player,
							$author$project$Enrich$listedCards(d))) : _List_Nil;
				} else {
					return _List_Nil;
				}
			},
			group.details);
	});
var $author$project$Enrich$effectsForGroup = F2(
	function (ctx, group) {
		return _Utils_ap(
			A2(
				$elm$core$List$concatMap,
				$author$project$Enrich$effectsOf,
				A2(
					$elm$core$List$cons,
					group.action,
					A2(
						$elm$core$List$map,
						function ($) {
							return $.action;
						},
						group.details))),
			_Utils_ap(
				A2($author$project$Enrich$detachments, ctx, group),
				_Utils_ap(
					A2($author$project$Enrich$shuffleDetachments, ctx, group),
					_Utils_ap(
						A2($author$project$Enrich$benchShuffleDetachments, ctx, group),
						_Utils_ap(
							A2($author$project$Enrich$boardAttachDetachments, ctx, group),
							A2($author$project$Enrich$returnEffects, ctx, group))))));
	});
var $author$project$Action$ZUnknown = {$: 'ZUnknown'};
var $author$project$Enrich$instanceZone = F3(
	function (ctx, player, iid) {
		return _Utils_eq(
			$elm$core$Maybe$Just(iid),
			A2(
				$elm$core$Maybe$map,
				function ($) {
					return $.instance;
				},
				A2($author$project$Instances$activeSlot, ctx.instances, player))) ? $author$project$Action$ZActive : $author$project$Action$ZBench;
	});
var $author$project$Enrich$attachSourceZone = F3(
	function (ctx, flags, player) {
		return A2(
			$elm$core$Maybe$withDefault,
			$author$project$Action$ZUnknown,
			A2(
				$elm$core$Maybe$map,
				A2($author$project$Enrich$instanceZone, ctx, player),
				A2($elm$core$Dict$get, flags.line, flags.attachSources)));
	});
var $author$project$Enrich$mkMove = F6(
	function (player, cards, count, from, to, inferred) {
		return {cards: cards, count: count, from: from, inferred: inferred, player: player, target: $elm$core$Maybe$Nothing, to: to};
	});
var $author$project$Enrich$benchShuffleMoves = F3(
	function (ctx, owner, listed) {
		return A2(
			$elm$core$List$concatMap,
			function (_v0) {
				var iid = _v0.a;
				var card = _v0.b;
				var pokemon = A6(
					$author$project$Enrich$mkMove,
					owner,
					_List_fromArray(
						[card]),
					1,
					$author$project$Action$ZBench,
					$author$project$Action$ZDeck,
					true);
				return A2(
					$elm$core$List$cons,
					_Utils_update(
						pokemon,
						{
							target: $elm$core$Maybe$Just(
								{
									card: card,
									copies: A3($author$project$Enrich$copiesInPlay, ctx, owner, card.id),
									instance: iid,
									label: '',
									line: 0,
									player: owner
								})
						}),
					_Utils_ap(
						A2(
							$elm$core$List$map,
							function (a) {
								return A6(
									$author$project$Enrich$mkMove,
									owner,
									_List_fromArray(
										[a]),
									1,
									$author$project$Action$ZBench,
									$author$project$Action$ZDeck,
									true);
							},
							ctx.attachedCards(iid)),
						A2(
							$elm$core$List$map,
							function (c) {
								return A6(
									$author$project$Enrich$mkMove,
									owner,
									_List_fromArray(
										[c]),
									1,
									$author$project$Action$ZBuried,
									$author$project$Action$ZDeck,
									true);
							},
							A2($author$project$Instances$preEvolutions, ctx.instances, iid))));
			},
			A3($author$project$Enrich$benchShuffleTargets, ctx, owner, listed));
	});
var $author$project$Enrich$refZone = F2(
	function (ctx, ref) {
		var activeInstance = A3($author$project$Instances$activeOf, ctx.instances, ref.player, ref.card.id);
		var _v0 = _Utils_Tuple2(ref.instance, activeInstance);
		if (_v0.a.$ === 'Just') {
			if (_v0.b.$ === 'Just') {
				var i = _v0.a.a;
				var a = _v0.b.a;
				return _Utils_eq(i, a) ? $author$project$Action$ZActive : $author$project$Action$ZBench;
			} else {
				var _v1 = _v0.b;
				return $author$project$Action$ZBench;
			}
		} else {
			if (_v0.b.$ === 'Just') {
				var _v2 = _v0.a;
				return $author$project$Action$ZActive;
			} else {
				var _v3 = _v0.a;
				var _v4 = _v0.b;
				return $author$project$Action$ZBench;
			}
		}
	});
var $author$project$Enrich$boardOrBuried = F3(
	function (ctx, pokemon, card) {
		return ctx.isPreEvo(card.id) ? $author$project$Action$ZBuried : A2($author$project$Enrich$refZone, ctx, pokemon);
	});
var $author$project$Enrich$movedToHandMoves = F5(
	function (ctx, player, card, count, bullets) {
		if (card.$ === 'Just') {
			var c = card.a;
			return A2(ctx.discardHas, player, c.id) ? _List_fromArray(
				[
					A6(
					$author$project$Enrich$mkMove,
					player,
					_List_fromArray(
						[c]),
					1,
					$author$project$Action$ZDiscard,
					$author$project$Action$ZHand,
					true)
				]) : _List_fromArray(
				[
					A6(
					$author$project$Enrich$mkMove,
					player,
					_List_fromArray(
						[c]),
					1,
					A2(
						$author$project$Enrich$refZone,
						ctx,
						{card: c, instance: $elm$core$Maybe$Nothing, player: player}),
					$author$project$Action$ZHand,
					true)
				]);
		} else {
			return _List_fromArray(
				[
					A6(
					$author$project$Enrich$mkMove,
					player,
					bullets,
					A2($elm$core$Maybe$withDefault, 1, count),
					$author$project$Action$ZDiscard,
					$author$project$Action$ZHand,
					true)
				]);
		}
	});
var $author$project$Enrich$positionZone = function (position) {
	switch (position.$) {
		case 'ActiveSpot':
			return $author$project$Action$ZActive;
		case 'BenchSpot':
			return $author$project$Action$ZBench;
		default:
			return $author$project$Action$ZStadium;
	}
};
var $author$project$Enrich$returnedMoves = F3(
	function (ctx, player, cards) {
		return A2(
			$elm$core$List$map,
			function (r) {
				switch (r.$) {
					case 'ReturnedBuried':
						var c = r.a;
						return A6(
							$author$project$Enrich$mkMove,
							player,
							_List_fromArray(
								[c]),
							1,
							$author$project$Action$ZBuried,
							$author$project$Action$ZHand,
							true);
					case 'ReturnedPokemon':
						var iid = r.a;
						var c = r.b;
						return A6(
							$author$project$Enrich$mkMove,
							player,
							_List_fromArray(
								[c]),
							1,
							A3($author$project$Enrich$instanceZone, ctx, player, iid),
							$author$project$Action$ZHand,
							true);
					case 'ReturnedAttached':
						var iid = r.a;
						var c = r.b;
						return A6(
							$author$project$Enrich$mkMove,
							player,
							_List_fromArray(
								[c]),
							1,
							A3($author$project$Enrich$instanceZone, ctx, player, iid),
							$author$project$Action$ZHand,
							true);
					default:
						var c = r.a;
						return A6(
							$author$project$Enrich$mkMove,
							player,
							_List_fromArray(
								[c]),
							1,
							$author$project$Action$ZUnknown,
							$author$project$Action$ZHand,
							true);
				}
			},
			A3($author$project$Enrich$classifyReturned, ctx, player, cards));
	});
var $author$project$Enrich$selfShuffle = F3(
	function (ctx, player, card) {
		var user = A2(
			$author$project$Enrich$orElse,
			$elm$core$List$head(
				A3($author$project$Instances$benchOf, ctx.instances, player, card.id)),
			A3($author$project$Instances$activeOf, ctx.instances, player, card.id));
		var move = A6(
			$author$project$Enrich$mkMove,
			player,
			_List_fromArray(
				[card]),
			1,
			A2(
				$elm$core$Maybe$withDefault,
				$author$project$Action$ZBench,
				A2(
					$elm$core$Maybe$map,
					A2($author$project$Enrich$instanceZone, ctx, player),
					user)),
			$author$project$Action$ZDeck,
			true);
		return _Utils_update(
			move,
			{
				target: A2(
					$elm$core$Maybe$map,
					function (i) {
						return {
							card: card,
							copies: A3($author$project$Enrich$copiesInPlay, ctx, player, card.id),
							instance: i,
							label: '',
							line: 0,
							player: player
						};
					},
					user)
			});
	});
var $author$project$Enrich$splitFirst = F2(
	function (pred, list) {
		if (!list.b) {
			return _Utils_Tuple2($elm$core$Maybe$Nothing, _List_Nil);
		} else {
			var x = list.a;
			var xs = list.b;
			if (pred(x)) {
				return _Utils_Tuple2(
					$elm$core$Maybe$Just(x),
					xs);
			} else {
				var _v1 = A2($author$project$Enrich$splitFirst, pred, xs);
				var found = _v1.a;
				var rest = _v1.b;
				return _Utils_Tuple2(
					found,
					A2($elm$core$List$cons, x, rest));
			}
		}
	});
var $author$project$Enrich$actionMovesBase = F5(
	function (ctx, flags, isTop, bullets, action) {
		switch (action.$) {
			case 'OpeningDraw':
				var player = action.a.player;
				var count = action.a.count;
				return _List_fromArray(
					[
						A6($author$project$Enrich$mkMove, player, bullets, count, $author$project$Action$ZDeck, $author$project$Action$ZHand, false)
					]);
			case 'MulliganTaken':
				var player = action.a.player;
				return _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_Nil,
						ctx.handSize(player),
						$author$project$Action$ZHand,
						$author$project$Action$ZUnknown,
						false),
						A6($author$project$Enrich$mkMove, player, _List_Nil, 7, $author$project$Action$ZUnknown, $author$project$Action$ZHand, false)
					]);
			case 'Drew':
				var player = action.a.player;
				var card = action.a.card;
				return _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						$author$project$Enrich$maybeToList(card),
						1,
						$author$project$Action$ZDeck,
						$author$project$Action$ZHand,
						false)
					]);
			case 'DrewCount':
				var player = action.a.player;
				var count = action.a.count;
				return _List_fromArray(
					[
						A6($author$project$Enrich$mkMove, player, bullets, count, $author$project$Action$ZDeck, $author$project$Action$ZHand, false)
					]);
			case 'DrewCard':
				var player = action.a.player;
				var card = action.a.card;
				var andPlayed = action.a.andPlayed;
				if (andPlayed.$ === 'Nothing') {
					return _List_fromArray(
						[
							A6(
							$author$project$Enrich$mkMove,
							player,
							_List_fromArray(
								[card]),
							1,
							$author$project$Action$ZDeck,
							$author$project$Action$ZHand,
							false)
						]);
				} else {
					var position = andPlayed.a;
					return _List_fromArray(
						[
							A6(
							$author$project$Enrich$mkMove,
							player,
							_List_fromArray(
								[card]),
							1,
							$author$project$Action$ZDeck,
							$author$project$Enrich$positionZone(position),
							false)
						]);
				}
			case 'DrewAndPlayed':
				var player = action.a.player;
				var count = action.a.count;
				var position = action.a.position;
				return _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_Nil,
						count,
						$author$project$Action$ZDeck,
						$author$project$Enrich$positionZone(position),
						false)
					]);
			case 'CardAddedToHand':
				var card = action.a.card;
				var player = action.a.player;
				return (flags.fromPrizes && (!isTop)) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						$author$project$Enrich$maybeToList(card),
						1,
						$author$project$Action$ZPrizes,
						$author$project$Action$ZHand,
						false)
					]) : _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						$author$project$Enrich$maybeToList(card),
						1,
						$author$project$Action$ZUnknown,
						$author$project$Action$ZHand,
						true)
					]);
			case 'MovedToHand':
				var player = action.a.player;
				var card = action.a.card;
				var count = action.a.count;
				return ((!isTop) && flags.boardReturn) ? A3(
					$author$project$Enrich$returnedMoves,
					ctx,
					player,
					_Utils_ap(
						$author$project$Enrich$maybeToList(card),
						bullets)) : A5($author$project$Enrich$movedToHandMoves, ctx, player, card, count, bullets);
			case 'PlayedPokemon':
				var player = action.a.player;
				var card = action.a.card;
				var position = action.a.position;
				return A2(
					$elm$core$List$cons,
					A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						$author$project$Action$ZHand,
						$author$project$Enrich$positionZone(position),
						false),
					(ctx.isSetup && _Utils_eq(position, $author$project$Action$ActiveSpot)) ? _List_fromArray(
						[
							A6($author$project$Enrich$mkMove, player, _List_Nil, 6, $author$project$Action$ZDeck, $author$project$Action$ZPrizes, false)
						]) : _List_Nil);
			case 'PlayedStadium':
				var player = action.a.player;
				var card = action.a.card;
				return (isTop || $author$project$CardKnowledge$isPairedStadium(card.name)) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						$author$project$Action$ZHand,
						$author$project$Action$ZStadium,
						false)
					]) : _List_Nil;
			case 'PlayedTrainer':
				var player = action.a.player;
				var card = action.a.card;
				return (isTop && (_Utils_eq(card.id, card.name) && _Utils_eq(
					ctx.stadiumName,
					$elm$core$Maybe$Just(card.name)))) ? _List_Nil : _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						$author$project$Action$ZHand,
						$author$project$Action$ZDiscard,
						false)
					]);
			case 'Attached':
				var player = action.a.player;
				var item = action.a.item;
				var position = action.a.position;
				var target = action.a.target;
				return ((!isTop) && flags.boardAttach) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[item]),
						1,
						A3($author$project$Enrich$attachSourceZone, ctx, flags, player),
						$author$project$Enrich$positionZone(position),
						true)
					]) : (((!isTop) && flags.discardAttach) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[item]),
						1,
						$author$project$Action$ZDiscard,
						$author$project$Enrich$positionZone(position),
						true)
					]) : (((!isTop) && A2($elm$core$List$member, player, flags.deckAttachPlayers)) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[item]),
						1,
						$author$project$Action$ZDeck,
						$author$project$Enrich$positionZone(position),
						true)
					]) : _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[item]),
						1,
						$author$project$Action$ZHand,
						$author$project$Enrich$positionZone(position),
						false)
					])));
			case 'Evolved':
				var player = action.a.player;
				var from = action.a.from;
				var to = action.a.to;
				var position = action.a.position;
				return _List_fromArray(
					[
						((!isTop) && flags.deckEvolve) ? A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[to]),
						1,
						$author$project$Action$ZDeck,
						$author$project$Enrich$positionZone(position),
						true) : A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[to]),
						1,
						$author$project$Action$ZHand,
						$author$project$Enrich$positionZone(position),
						false),
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[from]),
						1,
						$author$project$Enrich$positionZone(position),
						$author$project$Action$ZBuried,
						false)
					]);
			case 'Devolved':
				var owner = action.a.owner;
				var to = action.a.to;
				return _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						owner,
						_List_fromArray(
							[to]),
						1,
						$author$project$Action$ZBuried,
						$author$project$Action$ZUnknown,
						false)
					]);
			case 'Discarded':
				var player = action.a.player;
				var count = action.a.count;
				return _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						A2($elm$core$Maybe$withDefault, player, flags.opponentDiscard),
						bullets,
						count,
						flags.deckDiscard ? $author$project$Action$ZDeck : $author$project$Action$ZHand,
						$author$project$Action$ZDiscard,
						flags.deckDiscard)
					]);
			case 'DiscardedCard':
				var player = action.a.player;
				var card = action.a.card;
				return isTop ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						$author$project$Action$ZHand,
						$author$project$Action$ZDiscard,
						false)
					]) : (flags.deckDiscard ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						$author$project$Action$ZDeck,
						$author$project$Action$ZDiscard,
						false)
					]) : (flags.handDiscard ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						$author$project$Action$ZHand,
						$author$project$Action$ZDiscard,
						false)
					]) : ((flags.isStadium || _Utils_eq(
					ctx.stadiumName,
					$elm$core$Maybe$Just(card.name))) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						$author$project$Action$ZStadium,
						$author$project$Action$ZDiscard,
						false)
					]) : (_Utils_eq(
					ctx.deckTop(player),
					$elm$core$Maybe$Just(card.id)) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						$author$project$Action$ZDeck,
						$author$project$Action$ZDiscard,
						false)
					]) : (A2(ctx.handHas, player, card.id) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						$author$project$Action$ZHand,
						$author$project$Action$ZDiscard,
						false)
					]) : _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						$author$project$Action$ZDeck,
						$author$project$Action$ZDiscard,
						true)
					]))))));
			case 'ShuffledInto':
				var player = action.a.player;
				var card = action.a.card;
				var count = action.a.count;
				var n = function () {
					if (card.$ === 'Just') {
						return 1;
					} else {
						return A2($elm$core$Maybe$withDefault, 1, count);
					}
				}();
				var cards = function () {
					if (card.$ === 'Just') {
						var c = card.a;
						return _List_fromArray(
							[c]);
					} else {
						return bullets;
					}
				}();
				if (flags.benchShuffle && (!isTop)) {
					return A3($author$project$Enrich$benchShuffleMoves, ctx, player, cards);
				} else {
					if (flags.ability) {
						var _v2 = flags.abilityCardId;
						if (_v2.$ === 'Just') {
							var abilityId = _v2.a;
							var _v3 = A2(
								$author$project$Enrich$splitFirst,
								function (c) {
									return _Utils_eq(c.id, abilityId);
								},
								cards);
							var self = _v3.a;
							var rest = _v3.b;
							var remaining = n - $elm$core$List$length(
								$author$project$Enrich$maybeToList(self));
							var _v4 = A2(
								$elm$core$List$partition,
								function (c) {
									return ctx.isPreEvo(c.id);
								},
								rest);
							var buried = _v4.a;
							var other = _v4.b;
							return A2(
								$elm$core$List$filterMap,
								$elm$core$Basics$identity,
								_List_fromArray(
									[
										A2(
										$elm$core$Maybe$map,
										function (c) {
											return A3($author$project$Enrich$selfShuffle, ctx, player, c);
										},
										self),
										$elm$core$List$isEmpty(buried) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
										A6(
											$author$project$Enrich$mkMove,
											player,
											buried,
											$elm$core$List$length(buried),
											$author$project$Action$ZBuried,
											$author$project$Action$ZDeck,
											true)),
										((remaining - $elm$core$List$length(buried)) > 0) ? $elm$core$Maybe$Just(
										A6(
											$author$project$Enrich$mkMove,
											player,
											other,
											remaining - $elm$core$List$length(buried),
											$author$project$Action$ZBench,
											$author$project$Action$ZDeck,
											true)) : $elm$core$Maybe$Nothing
									]));
						} else {
							return _List_fromArray(
								[
									A6($author$project$Enrich$mkMove, player, cards, n, $author$project$Action$ZUnknown, $author$project$Action$ZDeck, true)
								]);
						}
					} else {
						if (flags.discardShuffle) {
							return _List_fromArray(
								[
									A6($author$project$Enrich$mkMove, player, cards, n, $author$project$Action$ZDiscard, $author$project$Action$ZDeck, true)
								]);
						} else {
							if (_Utils_eq(card, $elm$core$Maybe$Nothing) && (!$elm$core$List$isEmpty(
								A4($author$project$Enrich$attachedShuffle, ctx, flags.attacker, player, cards)))) {
								var zone = A2(
									$elm$core$Maybe$withDefault,
									$author$project$Action$ZActive,
									A2(
										$elm$core$Maybe$map,
										function (_v5) {
											var iid = _v5.a;
											return A3($author$project$Enrich$instanceZone, ctx, player, iid);
										},
										$elm$core$List$head(
											A4($author$project$Enrich$attachedShuffle, ctx, flags.attacker, player, cards))));
								return _List_fromArray(
									[
										A6($author$project$Enrich$mkMove, player, cards, n, zone, $author$project$Action$ZDeck, true)
									]);
							} else {
								return _List_fromArray(
									[
										A6($author$project$Enrich$mkMove, player, cards, n, $author$project$Action$ZHand, $author$project$Action$ZDeck, false)
									]);
							}
						}
					}
				}
			case 'PutOnTop':
				var player = action.a.player;
				var card = action.a.card;
				return _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						$author$project$Action$ZHand,
						$author$project$Action$ZDeck,
						false)
					]);
			case 'PutOnBottom':
				var player = action.a.player;
				var card = action.a.card;
				var count = action.a.count;
				if (card.$ === 'Just') {
					var c = card.a;
					return _List_fromArray(
						[
							A6(
							$author$project$Enrich$mkMove,
							player,
							_List_fromArray(
								[c]),
							1,
							$author$project$Action$ZHand,
							$author$project$Action$ZDeck,
							false)
						]);
				} else {
					return _List_fromArray(
						[
							A6(
							$author$project$Enrich$mkMove,
							player,
							_List_Nil,
							A2($elm$core$Maybe$withDefault, 1, count),
							$author$project$Action$ZHand,
							$author$project$Action$ZDeck,
							false)
						]);
				}
			case 'MovedToDiscard':
				var owner = action.a.owner;
				var count = action.a.count;
				return isTop ? _List_fromArray(
					[
						A6($author$project$Enrich$mkMove, owner, _List_Nil, count, $author$project$Action$ZUnknown, $author$project$Action$ZDiscard, true)
					]) : _List_fromArray(
					[
						A6($author$project$Enrich$mkMove, owner, bullets, count, $author$project$Action$ZHand, $author$project$Action$ZDiscard, false)
					]);
			case 'CardDiscardedFrom':
				var card = action.a.card;
				var pokemon = action.a.pokemon;
				return _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						pokemon.player,
						_List_fromArray(
							[card]),
						1,
						A3($author$project$Enrich$boardOrBuried, ctx, pokemon, card),
						$author$project$Action$ZDiscard,
						false)
					]);
			case 'NCardsDiscardedFrom':
				var pokemon = action.a.pokemon;
				var count = action.a.count;
				var _v9 = A2(
					$elm$core$List$partition,
					function (c) {
						return ctx.isPreEvo(c.id);
					},
					bullets);
				var buried = _v9.a;
				var other = _v9.b;
				return A2(
					$elm$core$List$filterMap,
					$elm$core$Basics$identity,
					_List_fromArray(
						[
							$elm$core$List$isEmpty(buried) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
							A6(
								$author$project$Enrich$mkMove,
								pokemon.player,
								buried,
								$elm$core$List$length(buried),
								$author$project$Action$ZBuried,
								$author$project$Action$ZDiscard,
								false)),
							(((count - $elm$core$List$length(buried)) > 0) || $elm$core$List$isEmpty(bullets)) ? $elm$core$Maybe$Just(
							A6(
								$author$project$Enrich$mkMove,
								pokemon.player,
								other,
								count - $elm$core$List$length(buried),
								A2($author$project$Enrich$refZone, ctx, pokemon),
								$author$project$Action$ZDiscard,
								false)) : $elm$core$Maybe$Nothing
						]));
			case 'KnockedOut':
				var pokemon = action.a.pokemon;
				return _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						pokemon.player,
						_List_fromArray(
							[pokemon.card]),
						1,
						A2($author$project$Enrich$refZone, ctx, pokemon),
						$author$project$Action$ZDiscard,
						false)
					]);
			default:
				return _List_Nil;
		}
	});
var $author$project$Enrich$pokemonTarget = F2(
	function (ctx, ref) {
		return A2(
			$elm$core$Maybe$map,
			function (i) {
				return {
					card: ref.card,
					copies: A3($author$project$Enrich$copiesInPlay, ctx, ref.player, ref.card.id),
					instance: i,
					label: '',
					line: 0,
					player: ref.player
				};
			},
			ref.instance);
	});
var $author$project$Enrich$moveTargetOf = F2(
	function (ctx, action) {
		switch (action.$) {
			case 'Attached':
				var a = action.a;
				return A2($author$project$Enrich$pokemonTarget, ctx, a.target);
			case 'Evolved':
				var player = action.a.player;
				var from = action.a.from;
				var to = action.a.to;
				var instance = action.a.instance;
				return A2(
					$elm$core$Maybe$map,
					function (i) {
						return {
							card: to,
							copies: A3($author$project$Enrich$copiesInPlay, ctx, player, from.id),
							instance: i,
							label: '',
							line: 0,
							player: player
						};
					},
					instance);
			case 'CardDiscardedFrom':
				var pokemon = action.a.pokemon;
				return A2($author$project$Enrich$pokemonTarget, ctx, pokemon);
			case 'NCardsDiscardedFrom':
				var pokemon = action.a.pokemon;
				return A2($author$project$Enrich$pokemonTarget, ctx, pokemon);
			case 'KnockedOut':
				var pokemon = action.a.pokemon;
				return A2($author$project$Enrich$pokemonTarget, ctx, pokemon);
			case 'PlayedPokemon':
				var player = action.a.player;
				var card = action.a.card;
				return $elm$core$Maybe$Just(
					{
						card: card,
						copies: A3($author$project$Enrich$copiesInPlay, ctx, player, card.id) + 1,
						instance: ctx.instances.nextId,
						label: '',
						line: 0,
						player: player
					});
			case 'DrewCard':
				var player = action.a.player;
				var card = action.a.card;
				var andPlayed = action.a.andPlayed;
				return A2(
					$elm$core$Maybe$map,
					function (_v1) {
						return {
							card: card,
							copies: A3($author$project$Enrich$copiesInPlay, ctx, player, card.id) + 1,
							instance: ctx.instances.nextId,
							label: '',
							line: 0,
							player: player
						};
					},
					andPlayed);
			default:
				return $elm$core$Maybe$Nothing;
		}
	});
var $author$project$Enrich$nameToHandCards = F2(
	function (ctx, move) {
		return (!_Utils_eq(move.from, $author$project$Action$ZHand)) ? move : _Utils_update(
			move,
			{
				cards: A2(
					$elm$core$List$map,
					function (c) {
						return _Utils_eq(c.id, c.name) ? A2(
							$elm$core$Maybe$withDefault,
							c,
							A2(
								$elm$core$Maybe$map,
								function (i) {
									return _Utils_update(
										c,
										{id: i});
								},
								A2(ctx.handIdByName, move.player, c.name))) : c;
					},
					move.cards)
			});
	});
var $author$project$Enrich$actionMoves = F5(
	function (ctx, flags, isTop, bullets, action) {
		return A2(
			$elm$core$List$map,
			$author$project$Enrich$nameToHandCards(ctx),
			A2(
				$elm$core$List$map,
				function (m) {
					return _Utils_update(
						m,
						{
							target: A2(
								$author$project$Enrich$orElse,
								A2($author$project$Enrich$moveTargetOf, ctx, action),
								m.target)
						});
				},
				A5($author$project$Enrich$actionMovesBase, ctx, flags, isTop, bullets, action)));
	});
var $author$project$Enrich$bulletCardsOf = function (bullets) {
	return A2(
		$elm$core$List$concatMap,
		function (b) {
			var _v0 = b.action;
			if (_v0.$ === 'CardList') {
				var cards = _v0.a;
				return cards;
			} else {
				return _List_Nil;
			}
		},
		bullets);
};
var $author$project$Enrich$detailCards = function (detail) {
	var _v0 = $author$project$Enrich$bulletCardsOf(detail.bullets);
	if (!_v0.b) {
		return $author$project$Enrich$listedCards(detail);
	} else {
		var cards = _v0;
		return cards;
	}
};
var $author$project$Enrich$allBulletCards = function (group) {
	return A2($elm$core$List$concatMap, $author$project$Enrich$detailCards, group.details);
};
var $author$project$Enrich$isDeckDiscardGroup = $author$project$Enrich$has($author$project$CardKnowledge$DiscardsFromDeck);
var $author$project$Enrich$isDeckEvolveGroup = $author$project$Enrich$has($author$project$CardKnowledge$EvolvesFromDeck);
var $author$project$Enrich$isDiscardAttachGroup = $author$project$Enrich$has($author$project$CardKnowledge$AttachesFromDiscard);
var $author$project$Enrich$isOpponentHandDiscardGroup = $author$project$Enrich$has($author$project$CardKnowledge$DiscardsFromOpponentHand);
var $author$project$Enrich$otherPlayerName = F2(
	function (ctx, player) {
		return _Utils_eq(player, ctx.players.red) ? ctx.players.blue : ctx.players.red;
	});
var $author$project$Enrich$topPlayer = function (group) {
	var _v0 = group.action;
	switch (_v0.$) {
		case 'PlayedTrainer':
			var player = _v0.a.player;
			return $elm$core$Maybe$Just(player);
		case 'UsedAttack':
			var attacker = _v0.a.attacker;
			return $elm$core$Maybe$Just(attacker.player);
		default:
			return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Enrich$movesForGroup = F2(
	function (ctx, group) {
		var deckAttachPlayers = $author$project$Enrich$isDeckAttachAbilityGroup(group) ? A2(
			$elm$core$List$filterMap,
			function (d) {
				var _v4 = d.action;
				if (_v4.$ === 'Attached') {
					var player = _v4.a.player;
					return $elm$core$Maybe$Just(player);
				} else {
					return $elm$core$Maybe$Nothing;
				}
			},
			group.details) : A2(
			$elm$core$List$filterMap,
			function (d) {
				var _v5 = d.action;
				if (_v5.$ === 'ShuffledDeck') {
					var player = _v5.a.player;
					return $elm$core$Maybe$Just(player);
				} else {
					return $elm$core$Maybe$Nothing;
				}
			},
			group.details);
		var ability = $author$project$Enrich$isPokemonAbilityGroup(group);
		var flags = {
			ability: ability,
			abilityCardId: ability ? $author$project$Enrich$pokemonAbilityPlayedCardId(group) : $elm$core$Maybe$Nothing,
			activeAttach: $author$project$Enrich$isActiveAttachGroup(group),
			attachSources: A2($author$project$Enrich$attachSourcesOf, ctx, group),
			attacker: $author$project$Enrich$attackerInstance(group),
			benchShuffle: A2($author$project$Enrich$has, $author$project$CardKnowledge$ShufflesOpponentBench, group),
			boardAttach: $author$project$Enrich$isBoardAttachGroup(group),
			boardReturn: $author$project$Enrich$isBoardReturnGroup(group),
			deckAttachPlayers: deckAttachPlayers,
			deckDiscard: $author$project$Enrich$isDeckDiscardGroup(group),
			deckEvolve: $author$project$Enrich$isDeckEvolveGroup(group),
			discardAttach: $author$project$Enrich$isDiscardAttachGroup(group),
			discardShuffle: $author$project$Enrich$isDiscardShuffleGroup(group),
			fromPrizes: function () {
				var _v2 = group.action;
				if (_v2.$ === 'TookPrize') {
					return true;
				} else {
					return false;
				}
			}(),
			handDiscard: A2($author$project$Enrich$has, $author$project$CardKnowledge$DiscardsFromHand, group),
			isStadium: function () {
				var _v3 = group.action;
				if (_v3.$ === 'PlayedStadium') {
					return true;
				} else {
					return false;
				}
			}(),
			line: 0,
			opponentDiscard: $author$project$Enrich$isOpponentHandDiscardGroup(group) ? A2(
				$elm$core$Maybe$map,
				$author$project$Enrich$otherPlayerName(ctx),
				$author$project$Enrich$topPlayer(group)) : $elm$core$Maybe$Nothing
		};
		var detailMoves = F2(
			function (i, detail) {
				return A5(
					$author$project$Enrich$actionMoves,
					ctx,
					_Utils_update(
						flags,
						{line: i + 1}),
					false,
					$author$project$Enrich$detailCards(detail),
					detail.action);
			});
		var topMoves = function () {
			if (ability) {
				return _List_Nil;
			} else {
				var _v0 = group.action;
				switch (_v0.$) {
					case 'OpeningDraw':
						return A5(
							$author$project$Enrich$actionMoves,
							ctx,
							flags,
							true,
							$author$project$Enrich$allBulletCards(group),
							group.action);
					case 'TookPrize':
						var player = _v0.a.player;
						var count = _v0.a.count;
						var listed = $elm$core$List$length(
							A2(
								$elm$core$List$filter,
								function (d) {
									var _v1 = d.action;
									if (_v1.$ === 'CardAddedToHand') {
										return true;
									} else {
										return false;
									}
								},
								group.details));
						return (_Utils_cmp(count, listed) > 0) ? _List_fromArray(
							[
								A6($author$project$Enrich$mkMove, player, _List_Nil, count - listed, $author$project$Action$ZPrizes, $author$project$Action$ZUnknown, false)
							]) : _List_Nil;
					default:
						return A5($author$project$Enrich$actionMoves, ctx, flags, true, _List_Nil, group.action);
				}
			}
		}();
		return _Utils_ap(
			topMoves,
			$elm$core$List$concat(
				A2($elm$core$List$indexedMap, detailMoves, group.details)));
	});
var $author$project$Enrich$normalizeBothPlayersDraw = F2(
	function (ctx, group) {
		if (!A2($author$project$Enrich$has, $author$project$CardKnowledge$BothPlayersDraw, group)) {
			return group;
		} else {
			var fix = function (detail) {
				var _v0 = detail.action;
				switch (_v0.$) {
					case 'DrewCount':
						return A2(
							$author$project$Enrich$reattribute,
							$elm$core$List$isEmpty(detail.bullets) ? ctx.players.blue : ctx.players.red,
							detail);
					case 'Drew':
						var card = _v0.a.card;
						return A2(
							$author$project$Enrich$reattribute,
							(_Utils_eq(card, $elm$core$Maybe$Nothing) && $elm$core$List$isEmpty(detail.bullets)) ? ctx.players.blue : ctx.players.red,
							detail);
					default:
						return detail;
				}
			};
			return _Utils_update(
				group,
				{
					details: A2($elm$core$List$map, fix, group.details)
				});
		}
	});
var $author$project$Enrich$normalizeOpponentShuffle = F2(
	function (ctx, group) {
		var _v0 = _Utils_Tuple2(
			A2($author$project$Enrich$has, $author$project$CardKnowledge$ShufflesOpponentBench, group),
			group.action);
		if (_v0.a && (_v0.b.$ === 'UsedAttack')) {
			var attacker = _v0.b.a.attacker;
			var owner = _Utils_eq(attacker.player, ctx.players.red) ? ctx.players.blue : ctx.players.red;
			var fix = function (detail) {
				var _v1 = detail.action;
				if (_v1.$ === 'ShuffledInto') {
					var info = _v1.a;
					return _Utils_update(
						detail,
						{
							action: $author$project$Action$ShuffledInto(
								_Utils_update(
									info,
									{player: owner})),
							raw: A3($elm$core$String$replace, info.player + ' ', owner + ' ', detail.raw)
						});
				} else {
					return detail;
				}
			};
			return _Utils_update(
				group,
				{
					details: A2($elm$core$List$map, fix, group.details)
				});
		} else {
			return group;
		}
	});
var $author$project$Enrich$normalizePairedStadiums = function (group) {
	var fix = function (action) {
		if (action.$ === 'CardDiscardedFrom') {
			var card = action.a.card;
			var pokemon = action.a.pokemon;
			return ($author$project$CardKnowledge$isPairedStadium(card.name) && _Utils_eq(card.name, pokemon.card.name)) ? $author$project$Action$DiscardedCard(
				{card: card, player: pokemon.player}) : action;
		} else {
			return action;
		}
	};
	return _Utils_update(
		group,
		{
			action: fix(group.action),
			details: A2(
				$elm$core$List$map,
				function (d) {
					return _Utils_update(
						d,
						{
							action: fix(d.action)
						});
				},
				group.details)
		});
};
var $author$project$Enrich$actionTargets = F2(
	function (ctx, action) {
		var entry = F4(
			function (player, card, label, i) {
				return {
					card: card,
					copies: A3($author$project$Enrich$copiesInPlay, ctx, player, card.id),
					instance: i,
					label: label,
					line: 0,
					player: player
				};
			});
		var byInstance = F4(
			function (player, card, label, instance) {
				return A2(
					$elm$core$Maybe$withDefault,
					_List_Nil,
					A2(
						$elm$core$Maybe$map,
						function (i) {
							return _List_fromArray(
								[
									A4(entry, player, card, label, i)
								]);
						},
						instance));
			});
		var at = F2(
			function (label, ref) {
				return A2(
					$elm$core$Maybe$withDefault,
					_List_Nil,
					A2(
						$elm$core$Maybe$map,
						function (i) {
							return _List_fromArray(
								[
									A4(entry, ref.player, ref.card, label, i)
								]);
						},
						ref.instance));
			});
		switch (action.$) {
			case 'UsedAttack':
				var info = action.a;
				var _v1 = info.target;
				if (_v1.$ === 'Just') {
					var t = _v1.a;
					return A2(
						at,
						'attack target (' + ($elm$core$String$fromInt(t.damage) + ')'),
						t.defender);
				} else {
					return _List_Nil;
				}
			case 'TookDamage':
				var pokemon = action.a.pokemon;
				var amount = action.a.amount;
				return A2(
					at,
					'took ' + ($elm$core$String$fromInt(amount) + ' damage'),
					pokemon);
			case 'PoisonCheckupDamage':
				var pokemon = action.a.pokemon;
				var counters = action.a.counters;
				return A2(
					at,
					'poison, ' + ($elm$core$String$fromInt(counters) + ' counters'),
					pokemon);
			case 'HealedDamage':
				var pokemon = action.a.pokemon;
				var amount = action.a.amount;
				return A2(
					at,
					'healed ' + $elm$core$String$fromInt(amount),
					pokemon);
			case 'PlacedDamageCounters':
				var pokemon = action.a.pokemon;
				var count = action.a.count;
				return A2(
					at,
					'placed ' + ($elm$core$String$fromInt(count) + ' damage counters'),
					pokemon);
			case 'MovedDamageCounters':
				var count = action.a.count;
				var from = action.a.from;
				var to = action.a.to;
				return _Utils_ap(
					A2(
						at,
						'counters moved from (' + ($elm$core$String$fromInt(count) + ')'),
						from),
					A2(
						at,
						'counters moved to (' + ($elm$core$String$fromInt(count) + ')'),
						to));
			case 'ConditionApplied':
				var pokemon = action.a.pokemon;
				var condition = action.a.condition;
				return A2(at, 'now ' + condition, pokemon);
			case 'ConditionRemoved':
				var pokemon = action.a.pokemon;
				var condition = action.a.condition;
				return A2(at, 'no longer ' + condition, pokemon);
			case 'MovedToActive':
				var pokemon = action.a.pokemon;
				return A2(at, 'moved to active', pokemon);
			case 'Retreated':
				var player = action.a.player;
				var card = action.a.card;
				var instance = action.a.instance;
				return A4(byInstance, player, card, 'retreated', instance);
			case 'Devolved':
				var owner = action.a.owner;
				var from = action.a.from;
				var instance = action.a.instance;
				return A4(byInstance, owner, from, 'devolved', instance);
			case 'Switched':
				var player = action.a.player;
				var from = action.a.from;
				var to = action.a.to;
				var fromInstance = action.a.fromInstance;
				var toInstance = action.a.toInstance;
				return _Utils_ap(
					A4(byInstance, player, from, 'switched in', fromInstance),
					A4(byInstance, player, to, 'switched out', toInstance));
			default:
				return _List_Nil;
		}
	});
var $author$project$Enrich$pokemonTargets = F2(
	function (ctx, group) {
		return $elm$core$List$concat(
			A2(
				$elm$core$List$indexedMap,
				F2(
					function (line, action) {
						return A2(
							$elm$core$List$map,
							function (t) {
								return _Utils_update(
									t,
									{line: line});
							},
							_Utils_ap(
								$author$project$Enrich$maybeToList(
									A2($author$project$Enrich$moveTargetOf, ctx, action)),
								A2($author$project$Enrich$actionTargets, ctx, action)));
					}),
				A2(
					$elm$core$List$cons,
					group.action,
					A2(
						$elm$core$List$map,
						function ($) {
							return $.action;
						},
						group.details))));
	});
var $author$project$Enrich$problemsOf = F3(
	function (ctx, group, lineStates) {
		var problem = F2(
			function (line, message) {
				return {line: line, message: message};
			});
		var names = function (cards) {
			return $elm$core$List$isEmpty(cards) ? 'nothing' : A2(
				$elm$core$String$join,
				', ',
				A2(
					$elm$core$List$map,
					function (c) {
						return c.name + (' (' + (c.id + ')'));
					},
					cards));
		};
		var missing = F3(
			function (line, card, ref) {
				return _Utils_eq(ref.instance, $elm$core$Maybe$Nothing) ? _List_fromArray(
					[
						A2(problem, line, 'No ' + (card.name + (' of ' + (ref.player + '\'s is in play to apply this to.'))))
					]) : _List_Nil;
			});
		var lines = A2(
			$elm$core$List$cons,
			_Utils_Tuple3(0, group.action, _List_Nil),
			A2(
				$elm$core$List$indexedMap,
				F2(
					function (i, d) {
						return _Utils_Tuple3(
							i + 1,
							d.action,
							$author$project$Enrich$listedCards(d));
					}),
				group.details));
		var holdings = F2(
			function (state, iid) {
				return _Utils_Tuple2(
					ctx.attachedCards(iid),
					A2($author$project$Instances$preEvolutions, state, iid));
			});
		var koMismatch = F3(
			function (line, state, pokemon) {
				var _v5 = pokemon.instance;
				if (_v5.$ === 'Just') {
					var iid = _v5.a;
					var listed = $author$project$Enrich$listedInGroup(group);
					var _v6 = A2(holdings, state, iid);
					var attached = _v6.a;
					var under = _v6.b;
					return (A2(
						$elm$core$Dict$member,
						_Utils_Tuple2(line, 0),
						ctx.groupChoices) || (A2($author$project$Enrich$subsetOf, attached, listed) && A2(
						$author$project$Enrich$subsetOf,
						listed,
						_Utils_ap(attached, under)))) ? _List_Nil : _List_fromArray(
						[
							A2(
							problem,
							line,
							'The discards listed with this knock out don\'t match what we think this ' + (pokemon.card.name + (' holds. Listed: ' + (names(listed) + ('. Attached: ' + (names(attached) + ('. Underneath: ' + (names(under) + '.'))))))))
						]);
				} else {
					return _List_Nil;
				}
			});
		var discardMismatch = F4(
			function (line, state, pokemon, listed) {
				var _v3 = _Utils_Tuple2(pokemon.instance, group.action);
				switch (_v3.b.$) {
					case 'KnockedOut':
						return _List_Nil;
					case 'Retreated':
						return _List_Nil;
					default:
						if (_v3.a.$ === 'Just') {
							var iid = _v3.a.a;
							var _v4 = A2(holdings, state, iid);
							var attached = _v4.a;
							var under = _v4.b;
							return ($elm$core$List$isEmpty(listed) || A2(
								$author$project$Enrich$subsetOf,
								listed,
								_Utils_ap(attached, under))) ? _List_Nil : _List_fromArray(
								[
									A2(
									problem,
									line,
									names(listed) + (' ' + ((($elm$core$List$length(listed) === 1) ? 'isn\'t' : 'aren\'t') + (' recorded as attached to or under this ' + (pokemon.card.name + ('. Attached: ' + (names(attached) + ('. Underneath: ' + (names(under) + '.')))))))))
								]);
						} else {
							return _List_Nil;
						}
				}
			});
		var forLine = function (_v2) {
			var line = _v2.a;
			var action = _v2.b;
			var listed = _v2.c;
			var state = A2(
				$elm$core$Maybe$withDefault,
				ctx.instances,
				$elm$core$List$head(
					A2($elm$core$List$drop, line, lineStates)));
			switch (action.$) {
				case 'Attached':
					var a = action.a;
					return A3(missing, line, a.target.card, a.target);
				case 'KnockedOut':
					var pokemon = action.a.pokemon;
					return _Utils_ap(
						A3(missing, line, pokemon.card, pokemon),
						A3(koMismatch, line, state, pokemon));
				case 'TookDamage':
					var pokemon = action.a.pokemon;
					return A3(missing, line, pokemon.card, pokemon);
				case 'PoisonCheckupDamage':
					var pokemon = action.a.pokemon;
					return A3(missing, line, pokemon.card, pokemon);
				case 'HealedDamage':
					var pokemon = action.a.pokemon;
					return A3(missing, line, pokemon.card, pokemon);
				case 'PlacedDamageCounters':
					var pokemon = action.a.pokemon;
					return A3(missing, line, pokemon.card, pokemon);
				case 'MovedDamageCounters':
					var from = action.a.from;
					var to = action.a.to;
					return _Utils_ap(
						A3(missing, line, from.card, from),
						A3(missing, line, to.card, to));
				case 'UsedAttack':
					var target = action.a.target;
					if (target.$ === 'Just') {
						var t = target.a;
						return A3(missing, line, t.defender.card, t.defender);
					} else {
						return _List_Nil;
					}
				case 'Evolved':
					var e = action.a;
					return _Utils_eq(e.instance, $elm$core$Maybe$Nothing) ? _List_fromArray(
						[
							A2(problem, line, 'No ' + (e.from.name + (' of ' + (e.player + '\'s is in play to evolve.'))))
						]) : _List_Nil;
				case 'Devolved':
					var d = action.a;
					return _Utils_eq(d.instance, $elm$core$Maybe$Nothing) ? _List_fromArray(
						[
							A2(problem, line, 'No ' + (d.from.name + (' of ' + (d.owner + '\'s is in play to devolve.'))))
						]) : _List_Nil;
				case 'Retreated':
					var r = action.a;
					return _Utils_eq(r.instance, $elm$core$Maybe$Nothing) ? _List_fromArray(
						[
							A2(problem, line, 'No ' + (r.card.name + (' of ' + (r.player + '\'s is Active to retreat.'))))
						]) : _List_Nil;
				case 'Switched':
					var sw = action.a;
					return _Utils_eq(sw.fromInstance, $elm$core$Maybe$Nothing) ? _List_fromArray(
						[
							A2(problem, line, 'No ' + (sw.from.name + (' of ' + (sw.player + '\'s is on the Bench to switch in.'))))
						]) : _List_Nil;
				case 'ConditionApplied':
					var pokemon = action.a.pokemon;
					return A3(missing, line, pokemon.card, pokemon);
				case 'ConditionRemoved':
					var pokemon = action.a.pokemon;
					return A3(missing, line, pokemon.card, pokemon);
				case 'CardDiscardedFrom':
					var d = action.a;
					return A4(
						discardMismatch,
						line,
						state,
						d.pokemon,
						_List_fromArray(
							[d.card]));
				case 'NCardsDiscardedFrom':
					var d = action.a;
					return A4(discardMismatch, line, state, d.pokemon, listed);
				default:
					return _List_Nil;
			}
		};
		return A2($elm$core$List$concatMap, forLine, lines);
	});
var $author$project$Enrich$ordinalKey = function (action) {
	switch (action.$) {
		case 'TookDamage':
			var pokemon = action.a.pokemon;
			return $elm$core$Maybe$Just(
				_Utils_Tuple2(pokemon.player, pokemon.card.id));
		case 'PlacedDamageCounters':
			var pokemon = action.a.pokemon;
			return $elm$core$Maybe$Just(
				_Utils_Tuple2(pokemon.player, pokemon.card.id));
		default:
			return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Instances$benchPromotion = F3(
	function (state, player, cardId) {
		var benchList = A3($author$project$Instances$benchOf, state, player, cardId);
		var _v0 = A2(
			$elm$core$Dict$get,
			_Utils_Tuple2(player, cardId),
			state.lastMoved);
		if (_v0.$ === 'Just') {
			var rid = _v0.a;
			var _v1 = A2(
				$elm$core$List$filter,
				function (iid) {
					return !_Utils_eq(iid, rid);
				},
				benchList);
			if (_v1.b) {
				var first = _v1.a;
				return $elm$core$Maybe$Just(first);
			} else {
				return $elm$core$List$head(benchList);
			}
		} else {
			return $elm$core$List$head(benchList);
		}
	});
var $author$project$Enrich$fill = F2(
	function (resolved, existing) {
		return A2($author$project$Enrich$orElse, resolved, existing);
	});
var $author$project$Instances$nthInstance = F4(
	function (player, cardId, n, state) {
		return $elm$core$List$head(
			A2(
				$elm$core$List$drop,
				n,
				_Utils_ap(
					A2(
						$elm$core$List$filterMap,
						$elm$core$Basics$identity,
						_List_fromArray(
							[
								A3($author$project$Instances$activeOf, state, player, cardId)
							])),
					A3($author$project$Instances$benchOf, state, player, cardId))));
	});
var $author$project$Instances$firstInstance = F3(
	function (player, cardId, state) {
		return A4($author$project$Instances$nthInstance, player, cardId, 0, state);
	});
var $author$project$Enrich$knockedOutCopy = F2(
	function (env, pokemon) {
		var copies = _Utils_ap(
			A2(
				$elm$core$List$filterMap,
				$elm$core$Basics$identity,
				_List_fromArray(
					[
						A3($author$project$Instances$activeOf, env.now, pokemon.player, pokemon.card.id)
					])),
			A3($author$project$Instances$benchOf, env.now, pokemon.player, pokemon.card.id));
		var _v0 = A4(
			$author$project$Enrich$fittingKnockOut,
			env.attached,
			$author$project$Instances$preEvolutions(env.now),
			env.listed,
			copies);
		if (_v0.b) {
			var fitting = _v0.a;
			return $elm$core$Maybe$Just(fitting);
		} else {
			return $elm$core$List$head(copies);
		}
	});
var $author$project$Enrich$knockedOutFor = F2(
	function (env, pokemon) {
		var _v0 = env.knockedOut;
		if (_v0.$ === 'Just') {
			var _v1 = _v0.a;
			var player = _v1.a;
			var cardId = _v1.b;
			var iid = _v1.c;
			return (_Utils_eq(player, pokemon.player) && _Utils_eq(cardId, pokemon.card.id)) ? $elm$core$Maybe$Just(iid) : $elm$core$Maybe$Nothing;
		} else {
			return $elm$core$Maybe$Nothing;
		}
	});
var $author$project$Instances$nthBenchInstance = F4(
	function (player, cardId, n, state) {
		return $elm$core$List$head(
			A2(
				$elm$core$List$drop,
				n,
				_Utils_ap(
					A3($author$project$Instances$benchOf, state, player, cardId),
					A2(
						$elm$core$List$filterMap,
						$elm$core$Basics$identity,
						_List_fromArray(
							[
								A3($author$project$Instances$activeOf, state, player, cardId)
							])))));
	});
var $author$project$Enrich$nthOrLast = F4(
	function (pick, state, ref, n) {
		nthOrLast:
		while (true) {
			var _v0 = A4(pick, ref.player, ref.card.id, n, state);
			if (_v0.$ === 'Just') {
				var iid = _v0.a;
				return $elm$core$Maybe$Just(iid);
			} else {
				if (n > 0) {
					var $temp$pick = pick,
						$temp$state = state,
						$temp$ref = ref,
						$temp$n = n - 1;
					pick = $temp$pick;
					state = $temp$state;
					ref = $temp$ref;
					n = $temp$n;
					continue nthOrLast;
				} else {
					return $elm$core$Maybe$Nothing;
				}
			}
		}
	});
var $author$project$Enrich$ownerOf = F2(
	function (env, ref) {
		var playerHas = function (player) {
			return !_Utils_eq(
				A3($author$project$Instances$firstInstance, player, ref.card.id, env.post),
				$elm$core$Maybe$Nothing);
		};
		var other = _Utils_eq(ref.player, env.players.red) ? env.players.blue : env.players.red;
		return (playerHas(ref.player) || (!playerHas(other))) ? ref : _Utils_update(
			ref,
			{player: other});
	});
var $author$project$Enrich$retreatedFor = F2(
	function (env, pokemon) {
		var _v0 = env.retreated;
		if (_v0.$ === 'Just') {
			var _v1 = _v0.a;
			var player = _v1.a;
			var cardId = _v1.b;
			var iid = _v1.c;
			return (_Utils_eq(player, pokemon.player) && _Utils_eq(cardId, pokemon.card.id)) ? $elm$core$Maybe$Just(iid) : $elm$core$Maybe$Nothing;
		} else {
			return $elm$core$Maybe$Nothing;
		}
	});
var $author$project$Enrich$resolveAction = F4(
	function (env, isTop, n, action) {
		var set = F2(
			function (resolved, ref) {
				return _Utils_update(
					ref,
					{
						instance: A2($author$project$Enrich$fill, resolved, ref.instance)
					});
			});
		var first = F2(
			function (state, ref) {
				return A3($author$project$Instances$firstInstance, ref.player, ref.card.id, state);
			});
		switch (action.$) {
			case 'UsedAttack':
				var info0 = action.a;
				var info = _Utils_update(
					info0,
					{
						attacker: A2(
							set,
							A2(
								$author$project$Enrich$orElse,
								A2(first, env.now, info0.attacker),
								A3($author$project$Instances$activeOf, env.now, info0.attacker.player, info0.attacker.card.id)),
							info0.attacker)
					});
				var _v1 = info.target;
				if (_v1.$ === 'Just') {
					var t = _v1.a;
					return $author$project$Action$UsedAttack(
						_Utils_update(
							info,
							{
								target: $elm$core$Maybe$Just(
									_Utils_update(
										t,
										{
											defender: A2(
												set,
												A2(first, env.post, t.defender),
												t.defender)
										}))
							}));
				} else {
					return $author$project$Action$UsedAttack(info);
				}
			case 'TookDamage':
				var pokemon = action.a.pokemon;
				var amount = action.a.amount;
				var target = isTop ? A2(first, env.post, pokemon) : ((_Utils_eq(
					env.defenderOwner,
					$elm$core$Maybe$Just(pokemon.player)) && (!$elm$core$List$isEmpty(
					A3($author$project$Instances$benchOf, env.post, pokemon.player, pokemon.card.id)))) ? A4($author$project$Enrich$nthOrLast, $author$project$Instances$nthBenchInstance, env.post, pokemon, n) : A4($author$project$Enrich$nthOrLast, $author$project$Instances$nthInstance, env.post, pokemon, n));
				return $author$project$Action$TookDamage(
					{
						amount: amount,
						pokemon: A2(set, target, pokemon)
					});
			case 'PoisonCheckupDamage':
				var pokemon = action.a.pokemon;
				var counters = action.a.counters;
				return $author$project$Action$PoisonCheckupDamage(
					{
						counters: counters,
						pokemon: A2(
							set,
							A2(first, env.post, pokemon),
							pokemon)
					});
			case 'HealedDamage':
				var pokemon = action.a.pokemon;
				var amount = action.a.amount;
				return $author$project$Action$HealedDamage(
					{
						amount: amount,
						pokemon: A2(
							set,
							A2(first, env.post, pokemon),
							pokemon)
					});
			case 'PlacedDamageCounters':
				var info = action.a;
				var pokemon = A2($author$project$Enrich$ownerOf, env, info.pokemon);
				var player = info.player;
				var count = info.count;
				var target = function () {
					var _v2 = env.countersAt;
					switch (_v2.$) {
						case 'ActiveOnly':
							return A2(
								$author$project$Enrich$orElse,
								A4($author$project$Enrich$nthOrLast, $author$project$Instances$nthInstance, env.post, pokemon, n),
								A3($author$project$Instances$activeOf, env.post, pokemon.player, pokemon.card.id));
						case 'BenchOnly':
							return $elm$core$List$isEmpty(
								A3($author$project$Instances$benchOf, env.post, pokemon.player, pokemon.card.id)) ? A4($author$project$Enrich$nthOrLast, $author$project$Instances$nthBenchInstance, env.post, pokemon, n) : A2(
								$author$project$Enrich$orElse,
								$elm$core$List$head(
									$elm$core$List$reverse(
										A3($author$project$Instances$benchOf, env.post, pokemon.player, pokemon.card.id))),
								$elm$core$List$head(
									A2(
										$elm$core$List$drop,
										n,
										A3($author$project$Instances$benchOf, env.post, pokemon.player, pokemon.card.id))));
						default:
							return A4($author$project$Enrich$nthOrLast, $author$project$Instances$nthBenchInstance, env.post, pokemon, n);
					}
				}();
				return $author$project$Action$PlacedDamageCounters(
					{
						count: count,
						player: player,
						pokemon: A2(set, target, pokemon)
					});
			case 'MovedDamageCounters':
				var info = action.a;
				var to = A2($author$project$Enrich$ownerOf, env, info.to);
				var player = info.player;
				var from = A2($author$project$Enrich$ownerOf, env, info.from);
				var count = info.count;
				var copiesOf = function (ref) {
					return _Utils_ap(
						A2(
							$elm$core$List$filterMap,
							$elm$core$Basics$identity,
							_List_fromArray(
								[
									A3($author$project$Instances$activeOf, env.post, ref.player, ref.card.id)
								])),
						A3($author$project$Instances$benchOf, env.post, ref.player, ref.card.id));
				};
				var ref_fromPick = $elm$core$List$head(
					A2(
						$elm$core$List$filter,
						function (iid) {
							return _Utils_cmp(
								env.damageOf(iid),
								count * 10) > -1;
						},
						copiesOf(from)));
				var fromInstance = function () {
					if (ref_fromPick.$ === 'Just') {
						var iid = ref_fromPick.a;
						return $elm$core$Maybe$Just(iid);
					} else {
						return A2(first, env.post, from);
					}
				}();
				var toInstance = A2(
					$author$project$Enrich$orElse,
					A2(first, env.post, to),
					$elm$core$List$head(
						A2(
							$elm$core$List$filter,
							function (iid) {
								return !_Utils_eq(
									$elm$core$Maybe$Just(iid),
									A2($author$project$Enrich$orElse, fromInstance, info.from.instance));
							},
							copiesOf(to))));
				return $author$project$Action$MovedDamageCounters(
					{
						count: count,
						from: A2(set, fromInstance, from),
						player: player,
						to: A2(set, toInstance, to)
					});
			case 'KnockedOut':
				var pokemon = action.a.pokemon;
				return $author$project$Action$KnockedOut(
					{
						pokemon: A2(
							set,
							A2($author$project$Enrich$knockedOutCopy, env, pokemon),
							pokemon)
					});
			case 'ConditionApplied':
				var pokemon = action.a.pokemon;
				var condition = action.a.condition;
				return $author$project$Action$ConditionApplied(
					{
						condition: condition,
						pokemon: A2(
							set,
							A3($author$project$Instances$activeOf, env.post, pokemon.player, pokemon.card.id),
							pokemon)
					});
			case 'ConditionRemoved':
				var pokemon = action.a.pokemon;
				var condition = action.a.condition;
				return $author$project$Action$ConditionRemoved(
					{
						condition: condition,
						pokemon: A2(
							set,
							A3($author$project$Instances$activeOf, env.post, pokemon.player, pokemon.card.id),
							pokemon)
					});
			case 'MovedToActive':
				var pokemon = action.a.pokemon;
				return (!_Utils_eq(
					A3($author$project$Instances$activeOf, env.now, pokemon.player, pokemon.card.id),
					$elm$core$Maybe$Nothing)) ? action : $author$project$Action$MovedToActive(
					{
						pokemon: A2(
							set,
							A3($author$project$Instances$benchPromotion, env.now, pokemon.player, pokemon.card.id),
							pokemon)
					});
			case 'Attached':
				var info = action.a;
				var benchCopies = A3($author$project$Instances$benchOf, env.post, info.target.player, info.target.card.id);
				var activeCopy = A2(
					$elm$core$List$filterMap,
					$elm$core$Basics$identity,
					_List_fromArray(
						[
							A3($author$project$Instances$activeOf, env.post, info.target.player, info.target.card.id)
						]));
				var ordered = function () {
					var _v6 = info.position;
					if (_v6.$ === 'BenchSpot') {
						return _Utils_ap(benchCopies, activeCopy);
					} else {
						return _Utils_ap(activeCopy, benchCopies);
					}
				}();
				var allowed = function () {
					var _v4 = A2($elm$core$Dict$get, env.line, env.soleHolders);
					if (_v4.$ === 'Just') {
						var holder = _v4.a;
						var _v5 = A2(
							$elm$core$List$filter,
							function (iid) {
								return !_Utils_eq(iid, holder);
							},
							ordered);
						if (!_v5.b) {
							return ordered;
						} else {
							var others = _v5;
							return others;
						}
					} else {
						return ordered;
					}
				}();
				return $author$project$Action$Attached(
					_Utils_update(
						info,
						{
							target: A2(
								set,
								env.newestCopy ? $elm$core$List$maximum(allowed) : $elm$core$List$head(allowed),
								info.target)
						}));
			case 'CardDiscardedFrom':
				var card = action.a.card;
				var pokemon = action.a.pokemon;
				var candidates = _Utils_ap(
					A2(
						$elm$core$List$filterMap,
						$elm$core$Basics$identity,
						_List_fromArray(
							[
								A3($author$project$Instances$activeOf, env.now, pokemon.player, pokemon.card.id)
							])),
					A3($author$project$Instances$benchOf, env.now, pokemon.player, pokemon.card.id));
				var holder = A2(
					$author$project$Enrich$orElse,
					$elm$core$List$head(candidates),
					$elm$core$List$head(
						A2(
							$elm$core$List$filter,
							function (iid) {
								return A2(env.holds, iid, card.name);
							},
							candidates)));
				return $author$project$Action$CardDiscardedFrom(
					{
						card: card,
						pokemon: A2(
							set,
							A2(
								$author$project$Enrich$orElse,
								holder,
								A2(
									$author$project$Enrich$orElse,
									A2($author$project$Enrich$retreatedFor, env, pokemon),
									A2($author$project$Enrich$knockedOutFor, env, pokemon))),
							pokemon)
					});
			case 'NCardsDiscardedFrom':
				var pokemon = action.a.pokemon;
				var count = action.a.count;
				var holdsAll = function (iid) {
					return (!$elm$core$List$isEmpty(env.lineListed)) && A2(
						$author$project$Enrich$subsetOf,
						env.lineListed,
						_Utils_ap(
							env.attached(iid),
							A2($author$project$Instances$preEvolutions, env.pre, iid)));
				};
				var copies = _Utils_ap(
					A2(
						$elm$core$List$filterMap,
						$elm$core$Basics$identity,
						_List_fromArray(
							[
								A3($author$project$Instances$activeOf, env.pre, pokemon.player, pokemon.card.id)
							])),
					A3($author$project$Instances$benchOf, env.pre, pokemon.player, pokemon.card.id));
				return $author$project$Action$NCardsDiscardedFrom(
					{
						count: count,
						pokemon: A2(
							set,
							A2(
								$author$project$Enrich$orElse,
								A2(
									$author$project$Enrich$orElse,
									A2(first, env.pre, pokemon),
									A3($author$project$Instances$activeOf, env.pre, pokemon.player, pokemon.card.id)),
								A2(
									$author$project$Enrich$orElse,
									$elm$core$List$head(
										A2($elm$core$List$filter, holdsAll, copies)),
									A2(
										$author$project$Enrich$orElse,
										A2($author$project$Enrich$retreatedFor, env, pokemon),
										A2($author$project$Enrich$knockedOutFor, env, pokemon)))),
							pokemon)
					});
			case 'Devolved':
				var info = action.a;
				var devolvesTo = function (iid) {
					return _Utils_eq(
						A2(
							$elm$core$Maybe$map,
							function ($) {
								return $.id;
							},
							$elm$core$List$head(
								A2($author$project$Instances$preEvolutions, env.now, iid))),
						$elm$core$Maybe$Just(info.to.id));
				};
				var copies = function () {
					var _v7 = info.position;
					if (_v7.$ === 'BenchSpot') {
						return A3($author$project$Instances$benchOf, env.now, info.owner, info.from.id);
					} else {
						return A2(
							$elm$core$List$filterMap,
							$elm$core$Basics$identity,
							_List_fromArray(
								[
									A3($author$project$Instances$activeOf, env.now, info.owner, info.from.id)
								]));
					}
				}();
				return $author$project$Action$Devolved(
					_Utils_update(
						info,
						{
							instance: A2(
								$author$project$Enrich$fill,
								A2(
									$author$project$Enrich$orElse,
									$elm$core$List$head(copies),
									$elm$core$List$head(
										A2($elm$core$List$filter, devolvesTo, copies))),
								info.instance)
						}));
			case 'Evolved':
				var info = action.a;
				return $author$project$Action$Evolved(
					_Utils_update(
						info,
						{
							instance: A2(
								$author$project$Enrich$fill,
								function () {
									var _v8 = info.position;
									if (_v8.$ === 'BenchSpot') {
										return $elm$core$List$head(
											A3($author$project$Instances$benchOf, env.now, info.player, info.from.id));
									} else {
										return A3($author$project$Instances$activeOf, env.now, info.player, info.from.id);
									}
								}(),
								info.instance)
						}));
			case 'Retreated':
				var info = action.a;
				return $author$project$Action$Retreated(
					_Utils_update(
						info,
						{
							instance: A2(
								$author$project$Enrich$fill,
								A3($author$project$Instances$activeOf, env.now, info.player, info.card.id),
								info.instance)
						}));
			case 'Switched':
				var info = action.a;
				return $author$project$Action$Switched(
					_Utils_update(
						info,
						{
							fromInstance: A2(
								$author$project$Enrich$fill,
								A3($author$project$Instances$benchPromotion, env.now, info.player, info.from.id),
								info.fromInstance),
							toInstance: A2(
								$author$project$Enrich$fill,
								$elm$core$String$isEmpty(info.to.id) ? $elm$core$Maybe$Nothing : A3($author$project$Instances$activeOf, env.now, info.player, info.to.id),
								info.toInstance)
						}));
			default:
				return action;
		}
	});
var $author$project$Enrich$resolveWith = F3(
	function (ctx, post, group) {
		var pre = ctx.instances;
		var topEnv = {
			attached: ctx.attachedCards,
			countersAt: $author$project$Enrich$countersWhereOf(group),
			damageOf: ctx.damageOf,
			defenderOwner: $author$project$Enrich$defenderOwnerOf(group.action),
			holds: F2(
				function (iid, cardId) {
					return A2(ctx.attachmentCount, iid, cardId) > 0;
				}),
			knockedOut: $elm$core$Maybe$Nothing,
			line: 0,
			lineListed: _List_Nil,
			listed: $author$project$Enrich$listedInGroup(group),
			newestCopy: A2($author$project$Enrich$has, $author$project$CardKnowledge$AttachesToNewestCopy, group),
			now: pre,
			onePokemon: A2($author$project$Enrich$has, $author$project$CardKnowledge$AttachesToOnePokemon, group),
			players: ctx.players,
			post: post,
			pre: pre,
			retreated: $elm$core$Maybe$Nothing,
			soleHolders: A2($author$project$Enrich$soleHoldersOf, ctx, group)
		};
		var topAction = A4($author$project$Enrich$resolveAction, topEnv, true, 0, group.action);
		var retreated = function () {
			if (topAction.$ === 'Retreated') {
				var player = topAction.a.player;
				var card = topAction.a.card;
				var instance = topAction.a.instance;
				return A2(
					$elm$core$Maybe$map,
					function (iid) {
						return _Utils_Tuple3(player, card.id, iid);
					},
					instance);
			} else {
				return $elm$core$Maybe$Nothing;
			}
		}();
		var knockedOut = function () {
			if (topAction.$ === 'KnockedOut') {
				var pokemon = topAction.a.pokemon;
				return A2(
					$elm$core$Maybe$map,
					function (iid) {
						return _Utils_Tuple3(pokemon.player, pokemon.card.id, iid);
					},
					pokemon.instance);
			} else {
				return $elm$core$Maybe$Nothing;
			}
		}();
		var afterTop = A2($author$project$Instances$applyActionToInstances, topAction, pre);
		var folded = A3(
			$elm$core$List$foldl,
			F2(
				function (detail, _v0) {
					var acc = _v0.acc;
					var now = _v0.now;
					var counts = _v0.counts;
					var states = _v0.states;
					var linked = function () {
						var _v2 = _Utils_Tuple2(topEnv.onePokemon, detail.action);
						if (_v2.a && (_v2.b.$ === 'Attached')) {
							var info = _v2.b.a;
							return _Utils_eq(info.target.instance, $elm$core$Maybe$Nothing) ? A2(
								$elm$core$Maybe$withDefault,
								detail,
								A2(
									$elm$core$Maybe$map,
									function (iid) {
										return _Utils_update(
											detail,
											{
												action: $author$project$Action$Attached(
													_Utils_update(
														info,
														{
															target: function (t) {
																return _Utils_update(
																	t,
																	{
																		instance: $elm$core$Maybe$Just(iid)
																	});
															}(info.target)
														}))
											});
									},
									$elm$core$List$head(
										A2(
											$elm$core$List$filterMap,
											function (d) {
												var _v3 = d.action;
												if (_v3.$ === 'Attached') {
													var earlier = _v3.a;
													return (_Utils_eq(earlier.target.player, info.target.player) && _Utils_eq(earlier.target.card.id, info.target.card.id)) ? earlier.target.instance : $elm$core$Maybe$Nothing;
												} else {
													return $elm$core$Maybe$Nothing;
												}
											},
											acc)))) : detail;
						} else {
							return detail;
						}
					}();
					var key = $author$project$Enrich$ordinalKey(detail.action);
					var n = A2(
						$elm$core$Maybe$withDefault,
						0,
						A2(
							$elm$core$Maybe$andThen,
							function (k) {
								return A2($elm$core$Dict$get, k, counts);
							},
							key));
					var resolved = _Utils_update(
						linked,
						{
							action: A4(
								$author$project$Enrich$resolveAction,
								_Utils_update(
									topEnv,
									{
										knockedOut: knockedOut,
										line: $elm$core$List$length(acc) + 1,
										lineListed: $author$project$Enrich$listedCards(detail),
										now: now,
										retreated: retreated
									}),
								false,
								n,
								linked.action)
						});
					var nextNow = A3(
						$elm$core$List$foldl,
						F2(
							function (bullet, st) {
								return A2($author$project$Instances$applyActionToInstances, bullet.action, st);
							}),
						A2($author$project$Instances$applyDetailToInstances, resolved, now),
						resolved.bullets);
					var nextCounts = function () {
						if (key.$ === 'Just') {
							var k = key.a;
							return A3($elm$core$Dict$insert, k, n + 1, counts);
						} else {
							return counts;
						}
					}();
					return {
						acc: _Utils_ap(
							acc,
							_List_fromArray(
								[resolved])),
						counts: nextCounts,
						now: nextNow,
						states: _Utils_ap(
							states,
							_List_fromArray(
								[now]))
					};
				}),
			{
				acc: _List_Nil,
				counts: $elm$core$Dict$empty,
				now: afterTop,
				states: _List_fromArray(
					[pre])
			},
			group.details);
		return _Utils_Tuple3(
			_Utils_update(
				group,
				{action: topAction, details: folded.acc}),
			folded.now,
			folded.states);
	});
var $author$project$Enrich$resolveTargets = F2(
	function (ctx, group) {
		var _v0 = A3($author$project$Enrich$resolveWith, ctx, ctx.instances, group);
		var post = _v0.b;
		var _v1 = A3($author$project$Enrich$resolveWith, ctx, post, group);
		var resolved = _v1.a;
		var lineStates = _v1.c;
		return _Utils_Tuple2(
			resolved,
			_Utils_Tuple2(post, lineStates));
	});
var $author$project$Enrich$unknownCardsInHand = F2(
	function (ctx, moves) {
		var unknownCount = $elm$core$List$sum(
			A2(
				$elm$core$List$map,
				function ($) {
					return $.count;
				},
				A2(
					$elm$core$List$filter,
					function (m) {
						return _Utils_eq(m.to, $author$project$Action$ZHand) && (_Utils_eq(m.player, ctx.players.red) && $elm$core$List$isEmpty(m.cards));
					},
					moves)));
		return ((unknownCount > 0) && (!ctx.isSetup)) ? _List_fromArray(
			[
				{
				line: 0,
				message: $elm$core$String$fromInt(unknownCount) + (' unknown card(s) went into ' + (ctx.players.red + '\'s hand, but their own cards are always shown: a line is probably credited to the wrong player.'))
			}
			]) : _List_Nil;
	});
var $author$project$Enrich$enrichGroup = F2(
	function (ctx, raw) {
		var corrected = A2(
			$author$project$Enrich$correctDiscardOwners,
			ctx,
			A2(
				$author$project$Enrich$correctGroupPlayers,
				ctx,
				$author$project$Enrich$correctDevolutionOwners(
					A2(
						$author$project$Enrich$correctStadiumActivation,
						ctx,
						A2(
							$author$project$Enrich$normalizeOpponentShuffle,
							ctx,
							A2(
								$author$project$Enrich$normalizeBothPlayersDraw,
								ctx,
								$author$project$Enrich$normalizePairedStadiums(raw)))))));
		var guessed = A2($author$project$Enrich$resolveTargets, ctx, corrected);
		var _v0 = function () {
			if ($elm$core$Dict$isEmpty(ctx.groupChoices)) {
				return _Utils_Tuple3(guessed.a, guessed.b.a, guessed.b.b);
			} else {
				var _v1 = A2(
					$author$project$Enrich$resolveTargets,
					ctx,
					A2($author$project$Enrich$applyChoices, ctx, corrected));
				var g = _v1.a;
				var _v2 = _v1.b;
				var p = _v2.a;
				var ls = _v2.b;
				return _Utils_Tuple3(g, p, ls);
			}
		}();
		var group = _v0.a;
		var postState = _v0.b;
		var lineStates = _v0.c;
		var moves = A2($author$project$Enrich$movesForGroup, ctx, group);
		var leftPlay = A2(
			$elm$core$List$filterMap,
			function (m) {
				return A2(
					$elm$core$Maybe$map,
					function (t) {
						return A2($author$project$Action$LeftPlay, m.player, t.instance);
					},
					m.target);
			},
			A2(
				$elm$core$List$filter,
				function (m) {
					return (_Utils_eq(m.from, $author$project$Action$ZBench) || _Utils_eq(m.from, $author$project$Action$ZActive)) && _Utils_eq(m.to, $author$project$Action$ZDeck);
				},
				moves));
		return _Utils_update(
			group,
			{
				choicePoints: _Utils_ap(
					A2($author$project$Enrich$attachSourceChoices, ctx, group),
					A5($author$project$Enrich$choicePointsOf, ctx, guessed.a, group, postState, lineStates)),
				effects: _Utils_ap(
					A2($author$project$Enrich$effectsForGroup, ctx, group),
					leftPlay),
				moves: moves,
				problems: _Utils_ap(
					A3($author$project$Enrich$problemsOf, ctx, group, lineStates),
					A2($author$project$Enrich$unknownCardsInHand, ctx, moves)),
				targets: A2($author$project$Enrich$pokemonTargets, ctx, group)
			});
	});
var $elm$core$Set$insert = F2(
	function (key, _v0) {
		var dict = _v0.a;
		return $elm$core$Set$Set_elm_builtin(
			A3($elm$core$Dict$insert, key, _Utils_Tuple0, dict));
	});
var $author$project$Enrich$preEvolutionsIn = function (group) {
	return A2(
		$elm$core$List$filterMap,
		function (action) {
			if (action.$ === 'Evolved') {
				var from = action.a.from;
				return $elm$core$Maybe$Just(from.id);
			} else {
				return $elm$core$Maybe$Nothing;
			}
		},
		A2(
			$elm$core$List$cons,
			group.action,
			A2(
				$elm$core$List$map,
				function ($) {
					return $.action;
				},
				group.details)));
};
var $author$project$Enrich$stadiumAfter = F2(
	function (before, group) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (m, current) {
					return _Utils_eq(m.to, $author$project$Action$ZStadium) ? A2(
						$author$project$Enrich$orElse,
						current,
						A2(
							$elm$core$Maybe$map,
							function ($) {
								return $.name;
							},
							$elm$core$List$head(m.cards))) : ((_Utils_eq(m.from, $author$project$Action$ZStadium) && _Utils_eq(
						A2(
							$elm$core$Maybe$map,
							function ($) {
								return $.name;
							},
							$elm$core$List$head(m.cards)),
						current)) ? $elm$core$Maybe$Nothing : current);
				}),
			before,
			group.moves);
	});
var $author$project$Main$enrichStep = F5(
	function (players, isSetup, groupChoices, known, raw) {
		var mismatch = F4(
			function (name, before, now, breakdown) {
				return ((now !== 60) && (!_Utils_eq(now, before))) ? _List_fromArray(
					[
						{
						line: 0,
						message: 'Card count: ' + (name + (' has ' + ($elm$core$String$fromInt(now) + (' cards instead of 60 (' + ($author$project$Main$breakdownText(breakdown) + ').')))))
					}
					]) : _List_Nil;
			});
		var enriched = A2(
			$author$project$Enrich$enrichGroup,
			A4($author$project$Main$enrichContext, players, isSetup, groupChoices, known),
			raw);
		var instances = A2($author$project$Instances$applyGroupToInstances, enriched, known.instances);
		var learned = {
			attachments: A2($author$project$Main$applyGroupToAttachments, enriched, known.attachments),
			damage: A2($author$project$Main$applyGroupToDamage, enriched, known.damage),
			deckTop: A2($author$project$Enrich$deckTopAfter, known.deckTop, enriched),
			discard: A3($author$project$Main$applyGroupToDiscard, players.red, known.discard, enriched),
			hand: A3($author$project$Main$applyGroupToHand, players.red, known.hand, enriched),
			instances: instances,
			piles: A3($author$project$Main$applyGroupToPiles, players.red, known.piles, enriched),
			preEvo: A3(
				$elm$core$List$foldl,
				$elm$core$Set$insert,
				known.preEvo,
				$author$project$Enrich$preEvolutionsIn(enriched)),
			stadium: A2($author$project$Enrich$stadiumAfter, known.stadium, enriched),
			stadiumCard: A2($author$project$Main$applyGroupToStadium, known.stadiumCard, enriched),
			totals: known.totals
		};
		var counts = A2($author$project$Main$cardCounts, players, learned);
		var countProblems = _Utils_ap(
			A4(mismatch, players.red, known.totals.red, counts.red.total, counts.red),
			A4(mismatch, players.blue, known.totals.blue, counts.blue.total, counts.blue));
		return _Utils_Tuple2(
			_Utils_update(
				enriched,
				{
					problems: _Utils_ap(enriched.problems, countProblems)
				}),
			_Utils_update(
				learned,
				{
					totals: {blue: counts.blue.total, red: counts.red.total}
				}));
	});
var $author$project$Main$groupChoicesFor = F3(
	function (choices, section, group) {
		var prefix = $elm$core$String$fromInt(section) + ('.' + ($elm$core$String$fromInt(group) + '.'));
		return A3(
			$elm$core$Dict$foldl,
			F3(
				function (key, iid, acc) {
					if (A2($elm$core$String$startsWith, prefix, key)) {
						var _v0 = A2(
							$elm$core$String$split,
							'.',
							A2(
								$elm$core$String$dropLeft,
								$elm$core$String$length(prefix),
								key));
						if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
							var line = _v0.a;
							var _v1 = _v0.b;
							var role = _v1.a;
							var _v2 = _Utils_Tuple2(
								$elm$core$String$toInt(line),
								$elm$core$String$toInt(role));
							if ((_v2.a.$ === 'Just') && (_v2.b.$ === 'Just')) {
								var l = _v2.a.a;
								var r = _v2.b.a;
								return A3(
									$elm$core$Dict$insert,
									_Utils_Tuple2(l, r),
									iid,
									acc);
							} else {
								return acc;
							}
						} else {
							return acc;
						}
					} else {
						return acc;
					}
				}),
			$elm$core$Dict$empty,
			choices);
	});
var $author$project$Replay$emptyState = {currentKind: $elm$core$Maybe$Nothing, currentLines: _List_Nil, sections: _List_Nil, turnCount: 0};
var $author$project$Replay$ResultSection = function (a) {
	return {$: 'ResultSection', a: a};
};
var $author$project$Replay$TurnSection = F2(
	function (a, b) {
		return {$: 'TurnSection', a: a, b: b};
	});
var $author$project$Replay$parseMatchResult = function (text) {
	if (A2($elm$core$String$endsWith, ' wins.', text)) {
		var withoutWins = A2($elm$core$String$dropRight, 6, text);
		var words = $elm$core$String$words(withoutWins);
		var _v0 = $elm$core$List$reverse(words);
		if (_v0.b) {
			var winner = _v0.a;
			var reasonWords = _v0.b;
			return $elm$core$String$isEmpty(winner) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
				{
					reason: A2(
						$elm$core$String$join,
						' ',
						$elm$core$List$reverse(reasonWords)),
					winner: winner
				});
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Replay$findMatchResult = function (lines) {
	var indexed = A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, lines);
	var lastResult = $elm$core$List$head(
		$elm$core$List$reverse(
			A2(
				$elm$core$List$filterMap,
				function (_v3) {
					var i = _v3.a;
					var line = _v3.b;
					if (line.$ === 'TopLine') {
						var text = line.a;
						return A2(
							$elm$core$Maybe$map,
							function (r) {
								return _Utils_Tuple2(i, r);
							},
							$author$project$Replay$parseMatchResult(text));
					} else {
						return $elm$core$Maybe$Nothing;
					}
				},
				indexed)));
	if (lastResult.$ === 'Nothing') {
		return $elm$core$Maybe$Nothing;
	} else {
		var _v1 = lastResult.a;
		var idx = _v1.a;
		var result = _v1.b;
		return $elm$core$Maybe$Just(
			_Utils_Tuple2(
				result,
				A2(
					$elm$core$List$filterMap,
					function (_v2) {
						var i = _v2.a;
						var line = _v2.b;
						return _Utils_eq(i, idx) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(line);
					},
					indexed)));
	}
};
var $author$project$Replay$extractResult = function (sections) {
	var _v0 = $elm$core$List$reverse(sections);
	if (_v0.b && (_v0.a.$ === 'TurnSection')) {
		var _v1 = _v0.a;
		var turn = _v1.a;
		var lines = _v1.b;
		var rest = _v0.b;
		var _v2 = $author$project$Replay$findMatchResult(lines);
		if (_v2.$ === 'Just') {
			var _v3 = _v2.a;
			var result = _v3.a;
			var linesBeforeResult = _v3.b;
			return _Utils_ap(
				$elm$core$List$reverse(rest),
				_List_fromArray(
					[
						A2($author$project$Replay$TurnSection, turn, linesBeforeResult),
						$author$project$Replay$ResultSection(result)
					]));
		} else {
			return sections;
		}
	} else {
		return sections;
	}
};
var $author$project$Replay$CheckupSection = function (a) {
	return {$: 'CheckupSection', a: a};
};
var $author$project$Replay$SetupSection = function (a) {
	return {$: 'SetupSection', a: a};
};
var $author$project$Replay$buildSection = F2(
	function (kind, lines) {
		switch (kind.$) {
			case 'KindSetup':
				return $author$project$Replay$SetupSection(lines);
			case 'KindTurn':
				var turn = kind.a;
				return A2($author$project$Replay$TurnSection, turn, lines);
			default:
				return $author$project$Replay$CheckupSection(lines);
		}
	});
var $author$project$Replay$finalizeSections = function (state) {
	var _v0 = state.currentKind;
	if (_v0.$ === 'Nothing') {
		return state.sections;
	} else {
		var kind = _v0.a;
		return _Utils_ap(
			state.sections,
			_List_fromArray(
				[
					A2(
					$author$project$Replay$buildSection,
					kind,
					$elm$core$List$reverse(state.currentLines))
				]));
	}
};
var $author$project$Replay$identifyRedPlayer = F2(
	function (drawSuffix, lines) {
		var suffixLen = $elm$core$String$length(drawSuffix);
		var step = F2(
			function (line, _v3) {
				var waitingFor = _v3.a;
				var found = _v3.b;
				if (found.$ === 'Just') {
					return _Utils_Tuple2(waitingFor, found);
				} else {
					switch (line.$) {
						case 'TopLine':
							var text = line.a;
							return A2($elm$core$String$endsWith, drawSuffix, text) ? _Utils_Tuple2(
								$elm$core$Maybe$Just(
									A2($elm$core$String$dropRight, suffixLen, text)),
								$elm$core$Maybe$Nothing) : _Utils_Tuple2($elm$core$Maybe$Nothing, $elm$core$Maybe$Nothing);
						case 'BulletLine':
							if (waitingFor.$ === 'Just') {
								var player = waitingFor.a;
								return _Utils_Tuple2(
									$elm$core$Maybe$Nothing,
									$elm$core$Maybe$Just(player));
							} else {
								return _Utils_Tuple2($elm$core$Maybe$Nothing, $elm$core$Maybe$Nothing);
							}
						default:
							return _Utils_Tuple2(waitingFor, $elm$core$Maybe$Nothing);
					}
				}
			});
		return A3(
			$elm$core$List$foldl,
			step,
			_Utils_Tuple2($elm$core$Maybe$Nothing, $elm$core$Maybe$Nothing),
			lines).b;
	});
var $author$project$Replay$identifyPlayers = function (sections) {
	if (sections.b && (sections.a.$ === 'SetupSection')) {
		var lines = sections.a.a;
		var drawSuffix = ' drew 7 cards for the opening hand.';
		var drewPlayers = A2(
			$elm$core$List$filterMap,
			function (line) {
				if (line.$ === 'TopLine') {
					var text = line.a;
					return A2($elm$core$String$endsWith, drawSuffix, text) ? $elm$core$Maybe$Just(
						A2(
							$elm$core$String$dropRight,
							$elm$core$String$length(drawSuffix),
							text)) : $elm$core$Maybe$Nothing;
				} else {
					return $elm$core$Maybe$Nothing;
				}
			},
			lines);
		var _v1 = _Utils_Tuple2(
			A2($author$project$Replay$identifyRedPlayer, drawSuffix, lines),
			drewPlayers);
		if (((_v1.a.$ === 'Just') && _v1.b.b) && _v1.b.b.b) {
			var red = _v1.a.a;
			var _v2 = _v1.b;
			var p1 = _v2.a;
			var _v3 = _v2.b;
			var p2 = _v3.a;
			return $elm$core$Maybe$Just(
				{
					blue: _Utils_eq(p1, red) ? p2 : p1,
					red: red
				});
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Replay$KindCheckup = {$: 'KindCheckup'};
var $author$project$Replay$KindSetup = {$: 'KindSetup'};
var $author$project$Replay$KindTurn = function (a) {
	return {$: 'KindTurn', a: a};
};
var $author$project$Replay$BulletLine = function (a) {
	return {$: 'BulletLine', a: a};
};
var $author$project$Replay$DetailLine = function (a) {
	return {$: 'DetailLine', a: a};
};
var $author$project$Replay$TopLine = function (a) {
	return {$: 'TopLine', a: a};
};
var $author$project$Replay$classifyLine = function (line) {
	return A2($elm$core$String$startsWith, '   •', line) ? $author$project$Replay$BulletLine(
		$elm$core$String$trim(
			A2($elm$core$String$dropLeft, 4, line))) : (A2($elm$core$String$startsWith, '- ', line) ? $author$project$Replay$DetailLine(
		A2($elm$core$String$dropLeft, 2, line)) : $author$project$Replay$TopLine(line));
};
var $author$project$Replay$commitSection = function (state) {
	var _v0 = state.currentKind;
	if (_v0.$ === 'Nothing') {
		return state.sections;
	} else {
		var kind = _v0.a;
		return _Utils_ap(
			state.sections,
			_List_fromArray(
				[
					A2(
					$author$project$Replay$buildSection,
					kind,
					$elm$core$List$reverse(state.currentLines))
				]));
	}
};
var $author$project$Replay$parseTurnHeader = function (line) {
	if (A2($elm$core$String$startsWith, 'Turn # ', line)) {
		var _v0 = A2($elm$core$String$split, ' - ', line);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var turnPart = _v0.a;
			var _v1 = _v0.b;
			var playerPart = _v1.a;
			return A2(
				$elm$core$Maybe$map,
				function (n) {
					return {
						maybeNumber: $elm$core$Maybe$Just(n),
						player: A2($elm$core$String$dropRight, 7, playerPart)
					};
				},
				$elm$core$String$toInt(
					A2($elm$core$String$dropLeft, 7, turnPart)));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		if (A2($elm$core$String$endsWith, '\'s Turn', line) && (!A2($elm$core$String$contains, '.', line))) {
			return $elm$core$Maybe$Just(
				{
					maybeNumber: $elm$core$Maybe$Nothing,
					player: A2($elm$core$String$dropRight, 7, line)
				});
		} else {
			return $elm$core$Maybe$Nothing;
		}
	}
};
var $author$project$Replay$startSection = F2(
	function (kind, state) {
		return {
			currentKind: $elm$core$Maybe$Just(kind),
			currentLines: _List_Nil,
			sections: $author$project$Replay$commitSection(state),
			turnCount: state.turnCount
		};
	});
var $author$project$Replay$processLine = F2(
	function (line, state) {
		if (line === 'Setup') {
			return A2($author$project$Replay$startSection, $author$project$Replay$KindSetup, state);
		} else {
			if (line === 'Pokémon Checkup') {
				return A2($author$project$Replay$startSection, $author$project$Replay$KindCheckup, state);
			} else {
				var _v0 = $author$project$Replay$parseTurnHeader(line);
				if (_v0.$ === 'Just') {
					var player = _v0.a.player;
					var maybeNumber = _v0.a.maybeNumber;
					var newCount = state.turnCount + 1;
					var turn = {
						number: A2($elm$core$Maybe$withDefault, newCount, maybeNumber),
						player: player
					};
					return {
						currentKind: $elm$core$Maybe$Just(
							$author$project$Replay$KindTurn(turn)),
						currentLines: _List_Nil,
						sections: $author$project$Replay$commitSection(state),
						turnCount: newCount
					};
				} else {
					return $elm$core$String$isEmpty(
						$elm$core$String$trim(line)) ? state : _Utils_update(
						state,
						{
							currentLines: A2(
								$elm$core$List$cons,
								$author$project$Replay$classifyLine(line),
								state.currentLines)
						});
				}
			}
		}
	});
var $author$project$Replay$orElseMaybe = F2(
	function (fallback, primary) {
		if (primary.$ === 'Just') {
			return primary;
		} else {
			return fallback;
		}
	});
var $author$project$Replay$resolveTurnPlayers = F2(
	function (maybePlayers, sections) {
		if (maybePlayers.$ === 'Nothing') {
			return sections;
		} else {
			var players = maybePlayers.a;
			var other = function (name) {
				return _Utils_eq(name, players.red) ? players.blue : players.red;
			};
			var isKnown = function (name) {
				return _Utils_eq(name, players.red) || _Utils_eq(name, players.blue);
			};
			var actor = function (lines) {
				return $elm$core$List$head(
					A2(
						$elm$core$List$filterMap,
						function (line) {
							if (line.$ === 'TopLine') {
								var text = line.a;
								return $elm$core$List$head(
									A2(
										$elm$core$List$filter,
										function (n) {
											return A2($elm$core$String$startsWith, n + ' ', text) || A2($elm$core$String$startsWith, n + '\'s ', text);
										},
										_List_fromArray(
											[players.red, players.blue])));
							} else {
								return $elm$core$Maybe$Nothing;
							}
						},
						lines));
			};
			var step = F2(
				function (section, _v2) {
					var previous = _v2.a;
					var acc = _v2.b;
					if (section.$ === 'TurnSection') {
						var turn = section.a;
						var lines = section.b;
						var resolved = isKnown(turn.player) ? turn.player : A2(
							$elm$core$Maybe$withDefault,
							turn.player,
							A2(
								$author$project$Replay$orElseMaybe,
								A2($elm$core$Maybe$map, other, previous),
								actor(lines)));
						return _Utils_Tuple2(
							$elm$core$Maybe$Just(resolved),
							_Utils_ap(
								acc,
								_List_fromArray(
									[
										A2(
										$author$project$Replay$TurnSection,
										_Utils_update(
											turn,
											{player: resolved}),
										lines)
									])));
					} else {
						return _Utils_Tuple2(
							previous,
							_Utils_ap(
								acc,
								_List_fromArray(
									[section])));
					}
				});
			return A3(
				$elm$core$List$foldl,
				step,
				_Utils_Tuple2($elm$core$Maybe$Nothing, _List_Nil),
				sections).b;
		}
	});
var $author$project$Replay$parse = function (raw) {
	var sections = $author$project$Replay$extractResult(
		$author$project$Replay$finalizeSections(
			A3(
				$elm$core$List$foldl,
				$author$project$Replay$processLine,
				$author$project$Replay$emptyState,
				A2(
					$elm$core$List$map,
					A2($elm$core$String$replace, '\u000D', ''),
					$elm$core$String$lines(
						A3(
							$elm$core$String$replace,
							'   \uFFFD\uFFFD\uFFFD',
							'   •',
							A3($elm$core$String$replace, '\u2019', '\'', raw)))))));
	var players = $author$project$Replay$identifyPlayers(sections);
	return {
		players: players,
		sections: A2($author$project$Replay$resolveTurnPlayers, players, sections)
	};
};
var $author$project$StateExport$prepare = F2(
	function (log, choices) {
		var replay = $author$project$Replay$parse(log);
		return A2(
			$elm$core$Maybe$map,
			function (players) {
				var chosen = $author$project$Main$decodeChoices(choices);
				return {
					entries: $elm$core$List$reverse(
						A3(
							$elm$core$List$foldl,
							F2(
								function (entry, _v0) {
									var known = _v0.a;
									var acc = _v0.b;
									var _v1 = A5(
										$author$project$Main$enrichStep,
										players,
										entry.isSetup,
										A3($author$project$Main$groupChoicesFor, chosen, entry.section, entry.group),
										known,
										entry.raw);
									var enriched = _v1.a;
									var next = _v1.b;
									return _Utils_Tuple2(
										next,
										A2(
											$elm$core$List$cons,
											{enriched: enriched, group: entry.group, known: next, section: entry.section},
											acc));
								}),
							_Utils_Tuple2($author$project$Main$emptyKnown, _List_Nil),
							A3(
								$author$project$Main$collectAllGroups,
								replay,
								$elm$core$List$length(replay.sections),
								0)).b),
					players: players,
					replay: replay
				};
			},
			replay.players);
	});
var $author$project$StateExport$baseRequestDecoder = A9(
	$elm$json$Json$Decode$map8,
	F8(
		function (i, k, l, c, s, g, im, cat) {
			return {categories: cat, choices: c, group: g, id: i, images: im, kind: k, log: l, params: $elm$json$Json$Encode$null, section: s};
		}),
	A2($elm$json$Json$Decode$field, 'id', $elm$json$Json$Decode$int),
	A2($elm$json$Json$Decode$field, 'kind', $elm$json$Json$Decode$string),
	A2($elm$json$Json$Decode$field, 'log', $elm$json$Json$Decode$string),
	$elm$json$Json$Decode$oneOf(
		_List_fromArray(
			[
				A2($elm$json$Json$Decode$field, 'choices', $elm$json$Json$Decode$string),
				$elm$json$Json$Decode$succeed('')
			])),
	$elm$json$Json$Decode$oneOf(
		_List_fromArray(
			[
				A2($elm$json$Json$Decode$field, 'section', $elm$json$Json$Decode$int),
				$elm$json$Json$Decode$succeed(0)
			])),
	$elm$json$Json$Decode$oneOf(
		_List_fromArray(
			[
				A2($elm$json$Json$Decode$field, 'group', $elm$json$Json$Decode$int),
				$elm$json$Json$Decode$succeed(0)
			])),
	$elm$json$Json$Decode$oneOf(
		_List_fromArray(
			[
				A2(
				$elm$json$Json$Decode$field,
				'images',
				$elm$json$Json$Decode$dict($elm$json$Json$Decode$string)),
				$elm$json$Json$Decode$succeed($elm$core$Dict$empty)
			])),
	$elm$json$Json$Decode$oneOf(
		_List_fromArray(
			[
				A2(
				$elm$json$Json$Decode$field,
				'categories',
				$elm$json$Json$Decode$dict($elm$json$Json$Decode$string)),
				$elm$json$Json$Decode$succeed($elm$core$Dict$empty)
			])));
var $author$project$StateExport$requestDecoder = A3(
	$elm$json$Json$Decode$map2,
	F2(
		function (base, params) {
			return _Utils_update(
				base,
				{params: params});
		}),
	$author$project$StateExport$baseRequestDecoder,
	$elm$json$Json$Decode$value);
var $author$project$StateExport$updateReplay = F2(
	function (value, model) {
		var _v0 = A2($elm$json$Json$Decode$decodeValue, $author$project$StateExport$requestDecoder, value);
		if (_v0.$ === 'Err') {
			var err = _v0.a;
			return _Utils_Tuple2(
				model,
				$author$project$StateExport$response(
					A2(
						$author$project$StateExport$failure,
						-1,
						'Bad request: ' + $elm$json$Json$Decode$errorToString(err))));
		} else {
			var req = _v0.a;
			var key = req.log + ('\u0000' + req.choices);
			var next = (_Utils_eq(key, model.key) && (!_Utils_eq(model.prepared, $elm$core$Maybe$Nothing))) ? model : {
				key: key,
				prepared: A2($author$project$StateExport$prepare, req.log, req.choices)
			};
			var _v1 = next.prepared;
			if (_v1.$ === 'Nothing') {
				return _Utils_Tuple2(
					_Utils_update(
						next,
						{key: ''}),
					$author$project$StateExport$response(
						A2($author$project$StateExport$failure, req.id, 'Could not read the replay: no players found in the log.')));
			} else {
				var prepared = _v1.a;
				var _v2 = A2($author$project$StateExport$answer, prepared, req);
				if (_v2.$ === 'Ok') {
					var result = _v2.a;
					return _Utils_Tuple2(
						next,
						$author$project$StateExport$response(
							A2($author$project$StateExport$success, req.id, result)));
				} else {
					var message = _v2.a;
					return _Utils_Tuple2(
						next,
						$author$project$StateExport$response(
							A2($author$project$StateExport$failure, req.id, message)));
				}
			}
		}
	});
var $author$project$StateExport$update = F2(
	function (_v0, model) {
		var value = _v0.a;
		var _v1 = $author$project$StateExport$cardRequest(value);
		if (_v1.$ === 'Just') {
			var reply = _v1.a;
			return _Utils_Tuple2(
				model,
				$author$project$StateExport$response(reply));
		} else {
			return A2($author$project$StateExport$updateReplay, value, model);
		}
	});
var $elm$core$Platform$worker = _Platform_worker;
var $author$project$StateExport$main = $elm$core$Platform$worker(
	{
		init: function (_v0) {
			return _Utils_Tuple2(
				{key: '', prepared: $elm$core$Maybe$Nothing},
				$elm$core$Platform$Cmd$none);
		},
		subscriptions: function (_v1) {
			return $author$project$StateExport$request($author$project$StateExport$GotRequest);
		},
		update: $author$project$StateExport$update
	});
_Platform_export({'StateExport':{'init':$author$project$StateExport$main(
	$elm$json$Json$Decode$succeed(_Utils_Tuple0))(0)}});}(this));