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


function _Url_percentEncode(string)
{
	return encodeURIComponent(string);
}

function _Url_percentDecode(string)
{
	try
	{
		return $elm$core$Maybe$Just(decodeURIComponent(string));
	}
	catch (e)
	{
		return $elm$core$Maybe$Nothing;
	}
}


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
var $elm$core$Maybe$Nothing = {$: 'Nothing'};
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
var $elm$json$Json$Decode$andThen = _Json_andThen;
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
var $elm$core$Dict$RBEmpty_elm_builtin = {$: 'RBEmpty_elm_builtin'};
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
var $elm$core$Maybe$withDefault = F2(
	function (_default, maybe) {
		if (maybe.$ === 'Just') {
			var value = maybe.a;
			return value;
		} else {
			return _default;
		}
	});
var $author$project$Main$addToBenchInstances = F4(
	function (player, cardId, iid, state) {
		return _Utils_update(
			state,
			{
				bench: A3(
					$elm$core$Dict$update,
					_Utils_Tuple2(player, cardId),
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
var $elm$core$Maybe$andThen = F2(
	function (callback, maybeValue) {
		if (maybeValue.$ === 'Just') {
			var value = maybeValue.a;
			return callback(value);
		} else {
			return $elm$core$Maybe$Nothing;
		}
	});
var $author$project$Main$assignInstance = F3(
	function (player, cardId, state) {
		return _Utils_Tuple2(
			_Utils_update(
				state,
				{nextId: state.nextId + 1}),
			state.nextId);
	});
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
var $elm$core$List$head = function (list) {
	if (list.b) {
		var x = list.a;
		var xs = list.b;
		return $elm$core$Maybe$Just(x);
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $elm$core$Basics$identity = function (x) {
	return x;
};
var $elm$core$String$isEmpty = function (string) {
	return string === '';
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
var $elm$core$Basics$neq = _Utils_notEqual;
var $elm$core$Basics$not = _Basics_not;
var $author$project$Main$retireFirstInstance = F3(
	function (player, cardId, state) {
		var key = _Utils_Tuple2(player, cardId);
		var activeIid = A2(
			$elm$core$Maybe$andThen,
			$elm$core$Basics$identity,
			A2($elm$core$Dict$get, key, state.activeSpot));
		if (activeIid.$ === 'Just') {
			return _Utils_update(
				state,
				{
					activeSpot: A3($elm$core$Dict$insert, key, $elm$core$Maybe$Nothing, state.activeSpot)
				});
		} else {
			return _Utils_update(
				state,
				{
					bench: A3(
						$elm$core$Dict$update,
						key,
						$elm$core$Maybe$map(
							$elm$core$List$drop(1)),
						state.bench)
				});
		}
	});
var $author$project$Main$retreatToFront = true;
var $author$project$Main$setActiveInstance = F4(
	function (player, cardId, iid, state) {
		return _Utils_update(
			state,
			{
				activeSpot: A3(
					$elm$core$Dict$insert,
					_Utils_Tuple2(player, cardId),
					$elm$core$Maybe$Just(iid),
					state.activeSpot)
			});
	});
var $author$project$Main$transferFirstInstanceActive = F4(
	function (player, fromId, toId, state) {
		var toKey = _Utils_Tuple2(player, toId);
		var fromKey = _Utils_Tuple2(player, fromId);
		var maybeIid = A2(
			$elm$core$Maybe$andThen,
			$elm$core$Basics$identity,
			A2($elm$core$Dict$get, fromKey, state.activeSpot));
		if (maybeIid.$ === 'Nothing') {
			return state;
		} else {
			var iid = maybeIid.a;
			return _Utils_update(
				state,
				{
					activeSpot: A3(
						$elm$core$Dict$insert,
						toKey,
						$elm$core$Maybe$Just(iid),
						A3($elm$core$Dict$insert, fromKey, $elm$core$Maybe$Nothing, state.activeSpot))
				});
		}
	});
var $author$project$Main$transferFirstInstanceBench = F4(
	function (player, fromId, toId, state) {
		var toKey = _Utils_Tuple2(player, toId);
		var fromKey = _Utils_Tuple2(player, fromId);
		var maybeIid = A2(
			$elm$core$Maybe$andThen,
			$elm$core$List$head,
			A2($elm$core$Dict$get, fromKey, state.bench));
		if (maybeIid.$ === 'Nothing') {
			return state;
		} else {
			var iid = maybeIid.a;
			return _Utils_update(
				state,
				{
					bench: A3(
						$elm$core$Dict$update,
						toKey,
						function (ex) {
							return $elm$core$Maybe$Just(
								_Utils_ap(
									A2($elm$core$Maybe$withDefault, _List_Nil, ex),
									_List_fromArray(
										[iid])));
						},
						A3(
							$elm$core$Dict$update,
							fromKey,
							$elm$core$Maybe$map(
								$elm$core$List$drop(1)),
							state.bench))
				});
		}
	});
var $author$project$Main$applyActionToInstances = F2(
	function (action, state) {
		switch (action.$) {
			case 'PlayedPokemon':
				var player = action.a.player;
				var card = action.a.card;
				var position = action.a.position;
				var _v1 = A3($author$project$Main$assignInstance, player, card.id, state);
				var s1 = _v1.a;
				var iid = _v1.b;
				if (position.$ === 'BenchSpot') {
					return A4($author$project$Main$addToBenchInstances, player, card.id, iid, s1);
				} else {
					return A4($author$project$Main$setActiveInstance, player, card.id, iid, s1);
				}
			case 'DrewCard':
				var player = action.a.player;
				var card = action.a.card;
				var andPlayed = action.a.andPlayed;
				if (andPlayed.$ === 'Just') {
					var pos = andPlayed.a;
					var _v4 = A3($author$project$Main$assignInstance, player, card.id, state);
					var s1 = _v4.a;
					var iid = _v4.b;
					if (pos.$ === 'BenchSpot') {
						return A4($author$project$Main$addToBenchInstances, player, card.id, iid, s1);
					} else {
						return A4($author$project$Main$setActiveInstance, player, card.id, iid, s1);
					}
				} else {
					return state;
				}
			case 'KnockedOut':
				var pokemon = action.a.pokemon;
				return A3($author$project$Main$retireFirstInstance, pokemon.player, pokemon.card.id, state);
			case 'Evolved':
				var player = action.a.player;
				var from = action.a.from;
				var to = action.a.to;
				var position = action.a.position;
				if (position.$ === 'BenchSpot') {
					return A4($author$project$Main$transferFirstInstanceBench, player, from.id, to.id, state);
				} else {
					return A4($author$project$Main$transferFirstInstanceActive, player, from.id, to.id, state);
				}
			case 'MovedToActive':
				var pokemon = action.a.pokemon;
				var key = _Utils_Tuple2(pokemon.player, pokemon.card.id);
				var _v7 = A2(
					$elm$core$Maybe$andThen,
					$elm$core$Basics$identity,
					A2($elm$core$Dict$get, key, state.activeSpot));
				if (_v7.$ === 'Just') {
					return state;
				} else {
					var excludeIid = A2($elm$core$Dict$get, key, state.lastMoved);
					var benchList = A2(
						$elm$core$Maybe$withDefault,
						_List_Nil,
						A2($elm$core$Dict$get, key, state.bench));
					var maybeIid = function () {
						if (excludeIid.$ === 'Just') {
							var rid = excludeIid.a;
							var _v10 = A2(
								$elm$core$List$filter,
								function (iid) {
									return !_Utils_eq(iid, rid);
								},
								benchList);
							if (_v10.b) {
								var first = _v10.a;
								return $elm$core$Maybe$Just(first);
							} else {
								return $elm$core$List$head(benchList);
							}
						} else {
							return $elm$core$List$head(benchList);
						}
					}();
					if (maybeIid.$ === 'Nothing') {
						return state;
					} else {
						var iid = maybeIid.a;
						return _Utils_update(
							state,
							{
								activeSpot: A3(
									$elm$core$Dict$insert,
									key,
									$elm$core$Maybe$Just(iid),
									state.activeSpot),
								bench: A3(
									$elm$core$Dict$update,
									key,
									$elm$core$Maybe$map(
										$elm$core$List$filter(
											function (i) {
												return !_Utils_eq(i, iid);
											})),
									state.bench),
								lastMoved: A2($elm$core$Dict$remove, key, state.lastMoved)
							});
					}
				}
			case 'Switched':
				var player = action.a.player;
				var from = action.a.from;
				var to = action.a.to;
				if (_Utils_eq(from.id, to.id) && (!$elm$core$String$isEmpty(from.id))) {
					var key = _Utils_Tuple2(player, from.id);
					var benchHead = A2(
						$elm$core$Maybe$andThen,
						$elm$core$List$head,
						A2($elm$core$Dict$get, key, state.bench));
					var activeIid = A2(
						$elm$core$Maybe$andThen,
						$elm$core$Basics$identity,
						A2($elm$core$Dict$get, key, state.activeSpot));
					var _v11 = _Utils_Tuple2(activeIid, benchHead);
					if ((_v11.a.$ === 'Just') && (_v11.b.$ === 'Just')) {
						var aIid = _v11.a.a;
						var bIid = _v11.b.a;
						return _Utils_update(
							state,
							{
								activeSpot: A3(
									$elm$core$Dict$insert,
									key,
									$elm$core$Maybe$Just(bIid),
									state.activeSpot),
								bench: A3(
									$elm$core$Dict$update,
									key,
									$elm$core$Maybe$map(
										function (lst) {
											var tail = A2($elm$core$List$drop, 1, lst);
											return $author$project$Main$retreatToFront ? A2($elm$core$List$cons, aIid, tail) : _Utils_ap(
												tail,
												_List_fromArray(
													[aIid]));
										}),
									state.bench),
								lastMoved: A3($elm$core$Dict$insert, key, aIid, state.lastMoved)
							});
					} else {
						return state;
					}
				} else {
					var toKey = _Utils_Tuple2(player, to.id);
					var toIid = A2(
						$elm$core$Maybe$andThen,
						$elm$core$Basics$identity,
						A2($elm$core$Dict$get, toKey, state.activeSpot));
					var fromKey = _Utils_Tuple2(player, from.id);
					var fromIid = A2(
						$elm$core$Maybe$andThen,
						$elm$core$List$head,
						A2($elm$core$Dict$get, fromKey, state.bench));
					return _Utils_update(
						state,
						{
							activeSpot: ($elm$core$String$isEmpty(to.id) ? $elm$core$Basics$identity : A2($elm$core$Dict$insert, toKey, $elm$core$Maybe$Nothing))(
								function () {
									if (fromIid.$ === 'Just') {
										var iid = fromIid.a;
										return A2(
											$elm$core$Dict$insert,
											fromKey,
											$elm$core$Maybe$Just(iid));
									} else {
										return $elm$core$Basics$identity;
									}
								}()(state.activeSpot)),
							bench: function () {
								if ($elm$core$String$isEmpty(to.id)) {
									return $elm$core$Basics$identity;
								} else {
									if (toIid.$ === 'Just') {
										var iid = toIid.a;
										return A2(
											$elm$core$Dict$update,
											toKey,
											function (ex) {
												var lst = A2($elm$core$Maybe$withDefault, _List_Nil, ex);
												return $elm$core$Maybe$Just(
													$author$project$Main$retreatToFront ? A2($elm$core$List$cons, iid, lst) : _Utils_ap(
														lst,
														_List_fromArray(
															[iid])));
											});
									} else {
										return $elm$core$Basics$identity;
									}
								}
							}()(
								A3(
									$elm$core$Dict$update,
									fromKey,
									$elm$core$Maybe$map(
										$elm$core$List$drop(1)),
									state.bench)),
							lastMoved: function () {
								if (toIid.$ === 'Just') {
									var iid = toIid.a;
									return A3($elm$core$Dict$insert, toKey, iid, state.lastMoved);
								} else {
									return state.lastMoved;
								}
							}()
						});
				}
			case 'Retreated':
				var player = action.a.player;
				var card = action.a.card;
				var key = _Utils_Tuple2(player, card.id);
				var maybeIid = A2(
					$elm$core$Maybe$andThen,
					$elm$core$Basics$identity,
					A2($elm$core$Dict$get, key, state.activeSpot));
				if (maybeIid.$ === 'Nothing') {
					return state;
				} else {
					var iid = maybeIid.a;
					return _Utils_update(
						state,
						{
							activeSpot: A3($elm$core$Dict$insert, key, $elm$core$Maybe$Nothing, state.activeSpot),
							bench: A3(
								$elm$core$Dict$update,
								key,
								function (ex) {
									var lst = A2($elm$core$Maybe$withDefault, _List_Nil, ex);
									return $elm$core$Maybe$Just(
										$author$project$Main$retreatToFront ? A2($elm$core$List$cons, iid, lst) : _Utils_ap(
											lst,
											_List_fromArray(
												[iid])));
								},
								state.bench),
							lastMoved: A3($elm$core$Dict$insert, key, iid, state.lastMoved)
						});
				}
			default:
				return state;
		}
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
var $author$project$Main$detailCardList = function (detail) {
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
var $author$project$Main$applyDetailToInstances = F2(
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
							var _v2 = A3($author$project$Main$assignInstance, player, card.id, s);
							var s1 = _v2.a;
							var iid = _v2.b;
							return A4($author$project$Main$addToBenchInstances, player, card.id, iid, s1);
						}),
					state,
					$author$project$Main$detailCardList(detail));
			} else {
				return state;
			}
		} else {
			return A2($author$project$Main$applyActionToInstances, detail.action, state);
		}
	});
var $author$project$Main$applyGroupToInstances = F2(
	function (group, state) {
		var s1 = A2($author$project$Main$applyActionToInstances, group.action, state);
		return A3(
			$elm$core$List$foldl,
			F2(
				function (detail, s) {
					var s2 = A2($author$project$Main$applyDetailToInstances, detail, s);
					return A3(
						$elm$core$List$foldl,
						F2(
							function (bullet, bs) {
								return A2($author$project$Main$applyActionToInstances, bullet.action, bs);
							}),
						s2,
						detail.bullets);
				}),
			s1,
			group.details);
	});
var $author$project$Action$DrewCount = function (a) {
	return {$: 'DrewCount', a: a};
};
var $author$project$Action$MovedDamageCounters = function (a) {
	return {$: 'MovedDamageCounters', a: a};
};
var $author$project$Action$PlacedDamageCounters = function (a) {
	return {$: 'PlacedDamageCounters', a: a};
};
var $author$project$Action$ShuffledCards = function (a) {
	return {$: 'ShuffledCards', a: a};
};
var $author$project$Action$ShuffledDeck = function (a) {
	return {$: 'ShuffledDeck', a: a};
};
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
var $elm$core$Basics$composeL = F3(
	function (g, f, x) {
		return g(
			f(x));
	});
var $author$project$Action$PutOnBottom = function (a) {
	return {$: 'PutOnBottom', a: a};
};
var $author$project$Action$ShuffledInto = function (a) {
	return {$: 'ShuffledInto', a: a};
};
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
var $elm$core$String$replace = F3(
	function (before, after, string) {
		return A2(
			$elm$core$String$join,
			after,
			A2($elm$core$String$split, before, string));
	});
var $elm$core$String$startsWith = _String_startsWith;
var $author$project$Main$correctDetailPlayer = F2(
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
var $author$project$Main$isDeckAttachAbilityGroup = function (group) {
	var _v0 = group.action;
	if (_v0.$ === 'UsedAttack') {
		var move = _v0.a.move;
		return move === 'Metal Maker';
	} else {
		return false;
	}
};
var $elm$core$List$isEmpty = function (xs) {
	if (!xs.b) {
		return true;
	} else {
		return false;
	}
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
var $author$project$Main$correctGroupPlayers = F3(
	function (players, instanceState, group) {
		var singleShuffledIntoPlayer = function () {
			var shufflePlayers = A2(
				$elm$core$List$filterMap,
				function (d) {
					var _v14 = d.action;
					if (_v14.$ === 'ShuffledInto') {
						var player = _v14.a.player;
						var card = _v14.a.card;
						return _Utils_eq(card, $elm$core$Maybe$Nothing) ? $elm$core$Maybe$Just(player) : $elm$core$Maybe$Nothing;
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
					var _v12 = d.action;
					if (_v12.$ === 'DrewCount') {
						var player = _v12.a.player;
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
					var _v10 = d.action;
					if (_v10.$ === 'ShuffledDeck') {
						var player = _v10.a.player;
						return $elm$core$Maybe$Just(player);
					} else {
						return $elm$core$Maybe$Nothing;
					}
				},
				group.details));
		var playerHasPokemonOnBench = F2(
			function (p, cardId) {
				return A2(
					$elm$core$Maybe$withDefault,
					false,
					A2(
						$elm$core$Maybe$map,
						A2($elm$core$Basics$composeL, $elm$core$Basics$not, $elm$core$List$isEmpty),
						A2(
							$elm$core$Dict$get,
							_Utils_Tuple2(p, cardId),
							instanceState.bench)));
			});
		var playerHasPokemonActive = F2(
			function (p, cardId) {
				return A2(
					$elm$core$Maybe$withDefault,
					false,
					A2(
						$elm$core$Maybe$map,
						function (_v9) {
							return true;
						},
						A2(
							$elm$core$Maybe$andThen,
							$elm$core$Basics$identity,
							A2(
								$elm$core$Dict$get,
								_Utils_Tuple2(p, cardId),
								instanceState.activeSpot))));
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
							$elm$core$Maybe$Just(player)) && hasRevealedShuffleFor(player)) ? detail : A2($author$project$Main$correctDetailPlayer, players, detail);
					}
				case 'ShuffledInto':
					var player = _v0.a.player;
					var card = _v0.a.card;
					return _Utils_eq(card, $elm$core$Maybe$Nothing) ? ((_Utils_eq(
						singleDrewPlayer,
						$elm$core$Maybe$Just(player)) && hasRevealedShuffleFor(player)) ? detail : (_Utils_eq(
						singleShuffledIntoPlayer,
						$elm$core$Maybe$Just(player)) ? detail : A2($author$project$Main$correctDetailPlayer, players, detail))) : detail;
				case 'PutOnBottom':
					var card = _v0.a.card;
					return _Utils_eq(card, $elm$core$Maybe$Nothing) ? A2($author$project$Main$correctDetailPlayer, players, detail) : detail;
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
							if ($author$project$Main$isDeckAttachAbilityGroup(group)) {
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
var $elm$core$Dict$empty = $elm$core$Dict$RBEmpty_elm_builtin;
var $author$project$Main$emptyInstances = {activeSpot: $elm$core$Dict$empty, bench: $elm$core$Dict$empty, lastMoved: $elm$core$Dict$empty, nextId: 0};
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
var $author$project$Action$BenchSpot = {$: 'BenchSpot'};
var $elm$core$String$contains = _String_contains;
var $author$project$Action$isConnector = function (word) {
	return (word === 'of') || (word === 'at');
};
var $elm$core$Tuple$second = function (_v0) {
	var y = _v0.b;
	return y;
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
var $elm$core$Basics$negate = function (n) {
	return -n;
};
var $elm$core$String$dropRight = F2(
	function (n, string) {
		return (n < 1) ? string : A3($elm$core$String$slice, 0, -n, string);
	});
var $elm$core$String$endsWith = _String_endsWith;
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
};
var $elm$core$String$words = _String_words;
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
var $elm$core$String$trim = _String_trim;
var $elm$core$String$trimLeft = _String_trimLeft;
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
						var pokemon = {card: pCard, player: player};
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
var $elm$core$Basics$ge = _Utils_ge;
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
var $elm$core$String$trimRight = _String_trimRight;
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
var $elm$core$String$toInt = _String_toInt;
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
								{from: from, player: player, position: pos, to: to}));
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
						{from: fromRef.card, player: fromRef.player, to: toRef.card}));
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
																																															$author$project$Action$tryEvolved(raw),
																																															A2(
																																																$author$project$Action$orTry,
																																																$author$project$Action$tryPlayedTrainer(raw),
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
																																																				$author$project$Action$tryKnockedOut(raw))))))))))))))))))))))))))))))))))))))))))))))))))));
};
var $author$project$Action$collectCardAddedToHand = F2(
	function (lines, acc) {
		collectCardAddedToHand:
		while (true) {
			if (lines.b && (lines.a.$ === 'TopLine')) {
				var raw = lines.a.a;
				var rest = lines.b;
				var _v1 = $author$project$Action$parseAction(raw);
				if (_v1.$ === 'CardAddedToHand') {
					var $temp$lines = rest,
						$temp$acc = A2(
						$elm$core$List$cons,
						{
							action: $author$project$Action$parseAction(raw),
							bullets: _List_Nil,
							raw: raw
						},
						acc);
					lines = $temp$lines;
					acc = $temp$acc;
					continue collectCardAddedToHand;
				} else {
					return _Utils_Tuple2(
						$elm$core$List$reverse(acc),
						lines);
				}
			} else {
				return _Utils_Tuple2(
					$elm$core$List$reverse(acc),
					lines);
			}
		}
	});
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
var $author$project$Action$collectKODiscards = F3(
	function (koPokemon, lines, acc) {
		collectKODiscards:
		while (true) {
			if (lines.b && (lines.a.$ === 'TopLine')) {
				var raw = lines.a.a;
				var rest = lines.b;
				var isMatchingDiscard = function () {
					var _v2 = $author$project$Action$parseAction(raw);
					switch (_v2.$) {
						case 'CardDiscardedFrom':
							var pokemon = _v2.a.pokemon;
							return _Utils_eq(pokemon.player, koPokemon.player) && _Utils_eq(pokemon.card.id, koPokemon.card.id);
						case 'NCardsDiscardedFrom':
							var pokemon = _v2.a.pokemon;
							return _Utils_eq(pokemon.player, koPokemon.player) && _Utils_eq(pokemon.card.id, koPokemon.card.id);
						default:
							return false;
					}
				}();
				if (isMatchingDiscard) {
					var _v1 = A2($author$project$Action$collectBullets, rest, _List_Nil);
					var bullets = _v1.a;
					var remaining = _v1.b;
					var detail = {
						action: $author$project$Action$parseAction(raw),
						bullets: bullets,
						raw: raw
					};
					var $temp$koPokemon = koPokemon,
						$temp$lines = remaining,
						$temp$acc = A2($elm$core$List$cons, detail, acc);
					koPokemon = $temp$koPokemon;
					lines = $temp$lines;
					acc = $temp$acc;
					continue collectKODiscards;
				} else {
					return _Utils_Tuple2(
						$elm$core$List$reverse(acc),
						lines);
				}
			} else {
				return _Utils_Tuple2(
					$elm$core$List$reverse(acc),
					lines);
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
					var _v2 = function () {
						switch (action.$) {
							case 'TookPrize':
								return A2($author$project$Action$collectCardAddedToHand, remaining, _List_Nil);
							case 'KnockedOut':
								var pokemon = action.a.pokemon;
								return A3($author$project$Action$collectKODiscards, pokemon, remaining, _List_Nil);
							default:
								return _Utils_Tuple2(_List_Nil, remaining);
						}
					}();
					var extraDetails = _v2.a;
					var finalRemaining = _v2.b;
					var $temp$lines = finalRemaining,
						$temp$acc = A2(
						$elm$core$List$cons,
						{
							action: action,
							details: _Utils_ap(details, extraDetails),
							raw: raw
						},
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
var $author$project$CardCountCheck$allGroupsIndexed = F2(
	function (players, replay) {
		return $elm$core$List$reverse(
			A3(
				$elm$core$List$foldl,
				F2(
					function (indexed, _v1) {
						var state = _v1.a;
						var acc = _v1.b;
						var corrected = A3($author$project$Main$correctGroupPlayers, players, state, indexed.group);
						var newState = A2($author$project$Main$applyGroupToInstances, corrected, state);
						return _Utils_Tuple2(
							newState,
							A2(
								$elm$core$List$cons,
								_Utils_update(
									indexed,
									{group: corrected}),
								acc));
					}),
				_Utils_Tuple2($author$project$Main$emptyInstances, _List_Nil),
				$elm$core$List$concat(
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
								var groups = $author$project$Action$groupLines(
									$author$project$Main$sectionLines(section));
								return A2(
									$elm$core$List$indexedMap,
									F2(
										function (gi, grp) {
											return {group: grp, groupIndex: gi, isSetup: isSetup, sectionIndex: si};
										}),
									groups);
							}),
						replay.sections))).b);
	});
var $elm$core$List$singleton = function (value) {
	return _List_fromArray(
		[value]);
};
var $author$project$Main$nthInstance = F4(
	function (player, cardId, n, state) {
		var bench = A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2(
				$elm$core$Dict$get,
				_Utils_Tuple2(player, cardId),
				state.bench));
		var active = A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2(
				$elm$core$Maybe$map,
				$elm$core$List$singleton,
				A2(
					$elm$core$Maybe$andThen,
					$elm$core$Basics$identity,
					A2(
						$elm$core$Dict$get,
						_Utils_Tuple2(player, cardId),
						state.activeSpot))));
		return $elm$core$List$head(
			A2(
				$elm$core$List$drop,
				n,
				_Utils_ap(active, bench)));
	});
var $author$project$Main$firstInstance = F3(
	function (player, cardId, state) {
		return A4($author$project$Main$nthInstance, player, cardId, 0, state);
	});
var $elm$core$Basics$composeR = F3(
	function (f, g, x) {
		return g(
			f(x));
	});
var $author$project$Main$instanceIdForField = F4(
	function (instances, player, cardId, fieldOrdinal) {
		return A2(
			$elm$core$Maybe$andThen,
			A2(
				$elm$core$Basics$composeR,
				$elm$core$List$drop(fieldOrdinal),
				$elm$core$List$head),
			A2(
				$elm$core$Dict$get,
				_Utils_Tuple2(player, cardId),
				instances.bench));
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
var $author$project$CardCountCheck$attachmentCountForSide = F5(
	function (player, benchCards, maybeActive, instances, state) {
		var activeCount = function () {
			if (maybeActive.$ === 'Just') {
				var card = maybeActive.a;
				var _v4 = A3($author$project$Main$firstInstance, player, card.id, instances);
				if (_v4.$ === 'Just') {
					var iid = _v4.a;
					return $elm$core$List$length(
						A2($author$project$Main$lookupAttachments, state, iid));
				} else {
					return 0;
				}
			} else {
				return 0;
			}
		}();
		var _v0 = A3(
			$elm$core$List$foldl,
			F2(
				function (card, _v1) {
					var total = _v1.a;
					var counts = _v1.b;
					var ordinal = A2(
						$elm$core$Maybe$withDefault,
						0,
						A2($elm$core$Dict$get, card.id, counts));
					var itemCount = function () {
						var _v2 = A4($author$project$Main$instanceIdForField, instances, player, card.id, ordinal);
						if (_v2.$ === 'Just') {
							var iid = _v2.a;
							return $elm$core$List$length(
								A2($author$project$Main$lookupAttachments, state, iid));
						} else {
							return 0;
						}
					}();
					return _Utils_Tuple2(
						total + itemCount,
						A3($elm$core$Dict$insert, card.id, ordinal + 1, counts));
				}),
			_Utils_Tuple2(0, $elm$core$Dict$empty),
			benchCards);
		var benchCount = _v0.a;
		return activeCount + benchCount;
	});
var $elm$core$List$sum = function (numbers) {
	return A3($elm$core$List$foldl, $elm$core$Basics$add, 0, numbers);
};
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
var $author$project$CardCountCheck$breakdownForBlue = F3(
	function (red, blue, gs) {
		var stadiumVal = function () {
			var _v1 = gs.stadium;
			if (_v1.$ === 'Just') {
				var s = _v1.a;
				return (!_Utils_eq(s.player, red)) ? 1 : 0;
			} else {
				return 0;
			}
		}();
		var prizesVal = gs.piles.prizesBlue;
		var handVal = $elm$core$List$length(gs.hand.blue);
		var evolutionBuriedVal = $elm$core$List$sum(
			$elm$core$Dict$values(gs.evolution.blue));
		var discardVal = gs.piles.discardBlue;
		var deckVal = gs.piles.deckBlue;
		var benchVal = $elm$core$List$length(gs.bench.blue);
		var attachmentsVal = A5($author$project$CardCountCheck$attachmentCountForSide, blue, gs.bench.blue, gs.active.blue, gs.instances, gs.attachments);
		var activeVal = function () {
			var _v0 = gs.active.blue;
			if (_v0.$ === 'Just') {
				return 1;
			} else {
				return 0;
			}
		}();
		var totalVal = (((((((deckVal + discardVal) + prizesVal) + handVal) + activeVal) + benchVal) + attachmentsVal) + stadiumVal) + evolutionBuriedVal;
		return {active: activeVal, attachments: attachmentsVal, bench: benchVal, deck: deckVal, discard: discardVal, evolutionBuried: evolutionBuriedVal, hand: handVal, prizes: prizesVal, stadium: stadiumVal, total: totalVal};
	});
var $author$project$CardCountCheck$breakdownForRed = F2(
	function (red, gs) {
		var stadiumVal = function () {
			var _v1 = gs.stadium;
			if (_v1.$ === 'Just') {
				var s = _v1.a;
				return _Utils_eq(s.player, red) ? 1 : 0;
			} else {
				return 0;
			}
		}();
		var prizesVal = gs.piles.prizesRed;
		var handVal = $elm$core$List$length(gs.hand.red);
		var evolutionBuriedVal = $elm$core$List$sum(
			$elm$core$Dict$values(gs.evolution.red));
		var discardVal = gs.piles.discardRed;
		var deckVal = gs.piles.deckRed;
		var benchVal = $elm$core$List$length(gs.bench.red);
		var attachmentsVal = A5($author$project$CardCountCheck$attachmentCountForSide, red, gs.bench.red, gs.active.red, gs.instances, gs.attachments);
		var activeVal = function () {
			var _v0 = gs.active.red;
			if (_v0.$ === 'Just') {
				return 1;
			} else {
				return 0;
			}
		}();
		var totalVal = (((((((deckVal + discardVal) + prizesVal) + handVal) + activeVal) + benchVal) + attachmentsVal) + stadiumVal) + evolutionBuriedVal;
		return {active: activeVal, attachments: attachmentsVal, bench: benchVal, deck: deckVal, discard: discardVal, evolutionBuried: evolutionBuriedVal, hand: handVal, prizes: prizesVal, stadium: stadiumVal, total: totalVal};
	});
var $author$project$CardCountCheck$detectAmbiguousKO = F3(
	function (red, indexed, gs) {
		var _v0 = indexed.group.action;
		if (_v0.$ === 'KnockedOut') {
			var pokemon = _v0.a.pokemon;
			var _v1 = _Utils_eq(pokemon.player, red) ? _Utils_Tuple2(gs.active.red, gs.bench.red) : _Utils_Tuple2(gs.active.blue, gs.bench.blue);
			var maybeActive = _v1.a;
			var benchList = _v1.b;
			var inBench = A2(
				$elm$core$List$any,
				function (c) {
					return _Utils_eq(c.id, pokemon.card.id);
				},
				benchList);
			var inActive = _Utils_eq(
				$elm$core$Maybe$Just(pokemon.card.id),
				A2(
					$elm$core$Maybe$map,
					function ($) {
						return $.id;
					},
					maybeActive));
			return (inActive && inBench) ? $elm$core$Maybe$Just(
				{cardName: pokemon.card.name, groupIndex: indexed.groupIndex, player: pokemon.player, sectionIndex: indexed.sectionIndex}) : $elm$core$Maybe$Nothing;
		} else {
			return $elm$core$Maybe$Nothing;
		}
	});
var $author$project$CardCountCheck$isPokemonOnField = F4(
	function (red, player, cardId, gs) {
		var _v0 = _Utils_eq(player, red) ? _Utils_Tuple2(gs.active.red, gs.bench.red) : _Utils_Tuple2(gs.active.blue, gs.bench.blue);
		var maybeActive = _v0.a;
		var benchList = _v0.b;
		return _Utils_eq(
			$elm$core$Maybe$Just(cardId),
			A2(
				$elm$core$Maybe$map,
				function ($) {
					return $.id;
				},
				maybeActive)) || A2(
			$elm$core$List$any,
			function (c) {
				return _Utils_eq(c.id, cardId);
			},
			benchList);
	});
var $elm$core$List$unzip = function (pairs) {
	var step = F2(
		function (_v0, _v1) {
			var x = _v0.a;
			var y = _v0.b;
			var xs = _v1.a;
			var ys = _v1.b;
			return _Utils_Tuple2(
				A2($elm$core$List$cons, x, xs),
				A2($elm$core$List$cons, y, ys));
		});
	return A3(
		$elm$core$List$foldr,
		step,
		_Utils_Tuple2(_List_Nil, _List_Nil),
		pairs);
};
var $author$project$CardCountCheck$detectAndCorrectGroup = F4(
	function (red, blue, indexed, gs) {
		var location = ' (section ' + ($elm$core$String$fromInt(indexed.sectionIndex) + (', group ' + ($elm$core$String$fromInt(indexed.groupIndex) + ')')));
		var group = indexed.group;
		var checkPokemon = function (pokemon) {
			if (A4($author$project$CardCountCheck$isPokemonOnField, red, pokemon.player, pokemon.card.id, gs)) {
				return $elm$core$Maybe$Nothing;
			} else {
				var otherPlayer = _Utils_eq(pokemon.player, red) ? blue : red;
				return A4($author$project$CardCountCheck$isPokemonOnField, red, otherPlayer, pokemon.card.id, gs) ? $elm$core$Maybe$Just(
					_Utils_Tuple2(
						_Utils_update(
							pokemon,
							{player: otherPlayer}),
						'⚠  ' + (pokemon.card.name + (' attributed to ' + (pokemon.player + (' but found on ' + (otherPlayer + ('\'s field — corrected' + location)))))))) : $elm$core$Maybe$Just(
					_Utils_Tuple2(pokemon, '⚠  ' + (pokemon.card.name + (' attributed to ' + (pokemon.player + (' but not found on either player\'s field' + location))))));
			}
		};
		var correctDetail = function (detail) {
			var _v7 = detail.action;
			switch (_v7.$) {
				case 'CardDiscardedFrom':
					var card = _v7.a.card;
					var pokemon = _v7.a.pokemon;
					var _v8 = checkPokemon(pokemon);
					if (_v8.$ === 'Just') {
						var _v9 = _v8.a;
						var newPokemon = _v9.a;
						var warn = _v9.b;
						return _Utils_Tuple2(
							_Utils_update(
								detail,
								{
									action: $author$project$Action$CardDiscardedFrom(
										{card: card, pokemon: newPokemon})
								}),
							_List_fromArray(
								[warn]));
					} else {
						return _Utils_Tuple2(detail, _List_Nil);
					}
				case 'NCardsDiscardedFrom':
					var pokemon = _v7.a.pokemon;
					var count = _v7.a.count;
					var _v10 = checkPokemon(pokemon);
					if (_v10.$ === 'Just') {
						var _v11 = _v10.a;
						var newPokemon = _v11.a;
						var warn = _v11.b;
						return _Utils_Tuple2(
							_Utils_update(
								detail,
								{
									action: $author$project$Action$NCardsDiscardedFrom(
										{count: count, pokemon: newPokemon})
								}),
							_List_fromArray(
								[warn]));
					} else {
						return _Utils_Tuple2(detail, _List_Nil);
					}
				default:
					return _Utils_Tuple2(detail, _List_Nil);
			}
		};
		var correctTopAction = function () {
			var _v2 = group.action;
			switch (_v2.$) {
				case 'CardDiscardedFrom':
					var card = _v2.a.card;
					var pokemon = _v2.a.pokemon;
					var _v3 = checkPokemon(pokemon);
					if (_v3.$ === 'Just') {
						var _v4 = _v3.a;
						var newPokemon = _v4.a;
						var warn = _v4.b;
						return _Utils_Tuple2(
							$author$project$Action$CardDiscardedFrom(
								{card: card, pokemon: newPokemon}),
							_List_fromArray(
								[warn]));
					} else {
						return _Utils_Tuple2(group.action, _List_Nil);
					}
				case 'NCardsDiscardedFrom':
					var pokemon = _v2.a.pokemon;
					var count = _v2.a.count;
					var _v5 = checkPokemon(pokemon);
					if (_v5.$ === 'Just') {
						var _v6 = _v5.a;
						var newPokemon = _v6.a;
						var warn = _v6.b;
						return _Utils_Tuple2(
							$author$project$Action$NCardsDiscardedFrom(
								{count: count, pokemon: newPokemon}),
							_List_fromArray(
								[warn]));
					} else {
						return _Utils_Tuple2(group.action, _List_Nil);
					}
				default:
					return _Utils_Tuple2(group.action, _List_Nil);
			}
		}();
		var _v0 = correctTopAction;
		var newTopAction = _v0.a;
		var topWarns = _v0.b;
		var _v1 = $elm$core$List$unzip(
			A2($elm$core$List$map, correctDetail, group.details));
		var newDetails = _v1.a;
		var detailWarnLists = _v1.b;
		var allWarns = _Utils_ap(
			topWarns,
			$elm$core$List$concat(detailWarnLists));
		return _Utils_Tuple2(
			_Utils_update(
				group,
				{action: newTopAction, details: newDetails}),
			allWarns);
	});
var $elm$core$List$sortBy = _List_sortBy;
var $author$project$CardCountCheck$duplicatesOnBoard = F2(
	function (bench, maybeActive) {
		var folder = F2(
			function (card, acc) {
				var _v2 = A2($elm$core$Dict$get, card.id, acc);
				if (_v2.$ === 'Just') {
					var _v3 = _v2.a;
					var existing = _v3.a;
					var n = _v3.b;
					return A3(
						$elm$core$Dict$insert,
						card.id,
						_Utils_Tuple2(existing, n + 1),
						acc);
				} else {
					return A3(
						$elm$core$Dict$insert,
						card.id,
						_Utils_Tuple2(card, 1),
						acc);
				}
			});
		var all = _Utils_ap(
			bench,
			A2(
				$elm$core$Maybe$withDefault,
				_List_Nil,
				A2($elm$core$Maybe$map, $elm$core$List$singleton, maybeActive)));
		return A2(
			$elm$core$List$sortBy,
			function (_v1) {
				var n = _v1.b;
				return -n;
			},
			A2(
				$elm$core$List$filter,
				function (_v0) {
					var n = _v0.b;
					return n > 1;
				},
				$elm$core$Dict$values(
					A3($elm$core$List$foldl, folder, $elm$core$Dict$empty, all))));
	});
var $author$project$CardCountCheck$foldUntilError = F3(
	function (f, acc, list) {
		foldUntilError:
		while (true) {
			if (!list.b) {
				return $elm$core$Result$Ok(acc);
			} else {
				var x = list.a;
				var rest = list.b;
				var _v1 = A2(f, x, acc);
				if (_v1.$ === 'Err') {
					var e = _v1.a;
					return $elm$core$Result$Err(e);
				} else {
					var newAcc = _v1.a;
					var $temp$f = f,
						$temp$acc = newAcc,
						$temp$list = rest;
					f = $temp$f;
					acc = $temp$acc;
					list = $temp$list;
					continue foldUntilError;
				}
			}
		}
	});
var $author$project$Main$emptyActive = {blue: $elm$core$Maybe$Nothing, red: $elm$core$Maybe$Nothing};
var $author$project$Main$emptyAttachments = _List_Nil;
var $author$project$Main$emptyBench = {blue: _List_Nil, red: _List_Nil};
var $author$project$Main$emptyDiscard = {blue: _List_Nil, red: _List_Nil};
var $elm$core$Set$Set_elm_builtin = function (a) {
	return {$: 'Set_elm_builtin', a: a};
};
var $elm$core$Set$empty = $elm$core$Set$Set_elm_builtin($elm$core$Dict$empty);
var $author$project$CardCountCheck$emptyEvolution = {blue: $elm$core$Dict$empty, preEvoIds: $elm$core$Set$empty, red: $elm$core$Dict$empty};
var $author$project$Main$emptyHand = {blue: _List_Nil, red: _List_Nil};
var $author$project$Main$emptyPiles = {deckBlue: 60, deckRed: 60, discardBlue: 0, discardRed: 0, prizesBlue: 0, prizesRed: 0};
var $author$project$CardCountCheck$initialState = {active: $author$project$Main$emptyActive, attachments: $author$project$Main$emptyAttachments, bench: $author$project$Main$emptyBench, discard: $author$project$Main$emptyDiscard, evolution: $author$project$CardCountCheck$emptyEvolution, hand: $author$project$Main$emptyHand, instances: $author$project$Main$emptyInstances, piles: $author$project$Main$emptyPiles, stadium: $elm$core$Maybe$Nothing};
var $author$project$Main$setActive = F4(
	function (red, player, card, active) {
		return _Utils_eq(player, red) ? _Utils_update(
			active,
			{
				red: $elm$core$Maybe$Just(card)
			}) : _Utils_update(
			active,
			{
				blue: $elm$core$Maybe$Just(card)
			});
	});
var $author$project$Main$applyActionToActive = F3(
	function (red, action, active) {
		switch (action.$) {
			case 'PlayedPokemon':
				var player = action.a.player;
				var card = action.a.card;
				var position = action.a.position;
				if (position.$ === 'ActiveSpot') {
					return A4($author$project$Main$setActive, red, player, card, active);
				} else {
					return active;
				}
			case 'DrewCard':
				var player = action.a.player;
				var card = action.a.card;
				var andPlayed = action.a.andPlayed;
				if ((andPlayed.$ === 'Just') && (andPlayed.a.$ === 'ActiveSpot')) {
					var _v3 = andPlayed.a;
					return A4($author$project$Main$setActive, red, player, card, active);
				} else {
					return active;
				}
			case 'Evolved':
				var player = action.a.player;
				var from = action.a.from;
				var to = action.a.to;
				var position = action.a.position;
				if (position.$ === 'ActiveSpot') {
					var matches = function (side) {
						if (side.$ === 'Just') {
							var c = side.a;
							return _Utils_eq(c.id, from.id);
						} else {
							return false;
						}
					};
					return (_Utils_eq(player, red) && matches(active.red)) ? _Utils_update(
						active,
						{
							red: $elm$core$Maybe$Just(to)
						}) : (((!_Utils_eq(player, red)) && matches(active.blue)) ? _Utils_update(
						active,
						{
							blue: $elm$core$Maybe$Just(to)
						}) : active);
				} else {
					return active;
				}
			case 'KnockedOut':
				var pokemon = action.a.pokemon;
				var matches = function (side) {
					if (side.$ === 'Just') {
						var c = side.a;
						return _Utils_eq(c.id, pokemon.card.id);
					} else {
						return false;
					}
				};
				return (_Utils_eq(pokemon.player, red) && matches(active.red)) ? _Utils_update(
					active,
					{red: $elm$core$Maybe$Nothing}) : (((!_Utils_eq(pokemon.player, red)) && matches(active.blue)) ? _Utils_update(
					active,
					{blue: $elm$core$Maybe$Nothing}) : active);
			case 'MovedToActive':
				var pokemon = action.a.pokemon;
				return A4($author$project$Main$setActive, red, pokemon.player, pokemon.card, active);
			case 'Switched':
				var player = action.a.player;
				var from = action.a.from;
				return A4($author$project$Main$setActive, red, player, from, active);
			case 'Retreated':
				var player = action.a.player;
				var card = action.a.card;
				var matches = function (side) {
					if (side.$ === 'Just') {
						var c = side.a;
						return _Utils_eq(c.id, card.id);
					} else {
						return false;
					}
				};
				return (_Utils_eq(player, red) && matches(active.red)) ? _Utils_update(
					active,
					{red: $elm$core$Maybe$Nothing}) : (((!_Utils_eq(player, red)) && matches(active.blue)) ? _Utils_update(
					active,
					{blue: $elm$core$Maybe$Nothing}) : active);
			default:
				return active;
		}
	});
var $author$project$Main$applyGroupToActive = F3(
	function (red, active, group) {
		var active1 = A3($author$project$Main$applyActionToActive, red, group.action, active);
		return A3(
			$elm$core$List$foldl,
			F2(
				function (detail, a) {
					return A3(
						$elm$core$List$foldl,
						F2(
							function (bullet, ba) {
								return A3($author$project$Main$applyActionToActive, red, bullet.action, ba);
							}),
						A3($author$project$Main$applyActionToActive, red, detail.action, a),
						detail.bullets);
				}),
			active1,
			group.details);
	});
var $elm$core$Tuple$pair = F2(
	function (a, b) {
		return _Utils_Tuple2(a, b);
	});
var $author$project$Main$findEntryByInstance = F2(
	function (iid, state) {
		return A2(
			$elm$core$Maybe$map,
			$elm$core$Tuple$first,
			$elm$core$List$head(
				A2(
					$elm$core$List$filter,
					function (_v0) {
						var e = _v0.b;
						return _Utils_eq(e.instanceId, iid);
					},
					A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, state))));
	});
var $author$project$Main$findEntryIndex = F4(
	function (player, cardId, position, state) {
		return A2(
			$elm$core$Maybe$map,
			$elm$core$Tuple$first,
			$elm$core$List$head(
				A2(
					$elm$core$List$filter,
					function (_v0) {
						var e = _v0.b;
						return _Utils_eq(e.player, player) && (_Utils_eq(e.cardId, cardId) && _Utils_eq(e.position, position));
					},
					A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, state))));
	});
var $author$project$Main$updateAt = F3(
	function (idx, f, list) {
		return A2(
			$elm$core$List$indexedMap,
			F2(
				function (i, x) {
					return _Utils_eq(i, idx) ? f(x) : x;
				}),
			list);
	});
var $author$project$Main$moveAttachments = F5(
	function (player, cardId, fromPos, toPos, state) {
		var _v0 = A4($author$project$Main$findEntryIndex, player, cardId, fromPos, state);
		if (_v0.$ === 'Just') {
			var idx = _v0.a;
			return A3(
				$author$project$Main$updateAt,
				idx,
				function (e) {
					return _Utils_update(
						e,
						{position: toPos});
				},
				state);
		} else {
			return state;
		}
	});
var $author$project$Main$nthBenchInstance = F4(
	function (player, cardId, n, state) {
		var bench = A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2(
				$elm$core$Dict$get,
				_Utils_Tuple2(player, cardId),
				state.bench));
		var active = A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2(
				$elm$core$Maybe$map,
				$elm$core$List$singleton,
				A2(
					$elm$core$Maybe$andThen,
					$elm$core$Basics$identity,
					A2(
						$elm$core$Dict$get,
						_Utils_Tuple2(player, cardId),
						state.activeSpot))));
		return $elm$core$List$head(
			A2(
				$elm$core$List$drop,
				n,
				_Utils_ap(bench, active)));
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
var $author$project$Main$applyActionToAttachments = F4(
	function (preInstances, postInstances, action, state) {
		switch (action.$) {
			case 'Attached':
				var player = action.a.player;
				var item = action.a.item;
				var target = action.a.target;
				var position = action.a.position;
				var maybeIid = function () {
					if (position.$ === 'BenchSpot') {
						return A4($author$project$Main$nthBenchInstance, player, target.card.id, 0, postInstances);
					} else {
						return A3($author$project$Main$firstInstance, player, target.card.id, postInstances);
					}
				}();
				if (maybeIid.$ === 'Nothing') {
					return state;
				} else {
					var iid = maybeIid.a;
					var _v2 = A2($author$project$Main$findEntryByInstance, iid, state);
					if (_v2.$ === 'Just') {
						var idx = _v2.a;
						return A3(
							$author$project$Main$updateAt,
							idx,
							function (e) {
								return _Utils_update(
									e,
									{
										items: A2($elm$core$List$cons, item, e.items)
									});
							},
							state);
					} else {
						return _Utils_ap(
							state,
							_List_fromArray(
								[
									{
									cardId: target.card.id,
									instanceId: iid,
									items: _List_fromArray(
										[item]),
									player: player,
									position: position
								}
								]));
					}
				}
			case 'KnockedOut':
				var pokemon = action.a.pokemon;
				var removeIdx = F2(
					function (idx, st) {
						return _Utils_ap(
							A2($elm$core$List$take, idx, st),
							A2($elm$core$List$drop, idx + 1, st));
					});
				var maybeIid = A2(
					$elm$core$Maybe$andThen,
					$elm$core$Basics$identity,
					A2(
						$elm$core$Dict$get,
						_Utils_Tuple2(pokemon.player, pokemon.card.id),
						preInstances.activeSpot));
				var _v4 = A2(
					$elm$core$Maybe$andThen,
					function (iid) {
						return A2($author$project$Main$findEntryByInstance, iid, state);
					},
					maybeIid);
				if (_v4.$ === 'Just') {
					var idx = _v4.a;
					return A2(removeIdx, idx, state);
				} else {
					var _v5 = A4($author$project$Main$findEntryIndex, pokemon.player, pokemon.card.id, $author$project$Action$ActiveSpot, state);
					if (_v5.$ === 'Just') {
						var idx = _v5.a;
						return A2(removeIdx, idx, state);
					} else {
						var _v6 = A4($author$project$Main$findEntryIndex, pokemon.player, pokemon.card.id, $author$project$Action$BenchSpot, state);
						if (_v6.$ === 'Just') {
							var idx = _v6.a;
							return A2(removeIdx, idx, state);
						} else {
							return state;
						}
					}
				}
			case 'Evolved':
				var player = action.a.player;
				var to = action.a.to;
				var _v7 = A3($author$project$Main$firstInstance, player, to.id, postInstances);
				if (_v7.$ === 'Nothing') {
					return state;
				} else {
					var iid = _v7.a;
					var _v8 = A2($author$project$Main$findEntryByInstance, iid, state);
					if (_v8.$ === 'Nothing') {
						return state;
					} else {
						var idx = _v8.a;
						return A3(
							$author$project$Main$updateAt,
							idx,
							function (e) {
								return _Utils_update(
									e,
									{cardId: to.id});
							},
							state);
					}
				}
			case 'CardDiscardedFrom':
				var card = action.a.card;
				var pokemon = action.a.pokemon;
				var tryRemove = function (pos) {
					var _v11 = A4($author$project$Main$findEntryIndex, pokemon.player, pokemon.card.id, pos, state);
					if (_v11.$ === 'Just') {
						var idx = _v11.a;
						var entry = $elm$core$List$head(
							A2($elm$core$List$drop, idx, state));
						if (entry.$ === 'Just') {
							var e = entry.a;
							return A2(
								$elm$core$List$any,
								function (c) {
									return _Utils_eq(c.id, card.id);
								},
								e.items) ? $elm$core$Maybe$Just(
								A3(
									$author$project$Main$updateAt,
									idx,
									function (en) {
										return _Utils_update(
											en,
											{
												items: A2($author$project$Main$removeFirstById, card.id, en.items)
											});
									},
									state)) : $elm$core$Maybe$Nothing;
						} else {
							return $elm$core$Maybe$Nothing;
						}
					} else {
						return $elm$core$Maybe$Nothing;
					}
				};
				var _v9 = tryRemove($author$project$Action$ActiveSpot);
				if (_v9.$ === 'Just') {
					var updated = _v9.a;
					return updated;
				} else {
					var _v10 = tryRemove($author$project$Action$BenchSpot);
					if (_v10.$ === 'Just') {
						var updated = _v10.a;
						return updated;
					} else {
						return state;
					}
				}
			case 'Switched':
				var player = action.a.player;
				var from = action.a.from;
				var to = action.a.to;
				return ($elm$core$String$isEmpty(to.id) ? $elm$core$Basics$identity : A4($author$project$Main$moveAttachments, player, to.id, $author$project$Action$ActiveSpot, $author$project$Action$BenchSpot))(
					A5($author$project$Main$moveAttachments, player, from.id, $author$project$Action$BenchSpot, $author$project$Action$ActiveSpot, state));
			case 'MovedToActive':
				var pokemon = action.a.pokemon;
				var _v13 = A2(
					$elm$core$Maybe$andThen,
					$elm$core$Basics$identity,
					A2(
						$elm$core$Dict$get,
						_Utils_Tuple2(pokemon.player, pokemon.card.id),
						preInstances.activeSpot));
				if (_v13.$ === 'Just') {
					return state;
				} else {
					var _v14 = A3($author$project$Main$firstInstance, pokemon.player, pokemon.card.id, postInstances);
					if (_v14.$ === 'Just') {
						var iid = _v14.a;
						var _v15 = A2($author$project$Main$findEntryByInstance, iid, state);
						if (_v15.$ === 'Just') {
							var idx = _v15.a;
							return A3(
								$author$project$Main$updateAt,
								idx,
								function (e) {
									return _Utils_update(
										e,
										{position: $author$project$Action$ActiveSpot});
								},
								state);
						} else {
							return state;
						}
					} else {
						return A5($author$project$Main$moveAttachments, pokemon.player, pokemon.card.id, $author$project$Action$BenchSpot, $author$project$Action$ActiveSpot, state);
					}
				}
			case 'Retreated':
				var player = action.a.player;
				var card = action.a.card;
				var _v16 = A2(
					$elm$core$Maybe$andThen,
					$elm$core$Basics$identity,
					A2(
						$elm$core$Dict$get,
						_Utils_Tuple2(player, card.id),
						preInstances.activeSpot));
				if (_v16.$ === 'Just') {
					var iid = _v16.a;
					var _v17 = A2($author$project$Main$findEntryByInstance, iid, state);
					if (_v17.$ === 'Just') {
						var idx = _v17.a;
						return A3(
							$author$project$Main$updateAt,
							idx,
							function (e) {
								return _Utils_update(
									e,
									{position: $author$project$Action$BenchSpot});
							},
							state);
					} else {
						return state;
					}
				} else {
					return A5($author$project$Main$moveAttachments, player, card.id, $author$project$Action$ActiveSpot, $author$project$Action$BenchSpot, state);
				}
			default:
				return state;
		}
	});
var $author$project$Main$applyGroupToAttachments = F4(
	function (preInstances, postInstances, group, state) {
		var state1 = A4($author$project$Main$applyActionToAttachments, preInstances, postInstances, group.action, state);
		return A3(
			$elm$core$List$foldl,
			F2(
				function (detail, s) {
					var s1 = A4($author$project$Main$applyActionToAttachments, preInstances, postInstances, detail.action, s);
					var s2 = A3(
						$elm$core$List$foldl,
						F2(
							function (bullet, bs) {
								return A4($author$project$Main$applyActionToAttachments, preInstances, postInstances, bullet.action, bs);
							}),
						s1,
						detail.bullets);
					var _v0 = detail.action;
					if (_v0.$ === 'NCardsDiscardedFrom') {
						var pokemon = _v0.a.pokemon;
						var sourceIid = A2(
							$elm$core$Maybe$andThen,
							$elm$core$Basics$identity,
							A2(
								$elm$core$Dict$get,
								_Utils_Tuple2(pokemon.player, pokemon.card.id),
								preInstances.activeSpot));
						var removeFromSource = F2(
							function (card, bs) {
								if (sourceIid.$ === 'Just') {
									var iid = sourceIid.a;
									var _v2 = A2($author$project$Main$findEntryByInstance, iid, bs);
									if (_v2.$ === 'Just') {
										var idx = _v2.a;
										var _v3 = $elm$core$List$head(
											A2($elm$core$List$drop, idx, bs));
										if (_v3.$ === 'Just') {
											var e = _v3.a;
											return A2(
												$elm$core$List$any,
												function (c) {
													return _Utils_eq(c.id, card.id);
												},
												e.items) ? A3(
												$author$project$Main$updateAt,
												idx,
												function (en) {
													return _Utils_update(
														en,
														{
															items: A2($author$project$Main$removeFirstById, card.id, en.items)
														});
												},
												bs) : bs;
										} else {
											return bs;
										}
									} else {
										return bs;
									}
								} else {
									return A4(
										$author$project$Main$applyActionToAttachments,
										preInstances,
										postInstances,
										$author$project$Action$CardDiscardedFrom(
											{card: card, pokemon: pokemon}),
										bs);
								}
							});
						return A3(
							$elm$core$List$foldl,
							F2(
								function (bullet, bs) {
									return A3(
										$elm$core$List$foldl,
										F2(
											function (card, bbs) {
												return A2(removeFromSource, card, bbs);
											}),
										bs,
										A2(
											$elm$core$List$filterMap,
											$author$project$Action$parseCardRef,
											A2($elm$core$String$split, ', ', bullet.raw)));
								}),
							s2,
							detail.bullets);
					} else {
						return s2;
					}
				}),
			state1,
			group.details);
	});
var $author$project$Main$addToBench = F4(
	function (red, player, card, bench) {
		return _Utils_eq(player, red) ? _Utils_update(
			bench,
			{
				red: _Utils_ap(
					bench.red,
					_List_fromArray(
						[card]))
			}) : _Utils_update(
			bench,
			{
				blue: _Utils_ap(
					bench.blue,
					_List_fromArray(
						[card]))
			});
	});
var $author$project$Main$removeFromBench = F4(
	function (red, player, cardId, bench) {
		var removeFirst = function (list) {
			if (!list.b) {
				return _List_Nil;
			} else {
				var x = list.a;
				var rest = list.b;
				return _Utils_eq(x.id, cardId) ? rest : A2(
					$elm$core$List$cons,
					x,
					removeFirst(rest));
			}
		};
		return _Utils_eq(player, red) ? _Utils_update(
			bench,
			{
				red: removeFirst(bench.red)
			}) : _Utils_update(
			bench,
			{
				blue: removeFirst(bench.blue)
			});
	});
var $author$project$Main$replaceOnBench = F5(
	function (red, player, fromId, to, bench) {
		var replaceFirst = function (list) {
			if (!list.b) {
				return _List_Nil;
			} else {
				var x = list.a;
				var rest = list.b;
				return _Utils_eq(x.id, fromId) ? A2($elm$core$List$cons, to, rest) : A2(
					$elm$core$List$cons,
					x,
					replaceFirst(rest));
			}
		};
		return _Utils_eq(player, red) ? _Utils_update(
			bench,
			{
				red: replaceFirst(bench.red)
			}) : _Utils_update(
			bench,
			{
				blue: replaceFirst(bench.blue)
			});
	});
var $author$project$Main$prependToBench = F4(
	function (red, player, card, bench) {
		return _Utils_eq(player, red) ? _Utils_update(
			bench,
			{
				red: A2($elm$core$List$cons, card, bench.red)
			}) : _Utils_update(
			bench,
			{
				blue: A2($elm$core$List$cons, card, bench.blue)
			});
	});
var $author$project$Main$retreatToBench = F4(
	function (red, player, card, bench) {
		return $author$project$Main$retreatToFront ? A4($author$project$Main$prependToBench, red, player, card, bench) : A4($author$project$Main$addToBench, red, player, card, bench);
	});
var $author$project$Main$applyActionToBench = F4(
	function (red, active, action, bench) {
		switch (action.$) {
			case 'PlayedPokemon':
				var player = action.a.player;
				var card = action.a.card;
				var position = action.a.position;
				if (position.$ === 'BenchSpot') {
					return A4($author$project$Main$addToBench, red, player, card, bench);
				} else {
					return bench;
				}
			case 'DrewCard':
				var player = action.a.player;
				var card = action.a.card;
				var andPlayed = action.a.andPlayed;
				if ((andPlayed.$ === 'Just') && (andPlayed.a.$ === 'BenchSpot')) {
					var _v3 = andPlayed.a;
					return A4($author$project$Main$addToBench, red, player, card, bench);
				} else {
					return bench;
				}
			case 'Evolved':
				var player = action.a.player;
				var from = action.a.from;
				var to = action.a.to;
				var position = action.a.position;
				if (position.$ === 'BenchSpot') {
					return A5($author$project$Main$replaceOnBench, red, player, from.id, to, bench);
				} else {
					return bench;
				}
			case 'KnockedOut':
				var pokemon = action.a.pokemon;
				var isActive = _Utils_eq(
					$elm$core$Maybe$Just(pokemon.card.id),
					A2(
						$elm$core$Maybe$map,
						function ($) {
							return $.id;
						},
						_Utils_eq(pokemon.player, red) ? active.red : active.blue));
				return isActive ? bench : A4($author$project$Main$removeFromBench, red, pokemon.player, pokemon.card.id, bench);
			case 'MovedToActive':
				var pokemon = action.a.pokemon;
				var alreadyActive = _Utils_eq(
					$elm$core$Maybe$Just(pokemon.card.id),
					A2(
						$elm$core$Maybe$map,
						function ($) {
							return $.id;
						},
						_Utils_eq(pokemon.player, red) ? active.red : active.blue));
				return alreadyActive ? bench : A4($author$project$Main$removeFromBench, red, pokemon.player, pokemon.card.id, bench);
			case 'Retreated':
				var player = action.a.player;
				var card = action.a.card;
				return A4($author$project$Main$retreatToBench, red, player, card, bench);
			case 'Switched':
				var player = action.a.player;
				var from = action.a.from;
				var to = action.a.to;
				return ($elm$core$String$isEmpty(to.id) ? $elm$core$Basics$identity : A3($author$project$Main$retreatToBench, red, player, to))(
					A4($author$project$Main$removeFromBench, red, player, from.id, bench));
			default:
				return bench;
		}
	});
var $author$project$Main$pokemonAbilityPlayedCardId = function (group) {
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
var $author$project$Main$isPokemonAbilityGroup = function (group) {
	var _v0 = $author$project$Main$pokemonAbilityPlayedCardId(group);
	if (_v0.$ === 'Nothing') {
		return false;
	} else {
		var cardId = _v0.a;
		var orderIsAbility = function () {
			var _v3 = group.action;
			if (_v3.$ === 'PlayedTrainer') {
				var indexed = A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, group.details);
				var firstShuffleIndex = $elm$core$List$head(
					A2(
						$elm$core$List$filterMap,
						function (_v7) {
							var i = _v7.a;
							var d = _v7.b;
							var _v8 = d.action;
							if (_v8.$ === 'ShuffledInto') {
								return $elm$core$Maybe$Just(i);
							} else {
								return $elm$core$Maybe$Nothing;
							}
						},
						indexed));
				var firstDrewIndex = $elm$core$List$head(
					A2(
						$elm$core$List$filterMap,
						function (_v5) {
							var i = _v5.a;
							var d = _v5.b;
							var _v6 = d.action;
							if (_v6.$ === 'DrewCount') {
								return $elm$core$Maybe$Just(i);
							} else {
								return $elm$core$Maybe$Nothing;
							}
						},
						indexed));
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
var $author$project$Main$applyGroupToBench = F4(
	function (red, active, bench, group) {
		var pokemonAbilityCardId = $author$project$Main$isPokemonAbilityGroup(group) ? $author$project$Main$pokemonAbilityPlayedCardId(group) : $elm$core$Maybe$Nothing;
		var bench1 = A4($author$project$Main$applyActionToBench, red, active, group.action, bench);
		return A3(
			$elm$core$List$foldl,
			F2(
				function (detail, b) {
					var b1 = function () {
						var _v0 = detail.action;
						switch (_v0.$) {
							case 'DrewAndPlayed':
								var player = _v0.a.player;
								var position = _v0.a.position;
								if (position.$ === 'BenchSpot') {
									return A3(
										$elm$core$List$foldl,
										A2($author$project$Main$addToBench, red, player),
										b,
										$author$project$Main$detailCardList(detail));
								} else {
									return b;
								}
							case 'ShuffledInto':
								var player = _v0.a.player;
								if (pokemonAbilityCardId.$ === 'Just') {
									var cardId = pokemonAbilityCardId.a;
									return A4($author$project$Main$removeFromBench, red, player, cardId, b);
								} else {
									return A4($author$project$Main$applyActionToBench, red, active, detail.action, b);
								}
							default:
								return A4($author$project$Main$applyActionToBench, red, active, detail.action, b);
						}
					}();
					return A3(
						$elm$core$List$foldl,
						F2(
							function (bullet, bb) {
								return A4($author$project$Main$applyActionToBench, red, active, bullet.action, bb);
							}),
						b1,
						detail.bullets);
				}),
			bench1,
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
var $author$project$Main$applyActionToDiscard = F4(
	function (red, bulletCards, action, state) {
		switch (action.$) {
			case 'PlayedTrainer':
				var player = action.a.player;
				var card = action.a.card;
				return A4(
					$author$project$Main$discardAdd,
					red,
					player,
					_List_fromArray(
						[card]),
					state);
			case 'CardDiscardedFrom':
				var card = action.a.card;
				var pokemon = action.a.pokemon;
				return A4(
					$author$project$Main$discardAdd,
					red,
					pokemon.player,
					_List_fromArray(
						[card]),
					state);
			case 'NCardsDiscardedFrom':
				var pokemon = action.a.pokemon;
				return A4($author$project$Main$discardAdd, red, pokemon.player, bulletCards, state);
			case 'Discarded':
				var player = action.a.player;
				return A4($author$project$Main$discardAdd, red, player, bulletCards, state);
			case 'DiscardedCard':
				var player = action.a.player;
				var card = action.a.card;
				return A4(
					$author$project$Main$discardAdd,
					red,
					player,
					_List_fromArray(
						[card]),
					state);
			case 'KnockedOut':
				var pokemon = action.a.pokemon;
				return A4(
					$author$project$Main$discardAdd,
					red,
					pokemon.player,
					_List_fromArray(
						[pokemon.card]),
					state);
			case 'MovedToHand':
				var player = action.a.player;
				var card = action.a.card;
				if (card.$ === 'Just') {
					var c = card.a;
					return A4(
						$author$project$Main$discardRemove,
						red,
						player,
						_List_fromArray(
							[c]),
						state);
				} else {
					return A4($author$project$Main$discardRemove, red, player, bulletCards, state);
				}
			case 'MovedToDiscard':
				var owner = action.a.owner;
				return A4($author$project$Main$discardAdd, red, owner, bulletCards, state);
			default:
				return state;
		}
	});
var $elm$core$List$concatMap = F2(
	function (f, list) {
		return $elm$core$List$concat(
			A2($elm$core$List$map, f, list));
	});
var $author$project$Main$bulletCardRefs = function (bullets) {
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
var $author$project$Main$isDiscardShuffleGroup = function (group) {
	var _v0 = group.action;
	if (_v0.$ === 'PlayedTrainer') {
		var card = _v0.a.card;
		return card.name === 'Energy Recycler';
	} else {
		return false;
	}
};
var $author$project$Main$applyGroupToDiscard = F3(
	function (red, discard, group) {
		var d1 = $author$project$Main$isPokemonAbilityGroup(group) ? discard : A4($author$project$Main$applyActionToDiscard, red, _List_Nil, group.action, discard);
		return A3(
			$elm$core$List$foldl,
			F2(
				function (detail, d) {
					var cards = $author$project$Main$bulletCardRefs(detail.bullets);
					var d2 = A4($author$project$Main$applyActionToDiscard, red, cards, detail.action, d);
					if ($author$project$Main$isDiscardShuffleGroup(group)) {
						var _v0 = detail.action;
						if (_v0.$ === 'ShuffledInto') {
							var player = _v0.a.player;
							var card = _v0.a.card;
							if (card.$ === 'Just') {
								var c = card.a;
								return A4(
									$author$project$Main$discardRemove,
									red,
									player,
									_List_fromArray(
										[c]),
									d2);
							} else {
								return A4($author$project$Main$discardRemove, red, player, cards, d2);
							}
						} else {
							return d2;
						}
					} else {
						return d2;
					}
				}),
			d1,
			group.details);
	});
var $elm$core$Set$insert = F2(
	function (key, _v0) {
		var dict = _v0.a;
		return $elm$core$Set$Set_elm_builtin(
			A3($elm$core$Dict$insert, key, _Utils_Tuple0, dict));
	});
var $elm$core$Dict$member = F2(
	function (key, dict) {
		var _v0 = A2($elm$core$Dict$get, key, dict);
		if (_v0.$ === 'Just') {
			return true;
		} else {
			return false;
		}
	});
var $elm$core$Set$member = F2(
	function (key, _v0) {
		var dict = _v0.a;
		return A2($elm$core$Dict$member, key, dict);
	});
var $author$project$CardCountCheck$resolveBuriedInstance = F3(
	function (pokemon, preInstances, dict) {
		var benchCandidates = A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2(
				$elm$core$Dict$get,
				_Utils_Tuple2(pokemon.player, pokemon.card.id),
				preInstances.bench));
		var activeCandidate = A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2(
				$elm$core$Maybe$map,
				$elm$core$List$singleton,
				A2(
					$elm$core$Maybe$andThen,
					$elm$core$Basics$identity,
					A2(
						$elm$core$Dict$get,
						_Utils_Tuple2(pokemon.player, pokemon.card.id),
						preInstances.activeSpot))));
		var candidates = _Utils_ap(activeCandidate, benchCandidates);
		var _v0 = A2(
			$elm$core$List$filter,
			function (iid) {
				return A2($elm$core$Dict$member, iid, dict);
			},
			candidates);
		if (_v0.b) {
			var iid = _v0.a;
			return $elm$core$Maybe$Just(iid);
		} else {
			return $elm$core$List$head(candidates);
		}
	});
var $author$project$CardCountCheck$applyActionToEvolution = F4(
	function (red, preInstances, action, evo) {
		switch (action.$) {
			case 'Evolved':
				var player = action.a.player;
				var from = action.a.from;
				var to = action.a.to;
				var position = action.a.position;
				var movedIid = function () {
					if (position.$ === 'BenchSpot') {
						return A2(
							$elm$core$Maybe$andThen,
							$elm$core$List$head,
							A2(
								$elm$core$Dict$get,
								_Utils_Tuple2(player, from.id),
								preInstances.bench));
					} else {
						return A2(
							$elm$core$Maybe$andThen,
							$elm$core$Basics$identity,
							A2(
								$elm$core$Dict$get,
								_Utils_Tuple2(player, from.id),
								preInstances.activeSpot));
					}
				}();
				if (movedIid.$ === 'Nothing') {
					return evo;
				} else {
					var iid = movedIid.a;
					var dict = _Utils_eq(player, red) ? evo.red : evo.blue;
					var newDepth = A2(
						$elm$core$Maybe$withDefault,
						0,
						A2($elm$core$Dict$get, iid, dict)) + 1;
					var newDict = A3($elm$core$Dict$insert, iid, newDepth, dict);
					return _Utils_eq(player, red) ? _Utils_update(
						evo,
						{
							preEvoIds: A2($elm$core$Set$insert, from.id, evo.preEvoIds),
							red: newDict
						}) : _Utils_update(
						evo,
						{
							blue: newDict,
							preEvoIds: A2($elm$core$Set$insert, from.id, evo.preEvoIds)
						});
				}
			case 'KnockedOut':
				return evo;
			case 'CardDiscardedFrom':
				var card = action.a.card;
				var pokemon = action.a.pokemon;
				if (!A2($elm$core$Set$member, card.id, evo.preEvoIds)) {
					return evo;
				} else {
					var dict = _Utils_eq(pokemon.player, red) ? evo.red : evo.blue;
					var _v3 = A3($author$project$CardCountCheck$resolveBuriedInstance, pokemon, preInstances, dict);
					if (_v3.$ === 'Nothing') {
						return evo;
					} else {
						var iid = _v3.a;
						var currentDepth = A2(
							$elm$core$Maybe$withDefault,
							0,
							A2($elm$core$Dict$get, iid, dict));
						var newDict = (currentDepth <= 1) ? A2($elm$core$Dict$remove, iid, dict) : A3($elm$core$Dict$insert, iid, currentDepth - 1, dict);
						return _Utils_eq(pokemon.player, red) ? _Utils_update(
							evo,
							{red: newDict}) : _Utils_update(
							evo,
							{blue: newDict});
					}
				}
			default:
				return evo;
		}
	});
var $author$project$CardCountCheck$applyNCardsDiscardedToEvolution = F5(
	function (red, preInstances, pokemon, bullets, evo) {
		var cardListCards = A2(
			$elm$core$List$concatMap,
			function (b) {
				var _v1 = b.action;
				if (_v1.$ === 'CardList') {
					var cards = _v1.a;
					return cards;
				} else {
					return _List_Nil;
				}
			},
			bullets);
		var preEvoCount = $elm$core$List$isEmpty(cardListCards) ? (-1) : $elm$core$List$length(
			A2(
				$elm$core$List$filter,
				function (card) {
					return A2($elm$core$Set$member, card.id, evo.preEvoIds);
				},
				cardListCards));
		if (_Utils_eq(preEvoCount, -1) || (!preEvoCount)) {
			return evo;
		} else {
			var dict = _Utils_eq(pokemon.player, red) ? evo.red : evo.blue;
			var _v0 = A3($author$project$CardCountCheck$resolveBuriedInstance, pokemon, preInstances, dict);
			if (_v0.$ === 'Nothing') {
				return evo;
			} else {
				var iid = _v0.a;
				var currentDepth = A2(
					$elm$core$Maybe$withDefault,
					0,
					A2($elm$core$Dict$get, iid, dict));
				var newDict = (_Utils_cmp(currentDepth, preEvoCount) < 1) ? A2($elm$core$Dict$remove, iid, dict) : A3($elm$core$Dict$insert, iid, currentDepth - preEvoCount, dict);
				return _Utils_eq(pokemon.player, red) ? _Utils_update(
					evo,
					{red: newDict}) : _Utils_update(
					evo,
					{blue: newDict});
			}
		}
	});
var $author$project$CardCountCheck$applyGroupToEvolution = F4(
	function (red, preInstances, evo, group) {
		var isPokemonAbility = $author$project$Main$isPokemonAbilityGroup(group);
		var evo1 = A4($author$project$CardCountCheck$applyActionToEvolution, red, preInstances, group.action, evo);
		return A3(
			$elm$core$List$foldl,
			F2(
				function (detail, acc) {
					var _v0 = detail.action;
					switch (_v0.$) {
						case 'NCardsDiscardedFrom':
							var pokemon = _v0.a.pokemon;
							return A5($author$project$CardCountCheck$applyNCardsDiscardedToEvolution, red, preInstances, pokemon, detail.bullets, acc);
						case 'ShuffledInto':
							var player = _v0.a.player;
							if (isPokemonAbility) {
								var playerDict = _Utils_eq(player, red) ? acc.red : acc.blue;
								var decrementOne = F2(
									function (dict, iid) {
										var _v2 = A2($elm$core$Dict$get, iid, dict);
										if (_v2.$ === 'Nothing') {
											return dict;
										} else {
											if (_v2.a === 1) {
												return A2($elm$core$Dict$remove, iid, dict);
											} else {
												var n = _v2.a;
												return A3($elm$core$Dict$insert, iid, n - 1, dict);
											}
										}
									});
								var _v1 = A2(
									$elm$core$Maybe$andThen,
									function (cid) {
										return A3(
											$author$project$CardCountCheck$resolveBuriedInstance,
											{
												card: {id: cid, name: ''},
												player: player
											},
											preInstances,
											playerDict);
									},
									$author$project$Main$pokemonAbilityPlayedCardId(group));
								if (_v1.$ === 'Nothing') {
									return acc;
								} else {
									var iid = _v1.a;
									return _Utils_eq(player, red) ? _Utils_update(
										acc,
										{
											red: A2(decrementOne, acc.red, iid)
										}) : _Utils_update(
										acc,
										{
											blue: A2(decrementOne, acc.blue, iid)
										});
								}
							} else {
								return A3(
									$elm$core$List$foldl,
									F2(
										function (bullet, a) {
											return A4($author$project$CardCountCheck$applyActionToEvolution, red, preInstances, bullet.action, a);
										}),
									A4($author$project$CardCountCheck$applyActionToEvolution, red, preInstances, detail.action, acc),
									detail.bullets);
							}
						default:
							return A3(
								$elm$core$List$foldl,
								F2(
									function (bullet, a) {
										return A4($author$project$CardCountCheck$applyActionToEvolution, red, preInstances, bullet.action, a);
									}),
								A4($author$project$CardCountCheck$applyActionToEvolution, red, preInstances, detail.action, acc),
								detail.bullets);
					}
				}),
			evo1,
			group.details);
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
var $author$project$Main$removeById = F4(
	function (red, player, cardId, hand) {
		var removeFallback = function (list) {
			if (!list.b) {
				return _List_Nil;
			} else {
				var x = list.a;
				var rest = list.b;
				if (x.$ === 'Nothing') {
					return rest;
				} else {
					return A2(
						$elm$core$List$cons,
						x,
						removeFallback(rest));
				}
			}
		};
		var remove = function (list) {
			if (!list.b) {
				return _List_Nil;
			} else {
				var x = list.a;
				var rest = list.b;
				if (x.$ === 'Just') {
					var c = x.a;
					return _Utils_eq(c.id, cardId) ? rest : A2(
						$elm$core$List$cons,
						x,
						remove(rest));
				} else {
					return A2(
						$elm$core$List$cons,
						x,
						remove(rest));
				}
			}
		};
		var attempt = function (list) {
			var reduced = remove(list);
			return (_Utils_cmp(
				$elm$core$List$length(reduced),
				$elm$core$List$length(list)) < 0) ? reduced : removeFallback(list);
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
var $author$project$Main$applyDetailAction = F3(
	function (red, hand, detail) {
		var _v0 = detail.action;
		switch (_v0.$) {
			case 'DrewCount':
				var player = _v0.a.player;
				var count = _v0.a.count;
				var known = $author$project$Main$detailCardList(detail);
				return $elm$core$List$isEmpty(known) ? A4($author$project$Main$addUnknowns, red, player, count, hand) : A4($author$project$Main$addKnownCards, red, player, known, hand);
			case 'Drew':
				var player = _v0.a.player;
				var card = _v0.a.card;
				return A4($author$project$Main$addCard, red, player, card, hand);
			case 'DrewCard':
				var player = _v0.a.player;
				var card = _v0.a.card;
				var andPlayed = _v0.a.andPlayed;
				if (andPlayed.$ === 'Nothing') {
					return A4(
						$author$project$Main$addCard,
						red,
						player,
						$elm$core$Maybe$Just(card),
						hand);
				} else {
					return hand;
				}
			case 'CardAddedToHand':
				var card = _v0.a.card;
				var player = _v0.a.player;
				return A4($author$project$Main$addCard, red, player, card, hand);
			case 'MovedToHand':
				var player = _v0.a.player;
				var card = _v0.a.card;
				var count = _v0.a.count;
				if (card.$ === 'Just') {
					var c = card.a;
					return A4(
						$author$project$Main$addCard,
						red,
						player,
						$elm$core$Maybe$Just(c),
						hand);
				} else {
					return A4(
						$author$project$Main$addUnknowns,
						red,
						player,
						A2($elm$core$Maybe$withDefault, 1, count),
						hand);
				}
			case 'Attached':
				var player = _v0.a.player;
				var item = _v0.a.item;
				return A4($author$project$Main$removeById, red, player, item.id, hand);
			case 'DiscardedCard':
				var player = _v0.a.player;
				var card = _v0.a.card;
				return A4($author$project$Main$cardIsInHand, red, player, card.id, hand) ? A4($author$project$Main$removeById, red, player, card.id, hand) : hand;
			case 'Discarded':
				var player = _v0.a.player;
				var count = _v0.a.count;
				var known = $author$project$Main$detailCardList(detail);
				return $elm$core$List$isEmpty(known) ? A4($author$project$Main$removeN, red, player, count, hand) : A3(
					$elm$core$List$foldl,
					F2(
						function (card, h) {
							return A4($author$project$Main$removeById, red, player, card.id, h);
						}),
					hand,
					known);
			case 'ShuffledInto':
				var player = _v0.a.player;
				var card = _v0.a.card;
				var count = _v0.a.count;
				if (card.$ === 'Just') {
					var c = card.a;
					return A4($author$project$Main$removeById, red, player, c.id, hand);
				} else {
					var known = $author$project$Main$detailCardList(detail);
					return $elm$core$List$isEmpty(known) ? A4(
						$author$project$Main$removeN,
						red,
						player,
						A2($elm$core$Maybe$withDefault, 1, count),
						hand) : A3(
						$elm$core$List$foldl,
						F2(
							function (c, h) {
								return A4($author$project$Main$removeById, red, player, c.id, h);
							}),
						hand,
						known);
				}
			case 'PutOnTop':
				var player = _v0.a.player;
				var card = _v0.a.card;
				return A4($author$project$Main$removeById, red, player, card.id, hand);
			case 'PutOnBottom':
				var player = _v0.a.player;
				var card = _v0.a.card;
				var count = _v0.a.count;
				if (card.$ === 'Just') {
					var c = card.a;
					return A4($author$project$Main$removeById, red, player, c.id, hand);
				} else {
					return A4(
						$author$project$Main$removeN,
						red,
						player,
						A2($elm$core$Maybe$withDefault, 1, count),
						hand);
				}
			case 'PlayedPokemon':
				var player = _v0.a.player;
				var card = _v0.a.card;
				return A4($author$project$Main$removeById, red, player, card.id, hand);
			case 'PlayedTrainer':
				var player = _v0.a.player;
				var card = _v0.a.card;
				return A4($author$project$Main$removeById, red, player, card.id, hand);
			case 'Evolved':
				var player = _v0.a.player;
				var to = _v0.a.to;
				return A4($author$project$Main$removeById, red, player, to.id, hand);
			case 'MovedToDiscard':
				var owner = _v0.a.owner;
				var count = _v0.a.count;
				var known = $author$project$Main$detailCardList(detail);
				return $elm$core$List$isEmpty(known) ? A4($author$project$Main$removeN, red, owner, count, hand) : A3(
					$elm$core$List$foldl,
					F2(
						function (card, h) {
							return A4($author$project$Main$removeById, red, owner, card.id, h);
						}),
					hand,
					known);
			default:
				return hand;
		}
	});
var $author$project$Main$bulletCardList = function (group) {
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
			A2(
				$elm$core$List$concatMap,
				function ($) {
					return $.bullets;
				},
				group.details)));
};
var $author$project$Main$setHand = F4(
	function (red, player, cards, hand) {
		return _Utils_eq(player, red) ? _Utils_update(
			hand,
			{red: cards}) : _Utils_update(
			hand,
			{blue: cards});
	});
var $author$project$Main$applyTopAction = F3(
	function (red, hand, group) {
		var _v0 = group.action;
		switch (_v0.$) {
			case 'OpeningDraw':
				var player = _v0.a.player;
				var count = _v0.a.count;
				var known = $author$project$Main$bulletCardList(group);
				return $elm$core$List$isEmpty(known) ? A4($author$project$Main$addUnknowns, red, player, count, hand) : A4(
					$author$project$Main$setHand,
					red,
					player,
					A2($elm$core$List$map, $elm$core$Maybe$Just, known),
					hand);
			case 'MulliganTaken':
				var player = _v0.a.player;
				return A4(
					$author$project$Main$setHand,
					red,
					player,
					A2($elm$core$List$repeat, 7, $elm$core$Maybe$Nothing),
					hand);
			case 'MulliganBonus':
				return hand;
			case 'Drew':
				var player = _v0.a.player;
				var card = _v0.a.card;
				return A4($author$project$Main$addCard, red, player, card, hand);
			case 'DrewCount':
				var player = _v0.a.player;
				var count = _v0.a.count;
				return A4($author$project$Main$addUnknowns, red, player, count, hand);
			case 'DrewCard':
				var player = _v0.a.player;
				var card = _v0.a.card;
				var andPlayed = _v0.a.andPlayed;
				if (andPlayed.$ === 'Nothing') {
					return A4(
						$author$project$Main$addCard,
						red,
						player,
						$elm$core$Maybe$Just(card),
						hand);
				} else {
					return hand;
				}
			case 'CardAddedToHand':
				var card = _v0.a.card;
				var player = _v0.a.player;
				return A4($author$project$Main$addCard, red, player, card, hand);
			case 'MovedToHand':
				var player = _v0.a.player;
				var card = _v0.a.card;
				var count = _v0.a.count;
				if (card.$ === 'Just') {
					var c = card.a;
					return A4(
						$author$project$Main$addCard,
						red,
						player,
						$elm$core$Maybe$Just(c),
						hand);
				} else {
					return A4(
						$author$project$Main$addUnknowns,
						red,
						player,
						A2($elm$core$Maybe$withDefault, 1, count),
						hand);
				}
			case 'TookPrize':
				return hand;
			case 'PlayedPokemon':
				var player = _v0.a.player;
				var card = _v0.a.card;
				return A4($author$project$Main$removeById, red, player, card.id, hand);
			case 'PlayedStadium':
				var player = _v0.a.player;
				var card = _v0.a.card;
				return A4($author$project$Main$removeById, red, player, card.id, hand);
			case 'PlayedTrainer':
				var player = _v0.a.player;
				var card = _v0.a.card;
				return A4($author$project$Main$removeById, red, player, card.id, hand);
			case 'Attached':
				var player = _v0.a.player;
				var item = _v0.a.item;
				return A4($author$project$Main$removeById, red, player, item.id, hand);
			case 'Evolved':
				var player = _v0.a.player;
				var to = _v0.a.to;
				return A4($author$project$Main$removeById, red, player, to.id, hand);
			case 'Discarded':
				var player = _v0.a.player;
				var count = _v0.a.count;
				return A4($author$project$Main$removeN, red, player, count, hand);
			case 'DiscardedCard':
				var player = _v0.a.player;
				var card = _v0.a.card;
				return A4($author$project$Main$removeById, red, player, card.id, hand);
			case 'ShuffledInto':
				var player = _v0.a.player;
				var card = _v0.a.card;
				var count = _v0.a.count;
				if (card.$ === 'Just') {
					var c = card.a;
					return A4($author$project$Main$removeById, red, player, c.id, hand);
				} else {
					return A4(
						$author$project$Main$removeN,
						red,
						player,
						A2($elm$core$Maybe$withDefault, 1, count),
						hand);
				}
			case 'PutOnTop':
				var player = _v0.a.player;
				var card = _v0.a.card;
				return A4($author$project$Main$removeById, red, player, card.id, hand);
			case 'PutOnBottom':
				var player = _v0.a.player;
				var card = _v0.a.card;
				var count = _v0.a.count;
				if (card.$ === 'Just') {
					var c = card.a;
					return A4($author$project$Main$removeById, red, player, c.id, hand);
				} else {
					return A4(
						$author$project$Main$removeN,
						red,
						player,
						A2($elm$core$Maybe$withDefault, 1, count),
						hand);
				}
			default:
				return hand;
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
var $author$project$Main$applyGroupToHand = F3(
	function (red, hand, group) {
		var isPokemonAbility = $author$project$Main$isPokemonAbilityGroup(group);
		var isDiscardShuffle = $author$project$Main$isDiscardShuffleGroup(group);
		var hand1 = isPokemonAbility ? hand : A3($author$project$Main$applyTopAction, red, hand, group);
		var details = function () {
			var _v3 = group.action;
			if (_v3.$ === 'PlayedStadium') {
				return A2(
					$elm$core$List$filter,
					function (d) {
						var _v4 = d.action;
						if (_v4.$ === 'DiscardedCard') {
							return false;
						} else {
							return true;
						}
					},
					group.details);
			} else {
				return group.details;
			}
		}();
		var deckAttachPlayers = $author$project$Main$isDeckAttachAbilityGroup(group) ? A2(
			$elm$core$List$filterMap,
			function (d) {
				var _v1 = d.action;
				if (_v1.$ === 'Attached') {
					var player = _v1.a.player;
					return $elm$core$Maybe$Just(player);
				} else {
					return $elm$core$Maybe$Nothing;
				}
			},
			group.details) : A2(
			$elm$core$List$filterMap,
			function (d) {
				var _v2 = d.action;
				if (_v2.$ === 'ShuffledDeck') {
					var player = _v2.a.player;
					return $elm$core$Maybe$Just(player);
				} else {
					return $elm$core$Maybe$Nothing;
				}
			},
			group.details);
		return A3(
			$elm$core$List$foldl,
			F2(
				function (detail, h) {
					var _v0 = detail.action;
					switch (_v0.$) {
						case 'Attached':
							var player = _v0.a.player;
							return A2($elm$core$List$member, player, deckAttachPlayers) ? h : A3($author$project$Main$applyDetailAction, red, h, detail);
						case 'ShuffledInto':
							return (isPokemonAbility || isDiscardShuffle) ? h : A3($author$project$Main$applyDetailAction, red, h, detail);
						default:
							return A3($author$project$Main$applyDetailAction, red, h, detail);
					}
				}),
			hand1,
			details);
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
var $author$project$Main$applyActionToPiles = F4(
	function (red, isSetup, action, piles) {
		switch (action.$) {
			case 'OpeningDraw':
				var player = action.a.player;
				var count = action.a.count;
				return A4($author$project$Main$pilesDeckDelta, red, player, -count, piles);
			case 'MulliganBonus':
				return piles;
			case 'Drew':
				var player = action.a.player;
				return A4($author$project$Main$pilesDeckDelta, red, player, -1, piles);
			case 'DrewCount':
				var player = action.a.player;
				var count = action.a.count;
				return A4($author$project$Main$pilesDeckDelta, red, player, -count, piles);
			case 'DrewCard':
				var player = action.a.player;
				return A4($author$project$Main$pilesDeckDelta, red, player, -1, piles);
			case 'DrewAndPlayed':
				var player = action.a.player;
				var count = action.a.count;
				return A4($author$project$Main$pilesDeckDelta, red, player, -count, piles);
			case 'ShuffledInto':
				var player = action.a.player;
				var card = action.a.card;
				var count = action.a.count;
				return A4(
					$author$project$Main$pilesDeckDelta,
					red,
					player,
					function () {
						if (card.$ === 'Just') {
							return 1;
						} else {
							return A2($elm$core$Maybe$withDefault, 1, count);
						}
					}(),
					piles);
			case 'PutOnTop':
				var player = action.a.player;
				return A4($author$project$Main$pilesDeckDelta, red, player, 1, piles);
			case 'PutOnBottom':
				var player = action.a.player;
				var card = action.a.card;
				var count = action.a.count;
				return A4(
					$author$project$Main$pilesDeckDelta,
					red,
					player,
					function () {
						if (card.$ === 'Just') {
							return 1;
						} else {
							return A2($elm$core$Maybe$withDefault, 1, count);
						}
					}(),
					piles);
			case 'PlayedPokemon':
				var player = action.a.player;
				var position = action.a.position;
				return (isSetup && _Utils_eq(position, $author$project$Action$ActiveSpot)) ? A4(
					$author$project$Main$pilesPrizeDelta,
					red,
					player,
					6,
					A4($author$project$Main$pilesDeckDelta, red, player, -6, piles)) : piles;
			case 'PlayedTrainer':
				var player = action.a.player;
				return A4($author$project$Main$pilesDiscardDelta, red, player, 1, piles);
			case 'CardDiscardedFrom':
				var pokemon = action.a.pokemon;
				return A4($author$project$Main$pilesDiscardDelta, red, pokemon.player, 1, piles);
			case 'NCardsDiscardedFrom':
				var pokemon = action.a.pokemon;
				var count = action.a.count;
				return A4($author$project$Main$pilesDiscardDelta, red, pokemon.player, count, piles);
			case 'Discarded':
				var player = action.a.player;
				var count = action.a.count;
				return A4($author$project$Main$pilesDiscardDelta, red, player, count, piles);
			case 'DiscardedCard':
				var player = action.a.player;
				return A4($author$project$Main$pilesDiscardDelta, red, player, 1, piles);
			case 'TookPrize':
				var player = action.a.player;
				var count = action.a.count;
				return A4($author$project$Main$pilesPrizeDelta, red, player, -count, piles);
			case 'KnockedOut':
				var pokemon = action.a.pokemon;
				return A4($author$project$Main$pilesDiscardDelta, red, pokemon.player, 1, piles);
			case 'MovedToHand':
				var player = action.a.player;
				var count = action.a.count;
				return A4(
					$author$project$Main$pilesDiscardDelta,
					red,
					player,
					-A2($elm$core$Maybe$withDefault, 1, count),
					piles);
			case 'MovedToDiscard':
				var owner = action.a.owner;
				var count = action.a.count;
				return A4($author$project$Main$pilesDiscardDelta, red, owner, count, piles);
			default:
				return piles;
		}
	});
var $author$project$Main$applyGroupToPiles = F4(
	function (red, isSetup, piles, group) {
		var piles1 = $author$project$Main$isPokemonAbilityGroup(group) ? piles : A4($author$project$Main$applyActionToPiles, red, isSetup, group.action, piles);
		var deckAttachPlayers = $author$project$Main$isDeckAttachAbilityGroup(group) ? A2(
			$elm$core$List$filterMap,
			function (d) {
				var _v3 = d.action;
				if (_v3.$ === 'Attached') {
					var player = _v3.a.player;
					return $elm$core$Maybe$Just(player);
				} else {
					return $elm$core$Maybe$Nothing;
				}
			},
			group.details) : A2(
			$elm$core$List$filterMap,
			function (d) {
				var _v4 = d.action;
				if (_v4.$ === 'ShuffledDeck') {
					var player = _v4.a.player;
					return $elm$core$Maybe$Just(player);
				} else {
					return $elm$core$Maybe$Nothing;
				}
			},
			group.details);
		return A3(
			$elm$core$List$foldl,
			F2(
				function (detail, p) {
					var p1 = function () {
						var _v2 = detail.action;
						if (_v2.$ === 'Attached') {
							var player = _v2.a.player;
							return A2($elm$core$List$member, player, deckAttachPlayers) ? A4($author$project$Main$pilesDeckDelta, red, player, -1, p) : A4($author$project$Main$applyActionToPiles, red, isSetup, detail.action, p);
						} else {
							return A4($author$project$Main$applyActionToPiles, red, isSetup, detail.action, p);
						}
					}();
					var p2 = function () {
						if ($author$project$Main$isDiscardShuffleGroup(group)) {
							var _v0 = detail.action;
							if (_v0.$ === 'ShuffledInto') {
								var player = _v0.a.player;
								var card = _v0.a.card;
								var count = _v0.a.count;
								return A4(
									$author$project$Main$pilesDiscardDelta,
									red,
									player,
									-function () {
										if (card.$ === 'Just') {
											return 1;
										} else {
											return A2($elm$core$Maybe$withDefault, 1, count);
										}
									}(),
									p1);
							} else {
								return p1;
							}
						} else {
							return p1;
						}
					}();
					return A3(
						$elm$core$List$foldl,
						F2(
							function (bullet, bp) {
								return A4($author$project$Main$applyActionToPiles, red, isSetup, bullet.action, bp);
							}),
						p2,
						detail.bullets);
				}),
			piles1,
			group.details);
	});
var $author$project$Main$applyGroupToStadium = F2(
	function (stadium, group) {
		var applyAction = F2(
			function (action, st) {
				if (action.$ === 'PlayedStadium') {
					var player = action.a.player;
					var card = action.a.card;
					return $elm$core$Maybe$Just(
						{card: card, player: player});
				} else {
					return st;
				}
			});
		return A3(
			$elm$core$List$foldl,
			F2(
				function (detail, st) {
					return A3(
						$elm$core$List$foldl,
						F2(
							function (bullet, bs) {
								return A2(applyAction, bullet.action, bs);
							}),
						A2(applyAction, detail.action, st),
						detail.bullets);
				}),
			A2(applyAction, group.action, stadium),
			group.details);
	});
var $author$project$CardCountCheck$stepGroup = F4(
	function (red, isSetup, group, gs) {
		var newInstances = A2($author$project$Main$applyGroupToInstances, group, gs.instances);
		return {
			active: A3($author$project$Main$applyGroupToActive, red, gs.active, group),
			attachments: A4($author$project$Main$applyGroupToAttachments, gs.instances, newInstances, group, gs.attachments),
			bench: A4($author$project$Main$applyGroupToBench, red, gs.active, gs.bench, group),
			discard: A3($author$project$Main$applyGroupToDiscard, red, gs.discard, group),
			evolution: A4($author$project$CardCountCheck$applyGroupToEvolution, red, gs.instances, gs.evolution, group),
			hand: A3($author$project$Main$applyGroupToHand, red, gs.hand, group),
			instances: newInstances,
			piles: A4($author$project$Main$applyGroupToPiles, red, isSetup, gs.piles, group),
			stadium: A2($author$project$Main$applyGroupToStadium, gs.stadium, group)
		};
	});
var $author$project$CardCountCheck$checkGroups = F3(
	function (red, blue, groups) {
		return A3(
			$author$project$CardCountCheck$foldUntilError,
			F2(
				function (indexed, _v0) {
					var gs = _v0.a;
					var kos = _v0.b;
					var warns = _v0.c;
					var ambig = A3($author$project$CardCountCheck$detectAmbiguousKO, red, indexed, gs);
					var _v1 = A4($author$project$CardCountCheck$detectAndCorrectGroup, red, blue, indexed, gs);
					var correctedGroup = _v1.a;
					var newWarnings = _v1.b;
					var correctedIndexed = _Utils_update(
						indexed,
						{group: correctedGroup});
					var newGs = A4($author$project$CardCountCheck$stepGroup, red, correctedIndexed.isSetup, correctedIndexed.group, gs);
					var blueBD = A3($author$project$CardCountCheck$breakdownForBlue, red, blue, newGs);
					var discardMismatch = (!_Utils_eq(
						$elm$core$List$length(newGs.discard.red),
						newGs.piles.discardRed)) || (!_Utils_eq(
						$elm$core$List$length(newGs.discard.blue),
						newGs.piles.discardBlue));
					var discardWarning = discardMismatch ? _List_fromArray(
						[
							'  ⚠  discard cards vs count mismatch: red list=' + ($elm$core$String$fromInt(
							$elm$core$List$length(newGs.discard.red)) + (' count=' + ($elm$core$String$fromInt(newGs.piles.discardRed) + (', blue list=' + ($elm$core$String$fromInt(
							$elm$core$List$length(newGs.discard.blue)) + (' count=' + $elm$core$String$fromInt(newGs.piles.discardBlue)))))))
						]) : _List_Nil;
					var redBD = A2($author$project$CardCountCheck$breakdownForRed, red, newGs);
					var allWarns = _Utils_ap(
						warns,
						_Utils_ap(newWarnings, discardWarning));
					return ((redBD.total !== 60) || ((blueBD.total !== 60) || discardMismatch)) ? $elm$core$Result$Err(
						{
							blueBreakdown: blueBD,
							blueDuplicates: A2($author$project$CardCountCheck$duplicatesOnBoard, gs.bench.blue, gs.active.blue),
							blueHasUnknowns: A2(
								$elm$core$List$any,
								$elm$core$Basics$eq($elm$core$Maybe$Nothing),
								newGs.hand.red),
							groupIndex: indexed.groupIndex,
							groupRaw: indexed.group.raw,
							redBreakdown: redBD,
							redDuplicates: A2($author$project$CardCountCheck$duplicatesOnBoard, gs.bench.red, gs.active.red),
							sectionIndex: indexed.sectionIndex,
							warnings: allWarns
						}) : $elm$core$Result$Ok(
						_Utils_Tuple3(
							newGs,
							_Utils_ap(
								kos,
								A2(
									$elm$core$Maybe$withDefault,
									_List_Nil,
									A2($elm$core$Maybe$map, $elm$core$List$singleton, ambig))),
							allWarns));
				}),
			_Utils_Tuple3($author$project$CardCountCheck$initialState, _List_Nil, _List_Nil),
			groups);
	});
var $author$project$CardCountCheck$formatAmbiguousKOs = function (kos) {
	return $elm$core$List$isEmpty(kos) ? '' : A2(
		$elm$core$String$join,
		'\n',
		A2(
			$elm$core$List$map,
			function (ko) {
				return '  ⚠  Ambiguous KO: ' + (ko.player + ('\'s ' + (ko.cardName + (' (section ' + ($elm$core$String$fromInt(ko.sectionIndex) + (', group ' + ($elm$core$String$fromInt(ko.groupIndex) + ') — assumed active was knocked out (also on bench)')))))));
			},
			kos));
};
var $author$project$CardCountCheck$formatBlueUnknowns = function (flag) {
	return flag ? '  ⚠  blue hand contains unknown cards — draw attribution may be wrong' : '';
};
var $author$project$CardCountCheck$formatBreakdown = F2(
	function (label, bd) {
		var wrong = (bd.total !== 60) ? ('  ← WRONG (off by ' + ($elm$core$String$fromInt(bd.total - 60) + ')')) : '';
		var stadiumStr = '  stadium=' + $elm$core$String$fromInt(bd.stadium);
		var evoStr = '  evo-buried=' + $elm$core$String$fromInt(bd.evolutionBuried);
		return '  ' + (label + (':' + ('  deck=' + ($elm$core$String$fromInt(bd.deck) + ('  prizes=' + ($elm$core$String$fromInt(bd.prizes) + ('  hand=' + ($elm$core$String$fromInt(bd.hand) + ('  active=' + ($elm$core$String$fromInt(bd.active) + ('  bench=' + ($elm$core$String$fromInt(bd.bench) + ('  attach=' + ($elm$core$String$fromInt(bd.attachments) + ('  discard=' + ($elm$core$String$fromInt(bd.discard) + (stadiumStr + (evoStr + ('  = ' + ($elm$core$String$fromInt(bd.total) + wrong))))))))))))))))))));
	});
var $author$project$CardCountCheck$formatDuplicates = F4(
	function (red, blue, redDups, blueDups) {
		if ($elm$core$List$isEmpty(redDups) && $elm$core$List$isEmpty(blueDups)) {
			return '';
		} else {
			var formatOne = function (_v0) {
				var card = _v0.a;
				var n = _v0.b;
				return card.name + (' ×' + $elm$core$String$fromInt(n));
			};
			var formatSide = F2(
				function (label, dups) {
					return $elm$core$List$isEmpty(dups) ? _List_Nil : _List_fromArray(
						[
							'  ⚠  ' + (label + (': ' + A2(
							$elm$core$String$join,
							', ',
							A2($elm$core$List$map, formatOne, dups))))
						]);
				});
			return A2(
				$elm$core$String$join,
				'\n',
				_Utils_ap(
					_List_fromArray(
						['  ⚠  Duplicate card IDs in play — attachment placement may be inaccurate:']),
					_Utils_ap(
						A2(formatSide, 'red (' + (red + ')'), redDups),
						A2(formatSide, 'blue (' + (blue + ')'), blueDups))));
		}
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
var $elm$core$String$lines = _String_lines;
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
					$elm$core$String$lines(raw)))));
	return {
		players: $author$project$Replay$identifyPlayers(sections),
		sections: sections
	};
};
var $elm$url$Url$percentEncode = _Url_percentEncode;
var $author$project$CardCountCheck$checkFile = function (flags) {
	var replay = $author$project$Replay$parse(flags.content);
	var _v0 = replay.players;
	if (_v0.$ === 'Nothing') {
		return {ok: false, output: 'ERROR  ' + (flags.name + '\n  could not identify players\n')};
	} else {
		var players = _v0.a;
		var groups = A2($author$project$CardCountCheck$allGroupsIndexed, players, replay);
		var result = A3($author$project$CardCountCheck$checkGroups, players.red, players.blue, groups);
		if (result.$ === 'Ok') {
			var _v2 = result.a;
			var ambigKOs = _v2.b;
			var warns = _v2.c;
			var warnsStr = $elm$core$List$isEmpty(warns) ? '' : A2($elm$core$String$join, '\n', warns);
			var ambigStr = $author$project$CardCountCheck$formatAmbiguousKOs(ambigKOs);
			var extras = A2(
				$elm$core$String$join,
				'\n',
				A2(
					$elm$core$List$filter,
					A2($elm$core$Basics$composeL, $elm$core$Basics$not, $elm$core$String$isEmpty),
					_List_fromArray(
						[ambigStr, warnsStr])));
			return {
				ok: true,
				output: '✓  ' + (flags.name + ('  (' + ($elm$core$String$fromInt(
					$elm$core$List$length(groups)) + (' groups)' + ($elm$core$String$isEmpty(extras) ? '\n' : ('\n' + (extras + '\n')))))))
			};
		} else {
			var fail = result.a;
			var warnsStr = $elm$core$List$isEmpty(fail.warnings) ? '' : A2($elm$core$String$join, '\n', fail.warnings);
			var visualUrl = $elm$core$String$isEmpty(flags.replayUrl) ? '  (provide --url to get a visual link)' : ('  Visual: http://localhost:8000/?replay_url=' + ($elm$url$Url$percentEncode(flags.replayUrl) + ('&section=' + ($elm$core$String$fromInt(fail.sectionIndex) + ('&group=' + $elm$core$String$fromInt(fail.groupIndex))))));
			return {
				ok: false,
				output: A2(
					$elm$core$String$join,
					'\n',
					_List_fromArray(
						[
							'✗  ' + flags.name,
							'  Failed at section ' + ($elm$core$String$fromInt(fail.sectionIndex) + (', group ' + $elm$core$String$fromInt(fail.groupIndex))),
							'  Action: ' + fail.groupRaw,
							A2($author$project$CardCountCheck$formatBreakdown, 'red (' + (players.blue + ')'), fail.blueBreakdown),
							A2($author$project$CardCountCheck$formatBreakdown, 'blue (' + (players.red + ')'), fail.redBreakdown),
							A4($author$project$CardCountCheck$formatDuplicates, players.blue, players.red, fail.blueDuplicates, fail.redDuplicates),
							$author$project$CardCountCheck$formatBlueUnknowns(fail.blueHasUnknowns),
							warnsStr,
							visualUrl,
							''
						]))
			};
		}
	}
};
var $elm$json$Json$Encode$bool = _Json_wrap;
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
var $author$project$CardCountCheck$done = _Platform_outgoingPort(
	'done',
	function ($) {
		return $elm$json$Json$Encode$object(
			_List_fromArray(
				[
					_Utils_Tuple2(
					'ok',
					$elm$json$Json$Encode$bool($.ok)),
					_Utils_Tuple2(
					'output',
					$elm$json$Json$Encode$string($.output))
				]));
	});
var $elm$json$Json$Decode$field = _Json_decodeField;
var $elm$core$Platform$Cmd$batch = _Platform_batch;
var $elm$core$Platform$Cmd$none = $elm$core$Platform$Cmd$batch(_List_Nil);
var $elm$core$Platform$Sub$batch = _Platform_batch;
var $elm$core$Platform$Sub$none = $elm$core$Platform$Sub$batch(_List_Nil);
var $elm$json$Json$Decode$string = _Json_decodeString;
var $elm$json$Json$Decode$succeed = _Json_succeed;
var $elm$core$Platform$worker = _Platform_worker;
var $author$project$CardCountCheck$main = $elm$core$Platform$worker(
	{
		init: function (flags) {
			return _Utils_Tuple2(
				_Utils_Tuple0,
				$author$project$CardCountCheck$done(
					$author$project$CardCountCheck$checkFile(flags)));
		},
		subscriptions: function (_v0) {
			return $elm$core$Platform$Sub$none;
		},
		update: F2(
			function (_v1, model) {
				return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
			})
	});
_Platform_export({'CardCountCheck':{'init':$author$project$CardCountCheck$main(
	A2(
		$elm$json$Json$Decode$andThen,
		function (replayUrl) {
			return A2(
				$elm$json$Json$Decode$andThen,
				function (name) {
					return A2(
						$elm$json$Json$Decode$andThen,
						function (content) {
							return $elm$json$Json$Decode$succeed(
								{content: content, name: name, replayUrl: replayUrl});
						},
						A2($elm$json$Json$Decode$field, 'content', $elm$json$Json$Decode$string));
				},
				A2($elm$json$Json$Decode$field, 'name', $elm$json$Json$Decode$string));
		},
		A2($elm$json$Json$Decode$field, 'replayUrl', $elm$json$Json$Decode$string)))(0)}});}(this));