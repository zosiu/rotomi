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
var $author$project$CardKnowledge$ExtraDamageToBench = {$: 'ExtraDamageToBench'};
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
var $elm$core$List$member = F2(
	function (x, xs) {
		return A2(
			$elm$core$List$any,
			function (a) {
				return _Utils_eq(a, x);
			},
			xs);
	});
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
		appearsAs: $author$project$CardKnowledge$PlayedTrainer('Brilliant Blender'),
		name: 'Brilliant Blender',
		note: 'Search your deck for up to 5 cards and discard them. Then, shuffle your deck.',
		rule: $author$project$CardKnowledge$DiscardsFromDeck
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
		appearsAs: $author$project$CardKnowledge$UsedMove(
			{move: 'Dynamotor', pokemon: 'Eelektrik'}),
		name: 'Eelektrik',
		note: 'Once during your turn, you may attach a Basic Lightning Energy card from your discard pile to 1 of your Benched Pokémon.',
		rule: $author$project$CardKnowledge$AttachesFromDiscard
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
			{move: 'Solar Transfer', pokemon: 'Mega Venusaur ex'}),
		name: 'Mega Venusaur ex',
		note: 'As often as you like during your turn, you may use this Ability. Move a Basic Grass Energy from 1 of your Pokémon to another of your Pokémon.',
		rule: $author$project$CardKnowledge$AttachesFromBoard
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
var $elm$core$List$isEmpty = function (xs) {
	if (!xs.b) {
		return true;
	} else {
		return false;
	}
};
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
var $elm$core$List$head = function (list) {
	if (list.b) {
		var x = list.a;
		var xs = list.b;
		return $elm$core$Maybe$Just(x);
	} else {
		return $elm$core$Maybe$Nothing;
	}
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
var $elm$core$Basics$not = _Basics_not;
var $elm$core$Tuple$pair = F2(
	function (a, b) {
		return _Utils_Tuple2(a, b);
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
var $author$project$Action$BenchSpot = {$: 'BenchSpot'};
var $elm$core$String$contains = _String_contains;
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
var $elm$core$String$isEmpty = function (string) {
	return string === '';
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
var $elm$core$String$startsWith = _String_startsWith;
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
var $elm$core$Maybe$withDefault = F2(
	function (_default, maybe) {
		if (maybe.$ === 'Just') {
			var value = maybe.a;
			return value;
		} else {
			return _default;
		}
	});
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
var $elm$core$Maybe$andThen = F2(
	function (callback, maybeValue) {
		if (maybeValue.$ === 'Just') {
			var value = maybeValue.a;
			return callback(value);
		} else {
			return $elm$core$Maybe$Nothing;
		}
	});
var $elm$core$String$replace = F3(
	function (before, after, string) {
		return A2(
			$elm$core$String$join,
			after,
			A2($elm$core$String$split, before, string));
	});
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
var $elm$core$Basics$neq = _Utils_notEqual;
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
var $author$project$CardCountCheck$allGroupsIndexed = function (replay) {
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
					return A2(
						$elm$core$List$indexedMap,
						F2(
							function (gi, grp) {
								return {group: grp, groupIndex: gi, isSetup: isSetup, sectionIndex: si};
							}),
						groups);
				}),
			replay.sections));
};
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
var $author$project$Instances$benchIds = F2(
	function (state, player) {
		return A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2($elm$core$Dict$get, player, state.bench));
	});
var $elm$core$List$singleton = function (value) {
	return _List_fromArray(
		[value]);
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
var $elm$core$List$sum = function (numbers) {
	return A3($elm$core$List$foldl, $elm$core$Basics$add, 0, numbers);
};
var $author$project$CardCountCheck$attachmentCountForSide = F3(
	function (player, instances, state) {
		return $elm$core$List$sum(
			A2(
				$elm$core$List$map,
				function (iid) {
					return $elm$core$List$length(
						A2($author$project$Main$lookupAttachments, state, iid));
				},
				A2($author$project$Instances$instancesOf, instances, player)));
	});
var $author$project$CardCountCheck$breakdownForBlue = F3(
	function (red, blue, gs) {
		var stadiumVal = function () {
			var _v1 = gs.stadium;
			if (_v1.$ === 'Just') {
				var s = _v1.a;
				return (!_Utils_eq(s.player, red)) ? (1 + $elm$core$List$length(s.others)) : 0;
			} else {
				return 0;
			}
		}();
		var prizesVal = gs.piles.prizesBlue;
		var handVal = $elm$core$List$length(gs.hand.blue);
		var evolutionBuriedVal = gs.piles.buriedBlue;
		var discardVal = gs.piles.discardBlue;
		var deckVal = gs.piles.deckBlue;
		var benchVal = $elm$core$List$length(gs.bench.blue);
		var attachmentsVal = A3($author$project$CardCountCheck$attachmentCountForSide, blue, gs.instances, gs.attachments);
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
				return _Utils_eq(s.player, red) ? (1 + $elm$core$List$length(s.others)) : 0;
			} else {
				return 0;
			}
		}();
		var prizesVal = gs.piles.prizesRed;
		var handVal = $elm$core$List$length(gs.hand.red);
		var evolutionBuriedVal = gs.piles.buriedRed;
		var discardVal = gs.piles.discardRed;
		var deckVal = gs.piles.deckRed;
		var benchVal = $elm$core$List$length(gs.bench.red);
		var attachmentsVal = A3($author$project$CardCountCheck$attachmentCountForSide, red, gs.instances, gs.attachments);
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
var $elm$core$Basics$composeL = F3(
	function (g, f, x) {
		return g(
			f(x));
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
var $elm$core$Dict$RBEmpty_elm_builtin = {$: 'RBEmpty_elm_builtin'};
var $elm$core$Dict$empty = $elm$core$Dict$RBEmpty_elm_builtin;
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
var $elm$core$List$sortBy = _List_sortBy;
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
var $elm$core$Basics$identity = function (x) {
	return x;
};
var $elm$core$Set$Set_elm_builtin = function (a) {
	return {$: 'Set_elm_builtin', a: a};
};
var $elm$core$Set$empty = $elm$core$Set$Set_elm_builtin($elm$core$Dict$empty);
var $author$project$Main$emptyActive = {blue: $elm$core$Maybe$Nothing, red: $elm$core$Maybe$Nothing};
var $author$project$Main$emptyAttachments = _List_Nil;
var $author$project$Main$emptyBench = {blue: _List_Nil, red: _List_Nil};
var $author$project$Main$emptyDiscard = {blue: _List_Nil, red: _List_Nil};
var $author$project$Main$emptyHand = {blue: _List_Nil, red: _List_Nil};
var $author$project$Instances$emptyInstances = {active: $elm$core$Dict$empty, bench: $elm$core$Dict$empty, cards: $elm$core$Dict$empty, evolvedFrom: $elm$core$Dict$empty, lastMoved: $elm$core$Dict$empty, nextId: 0};
var $author$project$Main$emptyPiles = {buriedBlue: 0, buriedRed: 0, deckBlue: 60, deckRed: 60, discardBlue: 0, discardRed: 0, prizesBlue: 0, prizesRed: 0};
var $author$project$CardCountCheck$initialState = {active: $author$project$Main$emptyActive, attachments: $author$project$Main$emptyAttachments, bench: $author$project$Main$emptyBench, choicePoints: _List_Nil, damage: $elm$core$Dict$empty, deckTop: $elm$core$Dict$empty, discard: $author$project$Main$emptyDiscard, hand: $author$project$Main$emptyHand, instances: $author$project$Instances$emptyInstances, piles: $author$project$Main$emptyPiles, preEvo: $elm$core$Set$empty, problems: _List_Nil, stadium: $elm$core$Maybe$Nothing};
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
var $author$project$Main$activeStateOf = F2(
	function (players, instances) {
		return {
			blue: A2(
				$elm$core$Maybe$map,
				function ($) {
					return $.card;
				},
				A2($author$project$Instances$activeSlot, instances, players.blue)),
			red: A2(
				$elm$core$Maybe$map,
				function ($) {
					return $.card;
				},
				A2($author$project$Instances$activeSlot, instances, players.red))
		};
	});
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
var $author$project$Action$ZDiscard = {$: 'ZDiscard'};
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
var $author$project$Action$ZHand = {$: 'ZHand'};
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
var $author$project$Instances$preEvolutions = F2(
	function (state, iid) {
		return A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2($elm$core$Dict$get, iid, state.evolvedFrom));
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
var $author$project$Action$ZDeck = {$: 'ZDeck'};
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
var $author$project$Main$stadiumCards = function (st) {
	return A2($elm$core$List$cons, st.card, st.others);
};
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
var $author$project$Instances$benchSlots = F2(
	function (state, player) {
		return A2(
			$elm$core$List$filterMap,
			$author$project$Instances$slotOf(state),
			A2($author$project$Instances$benchIds, state, player));
	});
var $author$project$Main$benchStateOf = F2(
	function (players, instances) {
		return {
			blue: A2(
				$elm$core$List$map,
				function ($) {
					return $.card;
				},
				A2($author$project$Instances$benchSlots, instances, players.blue)),
			red: A2(
				$elm$core$List$map,
				function ($) {
					return $.card;
				},
				A2($author$project$Instances$benchSlots, instances, players.red))
		};
	});
var $elm$core$Basics$composeR = F3(
	function (f, g, x) {
		return g(
			f(x));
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
var $elm$core$List$concatMap = F2(
	function (f, list) {
		return $elm$core$List$concat(
			A2($elm$core$List$map, f, list));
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
var $elm$core$List$sort = function (xs) {
	return A2($elm$core$List$sortBy, $elm$core$Basics$identity, xs);
};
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
var $author$project$Instances$cardOf = F2(
	function (state, iid) {
		return A2($elm$core$Dict$get, iid, state.cards);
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
var $elm$core$List$map3 = _List_map3;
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
						function (_v14) {
							var earlier = _v14.b;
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
		var hittableCopies = F2(
			function (line, info) {
				var state = A2(
					$elm$core$Maybe$withDefault,
					ctx.instances,
					$elm$core$List$head(
						A2($elm$core$List$drop, line, lineStates)));
				var _v10 = $author$project$Enrich$countersWhereOf(group);
				switch (_v10.$) {
					case 'BenchOnly':
						return $elm$core$List$length(
							A3($author$project$Instances$benchOf, state, info.player, info.card.id));
					case 'ActiveOnly':
						return A2(
							$elm$core$Maybe$withDefault,
							0,
							A2(
								$elm$core$Maybe$map,
								function (_v11) {
									return 1;
								},
								A3($author$project$Instances$activeOf, state, info.player, info.card.id)));
					default:
						return A3($author$project$Enrich$copiesInPlay, ctx, info.player, info.card.id);
				}
			});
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
							ctx.groupChoices)) && ((A2(hittableCopies, line, info) >= 2) && (_Utils_cmp(
							hits,
							A2(hittableCopies, line, info)) > -1));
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
					return A2(
						$elm$core$Maybe$withDefault,
						false,
						A2(
							$elm$core$Maybe$map,
							function (c) {
								return _Utils_eq(c.id, cardId);
							},
							info.card)) || (_Utils_eq(info.card, $elm$core$Maybe$Nothing) && A2(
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
						d.bullets));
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
var $elm$core$Dict$isEmpty = function (dict) {
	if (dict.$ === 'RBEmpty_elm_builtin') {
		return true;
	} else {
		return false;
	}
};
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
var $author$project$CardCountCheck$stepGroup = F5(
	function (players, isSetup, groupChoices, rawGroup, gs) {
		var red = players.red;
		var group = A2(
			$author$project$Enrich$enrichGroup,
			A4(
				$author$project$Main$enrichContext,
				players,
				isSetup,
				groupChoices,
				{
					attachments: gs.attachments,
					damage: gs.damage,
					deckTop: gs.deckTop,
					discard: gs.discard,
					hand: gs.hand,
					instances: gs.instances,
					piles: gs.piles,
					preEvo: gs.preEvo,
					stadium: A2(
						$elm$core$Maybe$map,
						A2(
							$elm$core$Basics$composeR,
							function ($) {
								return $.card;
							},
							function ($) {
								return $.name;
							}),
						gs.stadium),
					stadiumCard: gs.stadium,
					totals: {blue: 60, red: 60}
				}),
			rawGroup);
		var newInstances = A2($author$project$Instances$applyGroupToInstances, group, gs.instances);
		return {
			active: A2($author$project$Main$activeStateOf, players, newInstances),
			attachments: A2($author$project$Main$applyGroupToAttachments, group, gs.attachments),
			bench: A2($author$project$Main$benchStateOf, players, newInstances),
			choicePoints: group.choicePoints,
			damage: A2($author$project$Main$applyGroupToDamage, group, gs.damage),
			deckTop: A2($author$project$Enrich$deckTopAfter, gs.deckTop, group),
			discard: A3($author$project$Main$applyGroupToDiscard, red, gs.discard, group),
			hand: A3($author$project$Main$applyGroupToHand, red, gs.hand, group),
			instances: newInstances,
			piles: A3($author$project$Main$applyGroupToPiles, red, gs.piles, group),
			preEvo: A3(
				$elm$core$List$foldl,
				$elm$core$Set$insert,
				gs.preEvo,
				$author$project$Enrich$preEvolutionsIn(group)),
			problems: group.problems,
			stadium: A2($author$project$Main$applyGroupToStadium, gs.stadium, group)
		};
	});
var $author$project$CardCountCheck$checkGroups = F4(
	function (red, blue, choices, groups) {
		return A3(
			$author$project$CardCountCheck$foldUntilError,
			F2(
				function (indexed, _v0) {
					var gs = _v0.a;
					var warns = _v0.b;
					var newGs = A5(
						$author$project$CardCountCheck$stepGroup,
						{blue: blue, red: red},
						indexed.isSetup,
						A3($author$project$Main$groupChoicesFor, choices, indexed.sectionIndex, indexed.groupIndex),
						indexed.group,
						gs);
					var redBD = A2($author$project$CardCountCheck$breakdownForRed, red, newGs);
					var targetWarnings = A2(
						$elm$core$List$map,
						function (p) {
							return '  ⚠  ' + (p.message + (' (section ' + ($elm$core$String$fromInt(indexed.sectionIndex) + (', group ' + ($elm$core$String$fromInt(indexed.groupIndex) + (', line ' + ($elm$core$String$fromInt(p.line) + ')')))))));
						},
						newGs.problems);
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
					var choiceWarnings = A2(
						$elm$core$List$map,
						function (cp) {
							return '  ℹ  guessed which ' + (cp.card.name + (' (section ' + ($elm$core$String$fromInt(indexed.sectionIndex) + (', group ' + ($elm$core$String$fromInt(indexed.groupIndex) + (', line ' + ($elm$core$String$fromInt(cp.line) + (', role ' + ($elm$core$String$fromInt(cp.role) + ('): ' + (A2(
								$elm$core$String$join,
								' / ',
								A2(
									$elm$core$List$map,
									function (c) {
										return c.slot + (' #' + $elm$core$String$fromInt(c.instance));
									},
									cp.candidates)) + (', assumed ' + A2(
								$elm$core$Maybe$withDefault,
								'?',
								A2(
									$elm$core$Maybe$map,
									function ($) {
										return $.slot;
									},
									$elm$core$List$head(
										A2(
											$elm$core$List$filter,
											function (c) {
												return _Utils_eq(c.instance, cp.guess);
											},
											cp.candidates))))))))))))))));
						},
						A2(
							$elm$core$List$filter,
							A2(
								$elm$core$Basics$composeL,
								$elm$core$Basics$not,
								function ($) {
									return $.decided;
								}),
							newGs.choicePoints));
					var blueBD = A3($author$project$CardCountCheck$breakdownForBlue, red, blue, newGs);
					var _v1 = A4(
						$author$project$CardCountCheck$detectAndCorrectGroup,
						red,
						blue,
						_Utils_update(
							indexed,
							{
								group: $author$project$Enrich$normalizePairedStadiums(indexed.group)
							}),
						gs);
					var newWarnings = _v1.b;
					var allWarns = _Utils_ap(
						warns,
						_Utils_ap(
							newWarnings,
							_Utils_ap(
								discardWarning,
								_Utils_ap(targetWarnings, choiceWarnings))));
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
						_Utils_Tuple2(newGs, allWarns));
				}),
			_Utils_Tuple2($author$project$CardCountCheck$initialState, _List_Nil),
			groups);
	});
var $elm$core$List$all = F2(
	function (isOkay, list) {
		return !A2(
			$elm$core$List$any,
			A2($elm$core$Basics$composeL, $elm$core$Basics$not, isOkay),
			list);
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
var $elm$url$Url$percentEncode = _Url_percentEncode;
var $author$project$CardCountCheck$checkFile = function (flags) {
	var replay = $author$project$Replay$parse(flags.content);
	var _v0 = replay.players;
	if (_v0.$ === 'Nothing') {
		return {ok: false, output: 'ERROR  ' + (flags.name + '\n  could not identify players\n')};
	} else {
		var players = _v0.a;
		var groups = $author$project$CardCountCheck$allGroupsIndexed(replay);
		var result = A4(
			$author$project$CardCountCheck$checkGroups,
			players.red,
			players.blue,
			$author$project$Main$decodeChoices(flags.choices),
			groups);
		if (result.$ === 'Ok') {
			var _v2 = result.a;
			var allWarns = _v2.b;
			var _v3 = A2(
				$elm$core$List$partition,
				$elm$core$String$startsWith('  ℹ  guessed'),
				allWarns);
			var guessLines = _v3.a;
			var otherWarns = _v3.b;
			var warns = _Utils_ap(
				otherWarns,
				$elm$core$List$isEmpty(guessLines) ? _List_Nil : _List_fromArray(
					[
						'  ℹ  ' + ($elm$core$String$fromInt(
						$elm$core$List$length(guessLines)) + ' same-name target(s) were guessed (decide them in the app, then save with scripts/save-choices.js)')
					]));
			var extras = A2($elm$core$String$join, '\n', warns);
			return {
				ok: true,
				output: '✓  ' + (flags.name + ('  (' + ($elm$core$String$fromInt(
					$elm$core$List$length(groups)) + (' groups)' + ($elm$core$String$isEmpty(extras) ? '\n' : ('\n' + (extras + '\n')))))))
			};
		} else {
			var fail = result.a;
			var visualUrl = $elm$core$String$isEmpty(flags.replayUrl) ? '  (provide --url to get a visual link)' : ('  Visual: http://localhost:8000/?replay_url=' + ($elm$url$Url$percentEncode(flags.replayUrl) + ('&section=' + ($elm$core$String$fromInt(fail.sectionIndex) + ('&group=' + $elm$core$String$fromInt(fail.groupIndex))))));
			var _v4 = A2(
				$elm$core$List$partition,
				$elm$core$String$startsWith('  ℹ  guessed'),
				fail.warnings);
			var failGuesses = _v4.a;
			var failOther = _v4.b;
			var shownWarnings = _Utils_ap(failOther, failGuesses);
			var warnsStr = $elm$core$List$isEmpty(shownWarnings) ? '' : A2($elm$core$String$join, '\n', shownWarnings);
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
							return A2(
								$elm$json$Json$Decode$andThen,
								function (choices) {
									return $elm$json$Json$Decode$succeed(
										{choices: choices, content: content, name: name, replayUrl: replayUrl});
								},
								A2($elm$json$Json$Decode$field, 'choices', $elm$json$Json$Decode$string));
						},
						A2($elm$json$Json$Decode$field, 'content', $elm$json$Json$Decode$string));
				},
				A2($elm$json$Json$Decode$field, 'name', $elm$json$Json$Decode$string));
		},
		A2($elm$json$Json$Decode$field, 'replayUrl', $elm$json$Json$Decode$string)))(0)}});}(this));