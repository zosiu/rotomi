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

var _Debug_log = F2(function(tag, value)
{
	return value;
});

var _Debug_log_UNUSED = F2(function(tag, value)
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

function _Debug_toString(value)
{
	return '<internals>';
}

function _Debug_toString_UNUSED(value)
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


function _Debug_crash(identifier)
{
	throw new Error('https://github.com/elm/core/blob/1.0.0/hints/' + identifier + '.md');
}


function _Debug_crash_UNUSED(identifier, fact1, fact2, fact3, fact4)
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
	if (region.db.dU === region.e2.dU)
	{
		return 'on line ' + region.db.dU;
	}
	return 'on lines ' + region.db.dU + ' through ' + region.e2.dU;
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

	/**_UNUSED/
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

	/**/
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

	/**_UNUSED/
	if (x instanceof String)
	{
		var a = x.valueOf();
		var b = y.valueOf();
		return a === b ? 0 : a < b ? -1 : 1;
	}
	//*/

	/**/
	if (typeof x.$ === 'undefined')
	//*/
	/**_UNUSED/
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

var _Utils_Tuple0 = 0;
var _Utils_Tuple0_UNUSED = { $: '#0' };

function _Utils_Tuple2(a, b) { return { a: a, b: b }; }
function _Utils_Tuple2_UNUSED(a, b) { return { $: '#2', a: a, b: b }; }

function _Utils_Tuple3(a, b, c) { return { a: a, b: b, c: c }; }
function _Utils_Tuple3_UNUSED(a, b, c) { return { $: '#3', a: a, b: b, c: c }; }

function _Utils_chr(c) { return c; }
function _Utils_chr_UNUSED(c) { return new String(c); }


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



var _List_Nil = { $: 0 };
var _List_Nil_UNUSED = { $: '[]' };

function _List_Cons(hd, tl) { return { $: 1, a: hd, b: tl }; }
function _List_Cons_UNUSED(hd, tl) { return { $: '::', a: hd, b: tl }; }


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



/**_UNUSED/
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

function _Json_wrap_UNUSED(value) { return { $: 0, a: value }; }
function _Json_unwrap_UNUSED(value) { return value.a; }

function _Json_wrap(value) { return value; }
function _Json_unwrap(value) { return value; }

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
		impl.g$,
		impl.hD,
		impl.hw,
		function() { return function() {} }
	);
});



// INITIALIZE A PROGRAM


function _Platform_initialize(flagDecoder, args, init, update, subscriptions, stepperBuilder)
{
	var result = A2(_Json_run, flagDecoder, _Json_wrap(args ? args['flags'] : undefined));
	$elm$core$Result$isOk(result) || _Debug_crash(2 /**_UNUSED/, _Json_errorToString(result.a) /**/);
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


function _Platform_export(exports)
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


function _Platform_export_UNUSED(exports)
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




// HELPERS


var _VirtualDom_divertHrefToApp;

var _VirtualDom_doc = typeof document !== 'undefined' ? document : {};


function _VirtualDom_appendChild(parent, child)
{
	parent.appendChild(child);
}

var _VirtualDom_init = F4(function(virtualNode, flagDecoder, debugMetadata, args)
{
	// NOTE: this function needs _Platform_export available to work

	/**/
	var node = args['node'];
	//*/
	/**_UNUSED/
	var node = args && args['node'] ? args['node'] : _Debug_crash(0);
	//*/

	node.parentNode.replaceChild(
		_VirtualDom_render(virtualNode, function() {}),
		node
	);

	return {};
});



// TEXT


function _VirtualDom_text(string)
{
	return {
		$: 0,
		a: string
	};
}



// NODE


var _VirtualDom_nodeNS = F2(function(namespace, tag)
{
	return F2(function(factList, kidList)
	{
		for (var kids = [], descendantsCount = 0; kidList.b; kidList = kidList.b) // WHILE_CONS
		{
			var kid = kidList.a;
			descendantsCount += (kid.b || 0);
			kids.push(kid);
		}
		descendantsCount += kids.length;

		return {
			$: 1,
			c: tag,
			d: _VirtualDom_organizeFacts(factList),
			e: kids,
			f: namespace,
			b: descendantsCount
		};
	});
});


var _VirtualDom_node = _VirtualDom_nodeNS(undefined);



// KEYED NODE


var _VirtualDom_keyedNodeNS = F2(function(namespace, tag)
{
	return F2(function(factList, kidList)
	{
		for (var kids = [], descendantsCount = 0; kidList.b; kidList = kidList.b) // WHILE_CONS
		{
			var kid = kidList.a;
			descendantsCount += (kid.b.b || 0);
			kids.push(kid);
		}
		descendantsCount += kids.length;

		return {
			$: 2,
			c: tag,
			d: _VirtualDom_organizeFacts(factList),
			e: kids,
			f: namespace,
			b: descendantsCount
		};
	});
});


var _VirtualDom_keyedNode = _VirtualDom_keyedNodeNS(undefined);



// CUSTOM


function _VirtualDom_custom(factList, model, render, diff)
{
	return {
		$: 3,
		d: _VirtualDom_organizeFacts(factList),
		g: model,
		h: render,
		i: diff
	};
}



// MAP


var _VirtualDom_map = F2(function(tagger, node)
{
	return {
		$: 4,
		j: tagger,
		k: node,
		b: 1 + (node.b || 0)
	};
});



// LAZY


function _VirtualDom_thunk(refs, thunk)
{
	return {
		$: 5,
		l: refs,
		m: thunk,
		k: undefined
	};
}

var _VirtualDom_lazy = F2(function(func, a)
{
	return _VirtualDom_thunk([func, a], function() {
		return func(a);
	});
});

var _VirtualDom_lazy2 = F3(function(func, a, b)
{
	return _VirtualDom_thunk([func, a, b], function() {
		return A2(func, a, b);
	});
});

var _VirtualDom_lazy3 = F4(function(func, a, b, c)
{
	return _VirtualDom_thunk([func, a, b, c], function() {
		return A3(func, a, b, c);
	});
});

var _VirtualDom_lazy4 = F5(function(func, a, b, c, d)
{
	return _VirtualDom_thunk([func, a, b, c, d], function() {
		return A4(func, a, b, c, d);
	});
});

var _VirtualDom_lazy5 = F6(function(func, a, b, c, d, e)
{
	return _VirtualDom_thunk([func, a, b, c, d, e], function() {
		return A5(func, a, b, c, d, e);
	});
});

var _VirtualDom_lazy6 = F7(function(func, a, b, c, d, e, f)
{
	return _VirtualDom_thunk([func, a, b, c, d, e, f], function() {
		return A6(func, a, b, c, d, e, f);
	});
});

var _VirtualDom_lazy7 = F8(function(func, a, b, c, d, e, f, g)
{
	return _VirtualDom_thunk([func, a, b, c, d, e, f, g], function() {
		return A7(func, a, b, c, d, e, f, g);
	});
});

var _VirtualDom_lazy8 = F9(function(func, a, b, c, d, e, f, g, h)
{
	return _VirtualDom_thunk([func, a, b, c, d, e, f, g, h], function() {
		return A8(func, a, b, c, d, e, f, g, h);
	});
});



// FACTS


var _VirtualDom_on = F2(function(key, handler)
{
	return {
		$: 'a0',
		n: key,
		o: handler
	};
});
var _VirtualDom_style = F2(function(key, value)
{
	return {
		$: 'a1',
		n: key,
		o: value
	};
});
var _VirtualDom_property = F2(function(key, value)
{
	return {
		$: 'a2',
		n: key,
		o: value
	};
});
var _VirtualDom_attribute = F2(function(key, value)
{
	return {
		$: 'a3',
		n: key,
		o: value
	};
});
var _VirtualDom_attributeNS = F3(function(namespace, key, value)
{
	return {
		$: 'a4',
		n: key,
		o: { f: namespace, o: value }
	};
});



// XSS ATTACK VECTOR CHECKS
//
// For some reason, tabs can appear in href protocols and it still works.
// So '\tjava\tSCRIPT:alert("!!!")' and 'javascript:alert("!!!")' are the same
// in practice. That is why _VirtualDom_RE_js and _VirtualDom_RE_js_html look
// so freaky.
//
// Pulling the regular expressions out to the top level gives a slight speed
// boost in small benchmarks (4-10%) but hoisting values to reduce allocation
// can be unpredictable in large programs where JIT may have a harder time with
// functions are not fully self-contained. The benefit is more that the js and
// js_html ones are so weird that I prefer to see them near each other.


var _VirtualDom_RE_script = /^script$/i;
var _VirtualDom_RE_on_formAction = /^(on|formAction$)/i;
var _VirtualDom_RE_js = /^\s*j\s*a\s*v\s*a\s*s\s*c\s*r\s*i\s*p\s*t\s*:/i;
var _VirtualDom_RE_js_html = /^\s*(j\s*a\s*v\s*a\s*s\s*c\s*r\s*i\s*p\s*t\s*:|d\s*a\s*t\s*a\s*:\s*t\s*e\s*x\s*t\s*\/\s*h\s*t\s*m\s*l\s*(,|;))/i;


function _VirtualDom_noScript(tag)
{
	return _VirtualDom_RE_script.test(tag) ? 'p' : tag;
}

function _VirtualDom_noOnOrFormAction(key)
{
	return _VirtualDom_RE_on_formAction.test(key) ? 'data-' + key : key;
}

function _VirtualDom_noInnerHtmlOrFormAction(key)
{
	return key == 'innerHTML' || key == 'outerHTML' || key == 'formAction' ? 'data-' + key : key;
}

function _VirtualDom_noJavaScriptUri(value)
{
	return _VirtualDom_RE_js.test(value)
		? /**/''//*//**_UNUSED/'javascript:alert("This is an XSS vector. Please use ports or web components instead.")'//*/
		: value;
}

function _VirtualDom_noJavaScriptOrHtmlUri(value)
{
	return _VirtualDom_RE_js_html.test(value)
		? /**/''//*//**_UNUSED/'javascript:alert("This is an XSS vector. Please use ports or web components instead.")'//*/
		: value;
}

function _VirtualDom_noJavaScriptOrHtmlJson(value)
{
	return (
		(typeof _Json_unwrap(value) === 'string' && _VirtualDom_RE_js_html.test(_Json_unwrap(value)))
		||
		(Array.isArray(_Json_unwrap(value)) && _VirtualDom_RE_js_html.test(String(_Json_unwrap(value))))
	)
		? _Json_wrap(
			/**/''//*//**_UNUSED/'javascript:alert("This is an XSS vector. Please use ports or web components instead.")'//*/
		) : value;
}



// MAP FACTS


var _VirtualDom_mapAttribute = F2(function(func, attr)
{
	return (attr.$ === 'a0')
		? A2(_VirtualDom_on, attr.n, _VirtualDom_mapHandler(func, attr.o))
		: attr;
});

function _VirtualDom_mapHandler(func, handler)
{
	var tag = $elm$virtual_dom$VirtualDom$toHandlerInt(handler);

	// 0 = Normal
	// 1 = MayStopPropagation
	// 2 = MayPreventDefault
	// 3 = Custom

	return {
		$: handler.$,
		a:
			!tag
				? A2($elm$json$Json$Decode$map, func, handler.a)
				:
			A3($elm$json$Json$Decode$map2,
				tag < 3
					? _VirtualDom_mapEventTuple
					: _VirtualDom_mapEventRecord,
				$elm$json$Json$Decode$succeed(func),
				handler.a
			)
	};
}

var _VirtualDom_mapEventTuple = F2(function(func, tuple)
{
	return _Utils_Tuple2(func(tuple.a), tuple.b);
});

var _VirtualDom_mapEventRecord = F2(function(func, record)
{
	return {
		g5: func(record.g5),
		eo: record.eo,
		ec: record.ec
	}
});



// ORGANIZE FACTS


function _VirtualDom_organizeFacts(factList)
{
	for (var facts = {}; factList.b; factList = factList.b) // WHILE_CONS
	{
		var entry = factList.a;

		var tag = entry.$;
		var key = entry.n;
		var value = entry.o;

		if (tag === 'a2')
		{
			(key === 'className')
				? _VirtualDom_addClass(facts, key, _Json_unwrap(value))
				: facts[key] = _Json_unwrap(value);

			continue;
		}

		var subFacts = facts[tag] || (facts[tag] = {});
		(tag === 'a3' && key === 'class')
			? _VirtualDom_addClass(subFacts, key, value)
			: subFacts[key] = value;
	}

	return facts;
}

function _VirtualDom_addClass(object, key, newClass)
{
	var classes = object[key];
	object[key] = classes ? classes + ' ' + newClass : newClass;
}



// RENDER


function _VirtualDom_render(vNode, eventNode)
{
	var tag = vNode.$;

	if (tag === 5)
	{
		return _VirtualDom_render(vNode.k || (vNode.k = vNode.m()), eventNode);
	}

	if (tag === 0)
	{
		return _VirtualDom_doc.createTextNode(vNode.a);
	}

	if (tag === 4)
	{
		var subNode = vNode.k;
		var tagger = vNode.j;

		while (subNode.$ === 4)
		{
			typeof tagger !== 'object'
				? tagger = [tagger, subNode.j]
				: tagger.push(subNode.j);

			subNode = subNode.k;
		}

		var subEventRoot = { j: tagger, p: eventNode };
		var domNode = _VirtualDom_render(subNode, subEventRoot);
		domNode.elm_event_node_ref = subEventRoot;
		return domNode;
	}

	if (tag === 3)
	{
		var domNode = vNode.h(vNode.g);
		_VirtualDom_applyFacts(domNode, eventNode, vNode.d);
		return domNode;
	}

	// at this point `tag` must be 1 or 2

	var domNode = vNode.f
		? _VirtualDom_doc.createElementNS(vNode.f, vNode.c)
		: _VirtualDom_doc.createElement(vNode.c);

	if (_VirtualDom_divertHrefToApp && vNode.c == 'a')
	{
		domNode.addEventListener('click', _VirtualDom_divertHrefToApp(domNode));
	}

	_VirtualDom_applyFacts(domNode, eventNode, vNode.d);

	for (var kids = vNode.e, i = 0; i < kids.length; i++)
	{
		_VirtualDom_appendChild(domNode, _VirtualDom_render(tag === 1 ? kids[i] : kids[i].b, eventNode));
	}

	return domNode;
}



// APPLY FACTS


function _VirtualDom_applyFacts(domNode, eventNode, facts)
{
	for (var key in facts)
	{
		var value = facts[key];

		key === 'a1'
			? _VirtualDom_applyStyles(domNode, value)
			:
		key === 'a0'
			? _VirtualDom_applyEvents(domNode, eventNode, value)
			:
		key === 'a3'
			? _VirtualDom_applyAttrs(domNode, value)
			:
		key === 'a4'
			? _VirtualDom_applyAttrsNS(domNode, value)
			:
		((key !== 'value' && key !== 'checked') || domNode[key] !== value) && (domNode[key] = value);
	}
}



// APPLY STYLES


function _VirtualDom_applyStyles(domNode, styles)
{
	var domNodeStyle = domNode.style;

	for (var key in styles)
	{
		domNodeStyle[key] = styles[key];
	}
}



// APPLY ATTRS


function _VirtualDom_applyAttrs(domNode, attrs)
{
	for (var key in attrs)
	{
		var value = attrs[key];
		typeof value !== 'undefined'
			? domNode.setAttribute(key, value)
			: domNode.removeAttribute(key);
	}
}



// APPLY NAMESPACED ATTRS


function _VirtualDom_applyAttrsNS(domNode, nsAttrs)
{
	for (var key in nsAttrs)
	{
		var pair = nsAttrs[key];
		var namespace = pair.f;
		var value = pair.o;

		typeof value !== 'undefined'
			? domNode.setAttributeNS(namespace, key, value)
			: domNode.removeAttributeNS(namespace, key);
	}
}



// APPLY EVENTS


function _VirtualDom_applyEvents(domNode, eventNode, events)
{
	var allCallbacks = domNode.elmFs || (domNode.elmFs = {});

	for (var key in events)
	{
		var newHandler = events[key];
		var oldCallback = allCallbacks[key];

		if (!newHandler)
		{
			domNode.removeEventListener(key, oldCallback);
			allCallbacks[key] = undefined;
			continue;
		}

		if (oldCallback)
		{
			var oldHandler = oldCallback.q;
			if (oldHandler.$ === newHandler.$)
			{
				oldCallback.q = newHandler;
				continue;
			}
			domNode.removeEventListener(key, oldCallback);
		}

		oldCallback = _VirtualDom_makeCallback(eventNode, newHandler);
		domNode.addEventListener(key, oldCallback,
			_VirtualDom_passiveSupported
			&& { passive: $elm$virtual_dom$VirtualDom$toHandlerInt(newHandler) < 2 }
		);
		allCallbacks[key] = oldCallback;
	}
}



// PASSIVE EVENTS


var _VirtualDom_passiveSupported;

try
{
	window.addEventListener('t', null, Object.defineProperty({}, 'passive', {
		get: function() { _VirtualDom_passiveSupported = true; }
	}));
}
catch(e) {}



// EVENT HANDLERS


function _VirtualDom_makeCallback(eventNode, initialHandler)
{
	function callback(event)
	{
		var handler = callback.q;
		var result = _Json_runHelp(handler.a, event);

		if (!$elm$core$Result$isOk(result))
		{
			return;
		}

		var tag = $elm$virtual_dom$VirtualDom$toHandlerInt(handler);

		// 0 = Normal
		// 1 = MayStopPropagation
		// 2 = MayPreventDefault
		// 3 = Custom

		var value = result.a;
		var message = !tag ? value : tag < 3 ? value.a : value.g5;
		var stopPropagation = tag == 1 ? value.b : tag == 3 && value.eo;
		var currentEventNode = (
			stopPropagation && event.stopPropagation(),
			(tag == 2 ? value.b : tag == 3 && value.ec) && event.preventDefault(),
			eventNode
		);
		var tagger;
		var i;
		while (tagger = currentEventNode.j)
		{
			if (typeof tagger == 'function')
			{
				message = tagger(message);
			}
			else
			{
				for (var i = tagger.length; i--; )
				{
					message = tagger[i](message);
				}
			}
			currentEventNode = currentEventNode.p;
		}
		currentEventNode(message, stopPropagation); // stopPropagation implies isSync
	}

	callback.q = initialHandler;

	return callback;
}

function _VirtualDom_equalEvents(x, y)
{
	return x.$ == y.$ && _Json_equality(x.a, y.a);
}



// DIFF


// TODO: Should we do patches like in iOS?
//
// type Patch
//   = At Int Patch
//   | Batch (List Patch)
//   | Change ...
//
// How could it not be better?
//
function _VirtualDom_diff(x, y)
{
	var patches = [];
	_VirtualDom_diffHelp(x, y, patches, 0);
	return patches;
}


function _VirtualDom_pushPatch(patches, type, index, data)
{
	var patch = {
		$: type,
		r: index,
		s: data,
		t: undefined,
		u: undefined
	};
	patches.push(patch);
	return patch;
}


function _VirtualDom_diffHelp(x, y, patches, index)
{
	if (x === y)
	{
		return;
	}

	var xType = x.$;
	var yType = y.$;

	// Bail if you run into different types of nodes. Implies that the
	// structure has changed significantly and it's not worth a diff.
	if (xType !== yType)
	{
		if (xType === 1 && yType === 2)
		{
			y = _VirtualDom_dekey(y);
			yType = 1;
		}
		else
		{
			_VirtualDom_pushPatch(patches, 0, index, y);
			return;
		}
	}

	// Now we know that both nodes are the same $.
	switch (yType)
	{
		case 5:
			var xRefs = x.l;
			var yRefs = y.l;
			var i = xRefs.length;
			var same = i === yRefs.length;
			while (same && i--)
			{
				same = xRefs[i] === yRefs[i];
			}
			if (same)
			{
				y.k = x.k;
				return;
			}
			y.k = y.m();
			var subPatches = [];
			_VirtualDom_diffHelp(x.k, y.k, subPatches, 0);
			subPatches.length > 0 && _VirtualDom_pushPatch(patches, 1, index, subPatches);
			return;

		case 4:
			// gather nested taggers
			var xTaggers = x.j;
			var yTaggers = y.j;
			var nesting = false;

			var xSubNode = x.k;
			while (xSubNode.$ === 4)
			{
				nesting = true;

				typeof xTaggers !== 'object'
					? xTaggers = [xTaggers, xSubNode.j]
					: xTaggers.push(xSubNode.j);

				xSubNode = xSubNode.k;
			}

			var ySubNode = y.k;
			while (ySubNode.$ === 4)
			{
				nesting = true;

				typeof yTaggers !== 'object'
					? yTaggers = [yTaggers, ySubNode.j]
					: yTaggers.push(ySubNode.j);

				ySubNode = ySubNode.k;
			}

			// Just bail if different numbers of taggers. This implies the
			// structure of the virtual DOM has changed.
			if (nesting && xTaggers.length !== yTaggers.length)
			{
				_VirtualDom_pushPatch(patches, 0, index, y);
				return;
			}

			// check if taggers are "the same"
			if (nesting ? !_VirtualDom_pairwiseRefEqual(xTaggers, yTaggers) : xTaggers !== yTaggers)
			{
				_VirtualDom_pushPatch(patches, 2, index, yTaggers);
			}

			// diff everything below the taggers
			_VirtualDom_diffHelp(xSubNode, ySubNode, patches, index + 1);
			return;

		case 0:
			if (x.a !== y.a)
			{
				_VirtualDom_pushPatch(patches, 3, index, y.a);
			}
			return;

		case 1:
			_VirtualDom_diffNodes(x, y, patches, index, _VirtualDom_diffKids);
			return;

		case 2:
			_VirtualDom_diffNodes(x, y, patches, index, _VirtualDom_diffKeyedKids);
			return;

		case 3:
			if (x.h !== y.h)
			{
				_VirtualDom_pushPatch(patches, 0, index, y);
				return;
			}

			var factsDiff = _VirtualDom_diffFacts(x.d, y.d);
			factsDiff && _VirtualDom_pushPatch(patches, 4, index, factsDiff);

			var patch = y.i(x.g, y.g);
			patch && _VirtualDom_pushPatch(patches, 5, index, patch);

			return;
	}
}

// assumes the incoming arrays are the same length
function _VirtualDom_pairwiseRefEqual(as, bs)
{
	for (var i = 0; i < as.length; i++)
	{
		if (as[i] !== bs[i])
		{
			return false;
		}
	}

	return true;
}

function _VirtualDom_diffNodes(x, y, patches, index, diffKids)
{
	// Bail if obvious indicators have changed. Implies more serious
	// structural changes such that it's not worth it to diff.
	if (x.c !== y.c || x.f !== y.f)
	{
		_VirtualDom_pushPatch(patches, 0, index, y);
		return;
	}

	var factsDiff = _VirtualDom_diffFacts(x.d, y.d);
	factsDiff && _VirtualDom_pushPatch(patches, 4, index, factsDiff);

	diffKids(x, y, patches, index);
}



// DIFF FACTS


// TODO Instead of creating a new diff object, it's possible to just test if
// there *is* a diff. During the actual patch, do the diff again and make the
// modifications directly. This way, there's no new allocations. Worth it?
function _VirtualDom_diffFacts(x, y, category)
{
	var diff;

	// look for changes and removals
	for (var xKey in x)
	{
		if (xKey === 'a1' || xKey === 'a0' || xKey === 'a3' || xKey === 'a4')
		{
			var subDiff = _VirtualDom_diffFacts(x[xKey], y[xKey] || {}, xKey);
			if (subDiff)
			{
				diff = diff || {};
				diff[xKey] = subDiff;
			}
			continue;
		}

		// remove if not in the new facts
		if (!(xKey in y))
		{
			diff = diff || {};
			diff[xKey] =
				!category
					? (typeof x[xKey] === 'string' ? '' : null)
					:
				(category === 'a1')
					? ''
					:
				(category === 'a0' || category === 'a3')
					? undefined
					:
				{ f: x[xKey].f, o: undefined };

			continue;
		}

		var xValue = x[xKey];
		var yValue = y[xKey];

		// reference equal, so don't worry about it
		if (xValue === yValue && xKey !== 'value' && xKey !== 'checked'
			|| category === 'a0' && _VirtualDom_equalEvents(xValue, yValue))
		{
			continue;
		}

		diff = diff || {};
		diff[xKey] = yValue;
	}

	// add new stuff
	for (var yKey in y)
	{
		if (!(yKey in x))
		{
			diff = diff || {};
			diff[yKey] = y[yKey];
		}
	}

	return diff;
}



// DIFF KIDS


function _VirtualDom_diffKids(xParent, yParent, patches, index)
{
	var xKids = xParent.e;
	var yKids = yParent.e;

	var xLen = xKids.length;
	var yLen = yKids.length;

	// FIGURE OUT IF THERE ARE INSERTS OR REMOVALS

	if (xLen > yLen)
	{
		_VirtualDom_pushPatch(patches, 6, index, {
			v: yLen,
			i: xLen - yLen
		});
	}
	else if (xLen < yLen)
	{
		_VirtualDom_pushPatch(patches, 7, index, {
			v: xLen,
			e: yKids
		});
	}

	// PAIRWISE DIFF EVERYTHING ELSE

	for (var minLen = xLen < yLen ? xLen : yLen, i = 0; i < minLen; i++)
	{
		var xKid = xKids[i];
		_VirtualDom_diffHelp(xKid, yKids[i], patches, ++index);
		index += xKid.b || 0;
	}
}



// KEYED DIFF


function _VirtualDom_diffKeyedKids(xParent, yParent, patches, rootIndex)
{
	var localPatches = [];

	var changes = {}; // Dict String Entry
	var inserts = []; // Array { index : Int, entry : Entry }
	// type Entry = { tag : String, vnode : VNode, index : Int, data : _ }

	var xKids = xParent.e;
	var yKids = yParent.e;
	var xLen = xKids.length;
	var yLen = yKids.length;
	var xIndex = 0;
	var yIndex = 0;

	var index = rootIndex;

	while (xIndex < xLen && yIndex < yLen)
	{
		var x = xKids[xIndex];
		var y = yKids[yIndex];

		var xKey = x.a;
		var yKey = y.a;
		var xNode = x.b;
		var yNode = y.b;

		var newMatch = undefined;
		var oldMatch = undefined;

		// check if keys match

		if (xKey === yKey)
		{
			index++;
			_VirtualDom_diffHelp(xNode, yNode, localPatches, index);
			index += xNode.b || 0;

			xIndex++;
			yIndex++;
			continue;
		}

		// look ahead 1 to detect insertions and removals.

		var xNext = xKids[xIndex + 1];
		var yNext = yKids[yIndex + 1];

		if (xNext)
		{
			var xNextKey = xNext.a;
			var xNextNode = xNext.b;
			oldMatch = yKey === xNextKey;
		}

		if (yNext)
		{
			var yNextKey = yNext.a;
			var yNextNode = yNext.b;
			newMatch = xKey === yNextKey;
		}


		// swap x and y
		if (newMatch && oldMatch)
		{
			index++;
			_VirtualDom_diffHelp(xNode, yNextNode, localPatches, index);
			_VirtualDom_insertNode(changes, localPatches, xKey, yNode, yIndex, inserts);
			index += xNode.b || 0;

			index++;
			_VirtualDom_removeNode(changes, localPatches, xKey, xNextNode, index);
			index += xNextNode.b || 0;

			xIndex += 2;
			yIndex += 2;
			continue;
		}

		// insert y
		if (newMatch)
		{
			index++;
			_VirtualDom_insertNode(changes, localPatches, yKey, yNode, yIndex, inserts);
			_VirtualDom_diffHelp(xNode, yNextNode, localPatches, index);
			index += xNode.b || 0;

			xIndex += 1;
			yIndex += 2;
			continue;
		}

		// remove x
		if (oldMatch)
		{
			index++;
			_VirtualDom_removeNode(changes, localPatches, xKey, xNode, index);
			index += xNode.b || 0;

			index++;
			_VirtualDom_diffHelp(xNextNode, yNode, localPatches, index);
			index += xNextNode.b || 0;

			xIndex += 2;
			yIndex += 1;
			continue;
		}

		// remove x, insert y
		if (xNext && xNextKey === yNextKey)
		{
			index++;
			_VirtualDom_removeNode(changes, localPatches, xKey, xNode, index);
			_VirtualDom_insertNode(changes, localPatches, yKey, yNode, yIndex, inserts);
			index += xNode.b || 0;

			index++;
			_VirtualDom_diffHelp(xNextNode, yNextNode, localPatches, index);
			index += xNextNode.b || 0;

			xIndex += 2;
			yIndex += 2;
			continue;
		}

		break;
	}

	// eat up any remaining nodes with removeNode and insertNode

	while (xIndex < xLen)
	{
		index++;
		var x = xKids[xIndex];
		var xNode = x.b;
		_VirtualDom_removeNode(changes, localPatches, x.a, xNode, index);
		index += xNode.b || 0;
		xIndex++;
	}

	while (yIndex < yLen)
	{
		var endInserts = endInserts || [];
		var y = yKids[yIndex];
		_VirtualDom_insertNode(changes, localPatches, y.a, y.b, undefined, endInserts);
		yIndex++;
	}

	if (localPatches.length > 0 || inserts.length > 0 || endInserts)
	{
		_VirtualDom_pushPatch(patches, 8, rootIndex, {
			w: localPatches,
			x: inserts,
			y: endInserts
		});
	}
}



// CHANGES FROM KEYED DIFF


var _VirtualDom_POSTFIX = '_elmW6BL';


function _VirtualDom_insertNode(changes, localPatches, key, vnode, yIndex, inserts)
{
	var entry = changes[key];

	// never seen this key before
	if (!entry)
	{
		entry = {
			c: 0,
			z: vnode,
			r: yIndex,
			s: undefined
		};

		inserts.push({ r: yIndex, A: entry });
		changes[key] = entry;

		return;
	}

	// this key was removed earlier, a match!
	if (entry.c === 1)
	{
		inserts.push({ r: yIndex, A: entry });

		entry.c = 2;
		var subPatches = [];
		_VirtualDom_diffHelp(entry.z, vnode, subPatches, entry.r);
		entry.r = yIndex;
		entry.s.s = {
			w: subPatches,
			A: entry
		};

		return;
	}

	// this key has already been inserted or moved, a duplicate!
	_VirtualDom_insertNode(changes, localPatches, key + _VirtualDom_POSTFIX, vnode, yIndex, inserts);
}


function _VirtualDom_removeNode(changes, localPatches, key, vnode, index)
{
	var entry = changes[key];

	// never seen this key before
	if (!entry)
	{
		var patch = _VirtualDom_pushPatch(localPatches, 9, index, undefined);

		changes[key] = {
			c: 1,
			z: vnode,
			r: index,
			s: patch
		};

		return;
	}

	// this key was inserted earlier, a match!
	if (entry.c === 0)
	{
		entry.c = 2;
		var subPatches = [];
		_VirtualDom_diffHelp(vnode, entry.z, subPatches, index);

		_VirtualDom_pushPatch(localPatches, 9, index, {
			w: subPatches,
			A: entry
		});

		return;
	}

	// this key has already been removed or moved, a duplicate!
	_VirtualDom_removeNode(changes, localPatches, key + _VirtualDom_POSTFIX, vnode, index);
}



// ADD DOM NODES
//
// Each DOM node has an "index" assigned in order of traversal. It is important
// to minimize our crawl over the actual DOM, so these indexes (along with the
// descendantsCount of virtual nodes) let us skip touching entire subtrees of
// the DOM if we know there are no patches there.


function _VirtualDom_addDomNodes(domNode, vNode, patches, eventNode)
{
	_VirtualDom_addDomNodesHelp(domNode, vNode, patches, 0, 0, vNode.b, eventNode);
}


// assumes `patches` is non-empty and indexes increase monotonically.
function _VirtualDom_addDomNodesHelp(domNode, vNode, patches, i, low, high, eventNode)
{
	var patch = patches[i];
	var index = patch.r;

	while (index === low)
	{
		var patchType = patch.$;

		if (patchType === 1)
		{
			_VirtualDom_addDomNodes(domNode, vNode.k, patch.s, eventNode);
		}
		else if (patchType === 8)
		{
			patch.t = domNode;
			patch.u = eventNode;

			var subPatches = patch.s.w;
			if (subPatches.length > 0)
			{
				_VirtualDom_addDomNodesHelp(domNode, vNode, subPatches, 0, low, high, eventNode);
			}
		}
		else if (patchType === 9)
		{
			patch.t = domNode;
			patch.u = eventNode;

			var data = patch.s;
			if (data)
			{
				data.A.s = domNode;
				var subPatches = data.w;
				if (subPatches.length > 0)
				{
					_VirtualDom_addDomNodesHelp(domNode, vNode, subPatches, 0, low, high, eventNode);
				}
			}
		}
		else
		{
			patch.t = domNode;
			patch.u = eventNode;
		}

		i++;

		if (!(patch = patches[i]) || (index = patch.r) > high)
		{
			return i;
		}
	}

	var tag = vNode.$;

	if (tag === 4)
	{
		var subNode = vNode.k;

		while (subNode.$ === 4)
		{
			subNode = subNode.k;
		}

		return _VirtualDom_addDomNodesHelp(domNode, subNode, patches, i, low + 1, high, domNode.elm_event_node_ref);
	}

	// tag must be 1 or 2 at this point

	var vKids = vNode.e;
	var childNodes = domNode.childNodes;
	for (var j = 0; j < vKids.length; j++)
	{
		low++;
		var vKid = tag === 1 ? vKids[j] : vKids[j].b;
		var nextLow = low + (vKid.b || 0);
		if (low <= index && index <= nextLow)
		{
			i = _VirtualDom_addDomNodesHelp(childNodes[j], vKid, patches, i, low, nextLow, eventNode);
			if (!(patch = patches[i]) || (index = patch.r) > high)
			{
				return i;
			}
		}
		low = nextLow;
	}
	return i;
}



// APPLY PATCHES


function _VirtualDom_applyPatches(rootDomNode, oldVirtualNode, patches, eventNode)
{
	if (patches.length === 0)
	{
		return rootDomNode;
	}

	_VirtualDom_addDomNodes(rootDomNode, oldVirtualNode, patches, eventNode);
	return _VirtualDom_applyPatchesHelp(rootDomNode, patches);
}

function _VirtualDom_applyPatchesHelp(rootDomNode, patches)
{
	for (var i = 0; i < patches.length; i++)
	{
		var patch = patches[i];
		var localDomNode = patch.t
		var newNode = _VirtualDom_applyPatch(localDomNode, patch);
		if (localDomNode === rootDomNode)
		{
			rootDomNode = newNode;
		}
	}
	return rootDomNode;
}

function _VirtualDom_applyPatch(domNode, patch)
{
	switch (patch.$)
	{
		case 0:
			return _VirtualDom_applyPatchRedraw(domNode, patch.s, patch.u);

		case 4:
			_VirtualDom_applyFacts(domNode, patch.u, patch.s);
			return domNode;

		case 3:
			domNode.replaceData(0, domNode.length, patch.s);
			return domNode;

		case 1:
			return _VirtualDom_applyPatchesHelp(domNode, patch.s);

		case 2:
			if (domNode.elm_event_node_ref)
			{
				domNode.elm_event_node_ref.j = patch.s;
			}
			else
			{
				domNode.elm_event_node_ref = { j: patch.s, p: patch.u };
			}
			return domNode;

		case 6:
			var data = patch.s;
			for (var i = 0; i < data.i; i++)
			{
				domNode.removeChild(domNode.childNodes[data.v]);
			}
			return domNode;

		case 7:
			var data = patch.s;
			var kids = data.e;
			var i = data.v;
			var theEnd = domNode.childNodes[i];
			for (; i < kids.length; i++)
			{
				domNode.insertBefore(_VirtualDom_render(kids[i], patch.u), theEnd);
			}
			return domNode;

		case 9:
			var data = patch.s;
			if (!data)
			{
				domNode.parentNode.removeChild(domNode);
				return domNode;
			}
			var entry = data.A;
			if (typeof entry.r !== 'undefined')
			{
				domNode.parentNode.removeChild(domNode);
			}
			entry.s = _VirtualDom_applyPatchesHelp(domNode, data.w);
			return domNode;

		case 8:
			return _VirtualDom_applyPatchReorder(domNode, patch);

		case 5:
			return patch.s(domNode);

		default:
			_Debug_crash(10); // 'Ran into an unknown patch!'
	}
}


function _VirtualDom_applyPatchRedraw(domNode, vNode, eventNode)
{
	var parentNode = domNode.parentNode;
	var newNode = _VirtualDom_render(vNode, eventNode);

	if (!newNode.elm_event_node_ref)
	{
		newNode.elm_event_node_ref = domNode.elm_event_node_ref;
	}

	if (parentNode && newNode !== domNode)
	{
		parentNode.replaceChild(newNode, domNode);
	}
	return newNode;
}


function _VirtualDom_applyPatchReorder(domNode, patch)
{
	var data = patch.s;

	// remove end inserts
	var frag = _VirtualDom_applyPatchReorderEndInsertsHelp(data.y, patch);

	// removals
	domNode = _VirtualDom_applyPatchesHelp(domNode, data.w);

	// inserts
	var inserts = data.x;
	for (var i = 0; i < inserts.length; i++)
	{
		var insert = inserts[i];
		var entry = insert.A;
		var node = entry.c === 2
			? entry.s
			: _VirtualDom_render(entry.z, patch.u);
		domNode.insertBefore(node, domNode.childNodes[insert.r]);
	}

	// add end inserts
	if (frag)
	{
		_VirtualDom_appendChild(domNode, frag);
	}

	return domNode;
}


function _VirtualDom_applyPatchReorderEndInsertsHelp(endInserts, patch)
{
	if (!endInserts)
	{
		return;
	}

	var frag = _VirtualDom_doc.createDocumentFragment();
	for (var i = 0; i < endInserts.length; i++)
	{
		var insert = endInserts[i];
		var entry = insert.A;
		_VirtualDom_appendChild(frag, entry.c === 2
			? entry.s
			: _VirtualDom_render(entry.z, patch.u)
		);
	}
	return frag;
}


function _VirtualDom_virtualize(node)
{
	// TEXT NODES

	if (node.nodeType === 3)
	{
		return _VirtualDom_text(node.textContent);
	}


	// WEIRD NODES

	if (node.nodeType !== 1)
	{
		return _VirtualDom_text('');
	}


	// ELEMENT NODES

	var attrList = _List_Nil;
	var attrs = node.attributes;
	for (var i = attrs.length; i--; )
	{
		var attr = attrs[i];
		var name = attr.name;
		var value = attr.value;
		attrList = _List_Cons( A2(_VirtualDom_attribute, name, value), attrList );
	}

	var tag = node.tagName.toLowerCase();
	var kidList = _List_Nil;
	var kids = node.childNodes;

	for (var i = kids.length; i--; )
	{
		kidList = _List_Cons(_VirtualDom_virtualize(kids[i]), kidList);
	}
	return A3(_VirtualDom_node, tag, attrList, kidList);
}

function _VirtualDom_dekey(keyedNode)
{
	var keyedKids = keyedNode.e;
	var len = keyedKids.length;
	var kids = new Array(len);
	for (var i = 0; i < len; i++)
	{
		kids[i] = keyedKids[i].b;
	}

	return {
		$: 1,
		c: keyedNode.c,
		d: keyedNode.d,
		e: kids,
		f: keyedNode.f,
		b: keyedNode.b
	};
}




// ELEMENT


var _Debugger_element;

var _Browser_element = _Debugger_element || F4(function(impl, flagDecoder, debugMetadata, args)
{
	return _Platform_initialize(
		flagDecoder,
		args,
		impl.g$,
		impl.hD,
		impl.hw,
		function(sendToApp, initialModel) {
			var view = impl.hF;
			/**/
			var domNode = args['node'];
			//*/
			/**_UNUSED/
			var domNode = args && args['node'] ? args['node'] : _Debug_crash(0);
			//*/
			var currNode = _VirtualDom_virtualize(domNode);

			return _Browser_makeAnimator(initialModel, function(model)
			{
				var nextNode = view(model);
				var patches = _VirtualDom_diff(currNode, nextNode);
				domNode = _VirtualDom_applyPatches(domNode, currNode, patches, sendToApp);
				currNode = nextNode;
			});
		}
	);
});



// DOCUMENT


var _Debugger_document;

var _Browser_document = _Debugger_document || F4(function(impl, flagDecoder, debugMetadata, args)
{
	return _Platform_initialize(
		flagDecoder,
		args,
		impl.g$,
		impl.hD,
		impl.hw,
		function(sendToApp, initialModel) {
			var divertHrefToApp = impl.ei && impl.ei(sendToApp)
			var view = impl.hF;
			var title = _VirtualDom_doc.title;
			var bodyNode = _VirtualDom_doc.body;
			var currNode = _VirtualDom_virtualize(bodyNode);
			return _Browser_makeAnimator(initialModel, function(model)
			{
				_VirtualDom_divertHrefToApp = divertHrefToApp;
				var doc = view(model);
				var nextNode = _VirtualDom_node('body')(_List_Nil)(doc.cL);
				var patches = _VirtualDom_diff(currNode, nextNode);
				bodyNode = _VirtualDom_applyPatches(bodyNode, currNode, patches, sendToApp);
				currNode = nextNode;
				_VirtualDom_divertHrefToApp = 0;
				(title !== doc.ge) && (_VirtualDom_doc.title = title = doc.ge);
			});
		}
	);
});



// ANIMATION


var _Browser_cancelAnimationFrame =
	typeof cancelAnimationFrame !== 'undefined'
		? cancelAnimationFrame
		: function(id) { clearTimeout(id); };

var _Browser_requestAnimationFrame =
	typeof requestAnimationFrame !== 'undefined'
		? requestAnimationFrame
		: function(callback) { return setTimeout(callback, 1000 / 60); };


function _Browser_makeAnimator(model, draw)
{
	draw(model);

	var state = 0;

	function updateIfNeeded()
	{
		state = state === 1
			? 0
			: ( _Browser_requestAnimationFrame(updateIfNeeded), draw(model), 1 );
	}

	return function(nextModel, isSync)
	{
		model = nextModel;

		isSync
			? ( draw(model),
				state === 2 && (state = 1)
				)
			: ( state === 0 && _Browser_requestAnimationFrame(updateIfNeeded),
				state = 2
				);
	};
}



// APPLICATION


function _Browser_application(impl)
{
	var onUrlChange = impl.hh;
	var onUrlRequest = impl.hi;
	var key = function() { key.a(onUrlChange(_Browser_getUrl())); };

	return _Browser_document({
		ei: function(sendToApp)
		{
			key.a = sendToApp;
			_Browser_window.addEventListener('popstate', key);
			_Browser_window.navigator.userAgent.indexOf('Trident') < 0 || _Browser_window.addEventListener('hashchange', key);

			return F2(function(domNode, event)
			{
				if (!event.ctrlKey && !event.metaKey && !event.shiftKey && event.button < 1 && !domNode.target && !domNode.hasAttribute('download'))
				{
					event.preventDefault();
					var href = domNode.href;
					var curr = _Browser_getUrl();
					var next = $elm$url$Url$fromString(href).a;
					sendToApp(onUrlRequest(
						(next
							&& curr.fQ === next.fQ
							&& curr.fk === next.fk
							&& curr.fK.a === next.fK.a
						)
							? $elm$browser$Browser$Internal(next)
							: $elm$browser$Browser$External(href)
					));
				}
			});
		},
		g$: function(flags)
		{
			return A3(impl.g$, flags, _Browser_getUrl(), key);
		},
		hF: impl.hF,
		hD: impl.hD,
		hw: impl.hw
	});
}

function _Browser_getUrl()
{
	return $elm$url$Url$fromString(_VirtualDom_doc.location.href).a || _Debug_crash(1);
}

var _Browser_go = F2(function(key, n)
{
	return A2($elm$core$Task$perform, $elm$core$Basics$never, _Scheduler_binding(function() {
		n && history.go(n);
		key();
	}));
});

var _Browser_pushUrl = F2(function(key, url)
{
	return A2($elm$core$Task$perform, $elm$core$Basics$never, _Scheduler_binding(function() {
		history.pushState({}, '', url);
		key();
	}));
});

var _Browser_replaceUrl = F2(function(key, url)
{
	return A2($elm$core$Task$perform, $elm$core$Basics$never, _Scheduler_binding(function() {
		history.replaceState({}, '', url);
		key();
	}));
});



// GLOBAL EVENTS


var _Browser_fakeNode = { addEventListener: function() {}, removeEventListener: function() {} };
var _Browser_doc = typeof document !== 'undefined' ? document : _Browser_fakeNode;
var _Browser_window = typeof window !== 'undefined' ? window : _Browser_fakeNode;

var _Browser_on = F3(function(node, eventName, sendToSelf)
{
	return _Scheduler_spawn(_Scheduler_binding(function(callback)
	{
		function handler(event)	{ _Scheduler_rawSpawn(sendToSelf(event)); }
		node.addEventListener(eventName, handler, _VirtualDom_passiveSupported && { passive: true });
		return function() { node.removeEventListener(eventName, handler); };
	}));
});

var _Browser_decodeEvent = F2(function(decoder, event)
{
	var result = _Json_runHelp(decoder, event);
	return $elm$core$Result$isOk(result) ? $elm$core$Maybe$Just(result.a) : $elm$core$Maybe$Nothing;
});



// PAGE VISIBILITY


function _Browser_visibilityInfo()
{
	return (typeof _VirtualDom_doc.hidden !== 'undefined')
		? { k: 'hidden', gD: 'visibilitychange' }
		:
	(typeof _VirtualDom_doc.mozHidden !== 'undefined')
		? { k: 'mozHidden', gD: 'mozvisibilitychange' }
		:
	(typeof _VirtualDom_doc.msHidden !== 'undefined')
		? { k: 'msHidden', gD: 'msvisibilitychange' }
		:
	(typeof _VirtualDom_doc.webkitHidden !== 'undefined')
		? { k: 'webkitHidden', gD: 'webkitvisibilitychange' }
		: { k: 'hidden', gD: 'visibilitychange' };
}



// ANIMATION FRAMES


function _Browser_rAF()
{
	return _Scheduler_binding(function(callback)
	{
		var id = _Browser_requestAnimationFrame(function() {
			callback(_Scheduler_succeed(Date.now()));
		});

		return function() {
			_Browser_cancelAnimationFrame(id);
		};
	});
}


function _Browser_now()
{
	return _Scheduler_binding(function(callback)
	{
		callback(_Scheduler_succeed(Date.now()));
	});
}



// DOM STUFF


function _Browser_withNode(id, doStuff)
{
	return _Scheduler_binding(function(callback)
	{
		_Browser_requestAnimationFrame(function() {
			var node = document.getElementById(id);
			callback(node
				? _Scheduler_succeed(doStuff(node))
				: _Scheduler_fail($elm$browser$Browser$Dom$NotFound(id))
			);
		});
	});
}


function _Browser_withWindow(doStuff)
{
	return _Scheduler_binding(function(callback)
	{
		_Browser_requestAnimationFrame(function() {
			callback(_Scheduler_succeed(doStuff()));
		});
	});
}


// FOCUS and BLUR


var _Browser_call = F2(function(functionName, id)
{
	return _Browser_withNode(id, function(node) {
		node[functionName]();
		return _Utils_Tuple0;
	});
});



// WINDOW VIEWPORT


function _Browser_getViewport()
{
	return {
		f1: _Browser_getScene(),
		gi: {
			gn: _Browser_window.pageXOffset,
			go: _Browser_window.pageYOffset,
			gl: _Browser_doc.documentElement.clientWidth,
			fi: _Browser_doc.documentElement.clientHeight
		}
	};
}

function _Browser_getScene()
{
	var body = _Browser_doc.body;
	var elem = _Browser_doc.documentElement;
	return {
		gl: Math.max(body.scrollWidth, body.offsetWidth, elem.scrollWidth, elem.offsetWidth, elem.clientWidth),
		fi: Math.max(body.scrollHeight, body.offsetHeight, elem.scrollHeight, elem.offsetHeight, elem.clientHeight)
	};
}

var _Browser_setViewport = F2(function(x, y)
{
	return _Browser_withWindow(function()
	{
		_Browser_window.scroll(x, y);
		return _Utils_Tuple0;
	});
});



// ELEMENT VIEWPORT


function _Browser_getViewportOf(id)
{
	return _Browser_withNode(id, function(node)
	{
		return {
			f1: {
				gl: node.scrollWidth,
				fi: node.scrollHeight
			},
			gi: {
				gn: node.scrollLeft,
				go: node.scrollTop,
				gl: node.clientWidth,
				fi: node.clientHeight
			}
		};
	});
}


var _Browser_setViewportOf = F3(function(id, x, y)
{
	return _Browser_withNode(id, function(node)
	{
		node.scrollLeft = x;
		node.scrollTop = y;
		return _Utils_Tuple0;
	});
});



// ELEMENT


function _Browser_getElement(id)
{
	return _Browser_withNode(id, function(node)
	{
		var rect = node.getBoundingClientRect();
		var x = _Browser_window.pageXOffset;
		var y = _Browser_window.pageYOffset;
		return {
			f1: _Browser_getScene(),
			gi: {
				gn: x,
				go: y,
				gl: _Browser_doc.documentElement.clientWidth,
				fi: _Browser_doc.documentElement.clientHeight
			},
			gQ: {
				gn: x + rect.left,
				go: y + rect.top,
				gl: rect.width,
				fi: rect.height
			}
		};
	});
}



// LOAD and RELOAD


function _Browser_reload(skipCache)
{
	return A2($elm$core$Task$perform, $elm$core$Basics$never, _Scheduler_binding(function(callback)
	{
		_VirtualDom_doc.location.reload(skipCache);
	}));
}

function _Browser_load(url)
{
	return A2($elm$core$Task$perform, $elm$core$Basics$never, _Scheduler_binding(function(callback)
	{
		try
		{
			_Browser_window.location = url;
		}
		catch(err)
		{
			// Only Firefox can throw a NS_ERROR_MALFORMED_URI exception here.
			// Other browsers reload the page, so let's be consistent about that.
			_VirtualDom_doc.location.reload(false);
		}
	}));
}



// SEND REQUEST

var _Http_toTask = F3(function(router, toTask, request)
{
	return _Scheduler_binding(function(callback)
	{
		function done(response) {
			callback(toTask(request.a5.a(response)));
		}

		var xhr = new XMLHttpRequest();
		xhr.addEventListener('error', function() { done($elm$http$Http$NetworkError_); });
		xhr.addEventListener('timeout', function() { done($elm$http$Http$Timeout_); });
		xhr.addEventListener('load', function() { done(_Http_toResponse(request.a5.b, xhr)); });
		$elm$core$Maybe$isJust(request.hB) && _Http_track(router, xhr, request.hB.a);

		try {
			xhr.open(request.cw, request.J, true);
		} catch (e) {
			return done($elm$http$Http$BadUrl_(request.J));
		}

		_Http_configureRequest(xhr, request);

		request.cL.a && xhr.setRequestHeader('Content-Type', request.cL.a);
		xhr.send(request.cL.b);

		return function() { xhr.c = true; xhr.abort(); };
	});
});


// CONFIGURE

function _Http_configureRequest(xhr, request)
{
	for (var headers = request.gX; headers.b; headers = headers.b) // WHILE_CONS
	{
		xhr.setRequestHeader(headers.a.a, headers.a.b);
	}
	xhr.timeout = request.hz.a || 0;
	xhr.responseType = request.a5.d;
	xhr.withCredentials = request.gr;
}


// RESPONSES

function _Http_toResponse(toBody, xhr)
{
	return A2(
		200 <= xhr.status && xhr.status < 300 ? $elm$http$Http$GoodStatus_ : $elm$http$Http$BadStatus_,
		_Http_toMetadata(xhr),
		toBody(xhr.response)
	);
}


// METADATA

function _Http_toMetadata(xhr)
{
	return {
		J: xhr.responseURL,
		hu: xhr.status,
		hv: xhr.statusText,
		gX: _Http_parseHeaders(xhr.getAllResponseHeaders())
	};
}


// HEADERS

function _Http_parseHeaders(rawHeaders)
{
	if (!rawHeaders)
	{
		return $elm$core$Dict$empty;
	}

	var headers = $elm$core$Dict$empty;
	var headerPairs = rawHeaders.split('\r\n');
	for (var i = headerPairs.length; i--; )
	{
		var headerPair = headerPairs[i];
		var index = headerPair.indexOf(': ');
		if (index > 0)
		{
			var key = headerPair.substring(0, index);
			var value = headerPair.substring(index + 2);

			headers = A3($elm$core$Dict$update, key, function(oldValue) {
				return $elm$core$Maybe$Just($elm$core$Maybe$isJust(oldValue)
					? value + ', ' + oldValue.a
					: value
				);
			}, headers);
		}
	}
	return headers;
}


// EXPECT

var _Http_expect = F3(function(type, toBody, toValue)
{
	return {
		$: 0,
		d: type,
		b: toBody,
		a: toValue
	};
});

var _Http_mapExpect = F2(function(func, expect)
{
	return {
		$: 0,
		d: expect.d,
		b: expect.b,
		a: function(x) { return func(expect.a(x)); }
	};
});

function _Http_toDataView(arrayBuffer)
{
	return new DataView(arrayBuffer);
}


// BODY and PARTS

var _Http_emptyBody = { $: 0 };
var _Http_pair = F2(function(a, b) { return { $: 0, a: a, b: b }; });

function _Http_toFormData(parts)
{
	for (var formData = new FormData(); parts.b; parts = parts.b) // WHILE_CONS
	{
		var part = parts.a;
		formData.append(part.a, part.b);
	}
	return formData;
}

var _Http_bytesToBlob = F2(function(mime, bytes)
{
	return new Blob([bytes], { type: mime });
});


// PROGRESS

function _Http_track(router, xhr, tracker)
{
	// TODO check out lengthComputable on loadstart event

	xhr.upload.addEventListener('progress', function(event) {
		if (xhr.c) { return; }
		_Scheduler_rawSpawn(A2($elm$core$Platform$sendToSelf, router, _Utils_Tuple2(tracker, $elm$http$Http$Sending({
			hs: event.loaded,
			H: event.total
		}))));
	});
	xhr.addEventListener('progress', function(event) {
		if (xhr.c) { return; }
		_Scheduler_rawSpawn(A2($elm$core$Platform$sendToSelf, router, _Utils_Tuple2(tracker, $elm$http$Http$Receiving({
			hm: event.loaded,
			H: event.lengthComputable ? $elm$core$Maybe$Just(event.total) : $elm$core$Maybe$Nothing
		}))));
	});
}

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
}var $elm$core$List$cons = _List_cons;
var $elm$core$Elm$JsArray$foldr = _JsArray_foldr;
var $elm$core$Array$foldr = F3(
	function (func, baseCase, _v0) {
		var tree = _v0.c;
		var tail = _v0.d;
		var helper = F2(
			function (node, acc) {
				if (!node.$) {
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
			if (t.$ === -2) {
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
	var dict = _v0;
	return $elm$core$Dict$keys(dict);
};
var $elm$core$Basics$EQ = 1;
var $elm$core$Basics$GT = 2;
var $elm$core$Basics$LT = 0;
var $author$project$Main$GotSwipe = function (a) {
	return {$: 8, a: a};
};
var $author$project$Main$KeyDown = function (a) {
	return {$: 9, a: a};
};
var $elm$core$Result$Err = function (a) {
	return {$: 1, a: a};
};
var $elm$json$Json$Decode$Failure = F2(
	function (a, b) {
		return {$: 3, a: a, b: b};
	});
var $elm$json$Json$Decode$Field = F2(
	function (a, b) {
		return {$: 0, a: a, b: b};
	});
var $elm$json$Json$Decode$Index = F2(
	function (a, b) {
		return {$: 1, a: a, b: b};
	});
var $elm$core$Result$Ok = function (a) {
	return {$: 0, a: a};
};
var $elm$json$Json$Decode$OneOf = function (a) {
	return {$: 2, a: a};
};
var $elm$core$Basics$False = 1;
var $elm$core$Basics$add = _Basics_add;
var $elm$core$Maybe$Just = function (a) {
	return {$: 0, a: a};
};
var $elm$core$Maybe$Nothing = {$: 1};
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
				case 0:
					var f = error.a;
					var err = error.b;
					var isSimple = function () {
						var _v1 = $elm$core$String$uncons(f);
						if (_v1.$ === 1) {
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
				case 1:
					var i = error.a;
					var err = error.b;
					var indexName = '[' + ($elm$core$String$fromInt(i) + ']');
					var $temp$error = err,
						$temp$context = A2($elm$core$List$cons, indexName, context);
					error = $temp$error;
					context = $temp$context;
					continue errorToStringHelp;
				case 2:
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
		return {$: 0, a: a, b: b, c: c, d: d};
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
	return {$: 1, a: a};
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
	return {$: 0, a: a};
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
		if (!builder.L) {
			return A4(
				$elm$core$Array$Array_elm_builtin,
				$elm$core$Elm$JsArray$length(builder.R),
				$elm$core$Array$shiftStep,
				$elm$core$Elm$JsArray$empty,
				builder.R);
		} else {
			var treeLen = builder.L * $elm$core$Array$branchFactor;
			var depth = $elm$core$Basics$floor(
				A2($elm$core$Basics$logBase, $elm$core$Array$branchFactor, treeLen - 1));
			var correctNodeList = reverseNodeList ? $elm$core$List$reverse(builder.T) : builder.T;
			var tree = A2($elm$core$Array$treeFromBuilder, correctNodeList, builder.L);
			return A4(
				$elm$core$Array$Array_elm_builtin,
				$elm$core$Elm$JsArray$length(builder.R) + treeLen,
				A2($elm$core$Basics$max, 5, depth * $elm$core$Array$shiftStep),
				tree,
				builder.R);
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
					{T: nodeList, L: (len / $elm$core$Array$branchFactor) | 0, R: tail});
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
var $elm$core$Basics$True = 0;
var $elm$core$Result$isOk = function (result) {
	if (!result.$) {
		return true;
	} else {
		return false;
	}
};
var $elm$json$Json$Decode$andThen = _Json_andThen;
var $elm$core$Platform$Sub$batch = _Platform_batch;
var $elm$json$Json$Decode$bool = _Json_decodeBool;
var $elm$json$Json$Decode$map = _Json_map1;
var $elm$json$Json$Decode$map2 = _Json_map2;
var $elm$json$Json$Decode$succeed = _Json_succeed;
var $elm$virtual_dom$VirtualDom$toHandlerInt = function (handler) {
	switch (handler.$) {
		case 0:
			return 0;
		case 1:
			return 1;
		case 2:
			return 2;
		default:
			return 3;
	}
};
var $elm$browser$Browser$External = function (a) {
	return {$: 1, a: a};
};
var $elm$browser$Browser$Internal = function (a) {
	return {$: 0, a: a};
};
var $elm$core$Basics$identity = function (x) {
	return x;
};
var $elm$browser$Browser$Dom$NotFound = $elm$core$Basics$identity;
var $elm$url$Url$Http = 0;
var $elm$url$Url$Https = 1;
var $elm$url$Url$Url = F6(
	function (protocol, host, port_, path, query, fragment) {
		return {e8: fragment, fk: host, fH: path, fK: port_, fQ: protocol, fR: query};
	});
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
var $elm$core$String$indexes = _String_indexes;
var $elm$core$String$isEmpty = function (string) {
	return string === '';
};
var $elm$core$String$left = F2(
	function (n, string) {
		return (n < 1) ? '' : A3($elm$core$String$slice, 0, n, string);
	});
var $elm$core$String$toInt = _String_toInt;
var $elm$url$Url$chompBeforePath = F5(
	function (protocol, path, params, frag, str) {
		if ($elm$core$String$isEmpty(str) || A2($elm$core$String$contains, '@', str)) {
			return $elm$core$Maybe$Nothing;
		} else {
			var _v0 = A2($elm$core$String$indexes, ':', str);
			if (!_v0.b) {
				return $elm$core$Maybe$Just(
					A6($elm$url$Url$Url, protocol, str, $elm$core$Maybe$Nothing, path, params, frag));
			} else {
				if (!_v0.b.b) {
					var i = _v0.a;
					var _v1 = $elm$core$String$toInt(
						A2($elm$core$String$dropLeft, i + 1, str));
					if (_v1.$ === 1) {
						return $elm$core$Maybe$Nothing;
					} else {
						var port_ = _v1;
						return $elm$core$Maybe$Just(
							A6(
								$elm$url$Url$Url,
								protocol,
								A2($elm$core$String$left, i, str),
								port_,
								path,
								params,
								frag));
					}
				} else {
					return $elm$core$Maybe$Nothing;
				}
			}
		}
	});
var $elm$url$Url$chompBeforeQuery = F4(
	function (protocol, params, frag, str) {
		if ($elm$core$String$isEmpty(str)) {
			return $elm$core$Maybe$Nothing;
		} else {
			var _v0 = A2($elm$core$String$indexes, '/', str);
			if (!_v0.b) {
				return A5($elm$url$Url$chompBeforePath, protocol, '/', params, frag, str);
			} else {
				var i = _v0.a;
				return A5(
					$elm$url$Url$chompBeforePath,
					protocol,
					A2($elm$core$String$dropLeft, i, str),
					params,
					frag,
					A2($elm$core$String$left, i, str));
			}
		}
	});
var $elm$url$Url$chompBeforeFragment = F3(
	function (protocol, frag, str) {
		if ($elm$core$String$isEmpty(str)) {
			return $elm$core$Maybe$Nothing;
		} else {
			var _v0 = A2($elm$core$String$indexes, '?', str);
			if (!_v0.b) {
				return A4($elm$url$Url$chompBeforeQuery, protocol, $elm$core$Maybe$Nothing, frag, str);
			} else {
				var i = _v0.a;
				return A4(
					$elm$url$Url$chompBeforeQuery,
					protocol,
					$elm$core$Maybe$Just(
						A2($elm$core$String$dropLeft, i + 1, str)),
					frag,
					A2($elm$core$String$left, i, str));
			}
		}
	});
var $elm$url$Url$chompAfterProtocol = F2(
	function (protocol, str) {
		if ($elm$core$String$isEmpty(str)) {
			return $elm$core$Maybe$Nothing;
		} else {
			var _v0 = A2($elm$core$String$indexes, '#', str);
			if (!_v0.b) {
				return A3($elm$url$Url$chompBeforeFragment, protocol, $elm$core$Maybe$Nothing, str);
			} else {
				var i = _v0.a;
				return A3(
					$elm$url$Url$chompBeforeFragment,
					protocol,
					$elm$core$Maybe$Just(
						A2($elm$core$String$dropLeft, i + 1, str)),
					A2($elm$core$String$left, i, str));
			}
		}
	});
var $elm$core$String$startsWith = _String_startsWith;
var $elm$url$Url$fromString = function (str) {
	return A2($elm$core$String$startsWith, 'http://', str) ? A2(
		$elm$url$Url$chompAfterProtocol,
		0,
		A2($elm$core$String$dropLeft, 7, str)) : (A2($elm$core$String$startsWith, 'https://', str) ? A2(
		$elm$url$Url$chompAfterProtocol,
		1,
		A2($elm$core$String$dropLeft, 8, str)) : $elm$core$Maybe$Nothing);
};
var $elm$core$Basics$never = function (_v0) {
	never:
	while (true) {
		var nvr = _v0;
		var $temp$_v0 = nvr;
		_v0 = $temp$_v0;
		continue never;
	}
};
var $elm$core$Task$Perform = $elm$core$Basics$identity;
var $elm$core$Task$succeed = _Scheduler_succeed;
var $elm$core$Task$init = $elm$core$Task$succeed(0);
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
var $elm$core$Task$andThen = _Scheduler_andThen;
var $elm$core$Task$map = F2(
	function (func, taskA) {
		return A2(
			$elm$core$Task$andThen,
			function (a) {
				return $elm$core$Task$succeed(
					func(a));
			},
			taskA);
	});
var $elm$core$Task$map2 = F3(
	function (func, taskA, taskB) {
		return A2(
			$elm$core$Task$andThen,
			function (a) {
				return A2(
					$elm$core$Task$andThen,
					function (b) {
						return $elm$core$Task$succeed(
							A2(func, a, b));
					},
					taskB);
			},
			taskA);
	});
var $elm$core$Task$sequence = function (tasks) {
	return A3(
		$elm$core$List$foldr,
		$elm$core$Task$map2($elm$core$List$cons),
		$elm$core$Task$succeed(_List_Nil),
		tasks);
};
var $elm$core$Platform$sendToApp = _Platform_sendToApp;
var $elm$core$Task$spawnCmd = F2(
	function (router, _v0) {
		var task = _v0;
		return _Scheduler_spawn(
			A2(
				$elm$core$Task$andThen,
				$elm$core$Platform$sendToApp(router),
				task));
	});
var $elm$core$Task$onEffects = F3(
	function (router, commands, state) {
		return A2(
			$elm$core$Task$map,
			function (_v0) {
				return 0;
			},
			$elm$core$Task$sequence(
				A2(
					$elm$core$List$map,
					$elm$core$Task$spawnCmd(router),
					commands)));
	});
var $elm$core$Task$onSelfMsg = F3(
	function (_v0, _v1, _v2) {
		return $elm$core$Task$succeed(0);
	});
var $elm$core$Task$cmdMap = F2(
	function (tagger, _v0) {
		var task = _v0;
		return A2($elm$core$Task$map, tagger, task);
	});
_Platform_effectManagers['Task'] = _Platform_createManager($elm$core$Task$init, $elm$core$Task$onEffects, $elm$core$Task$onSelfMsg, $elm$core$Task$cmdMap);
var $elm$core$Task$command = _Platform_leaf('Task');
var $elm$core$Task$perform = F2(
	function (toMessage, task) {
		return $elm$core$Task$command(
			A2($elm$core$Task$map, toMessage, task));
	});
var $elm$browser$Browser$element = _Browser_element;
var $elm$json$Json$Decode$field = _Json_decodeField;
var $author$project$Main$EnteringUrl = F3(
	function (a, b, c) {
		return {$: 0, a: a, b: b, c: c};
	});
var $author$project$Main$GotReplay = function (a) {
	return {$: 2, a: a};
};
var $author$project$Main$Loading = F4(
	function (a, b, c, d) {
		return {$: 1, a: a, b: b, c: c, d: d};
	});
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
var $elm$core$Basics$not = _Basics_not;
var $elm$core$List$all = F2(
	function (isOkay, list) {
		return !A2(
			$elm$core$List$any,
			A2($elm$core$Basics$composeL, $elm$core$Basics$not, isOkay),
			list);
	});
var $elm$core$List$maybeCons = F3(
	function (f, mx, xs) {
		var _v0 = f(mx);
		if (!_v0.$) {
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
var $elm$core$Dict$RBEmpty_elm_builtin = {$: -2};
var $elm$core$Dict$empty = $elm$core$Dict$RBEmpty_elm_builtin;
var $elm$core$Dict$Black = 1;
var $elm$core$Dict$RBNode_elm_builtin = F5(
	function (a, b, c, d, e) {
		return {$: -1, a: a, b: b, c: c, d: d, e: e};
	});
var $elm$core$Dict$Red = 0;
var $elm$core$Dict$balance = F5(
	function (color, key, value, left, right) {
		if ((right.$ === -1) && (!right.a)) {
			var _v1 = right.a;
			var rK = right.b;
			var rV = right.c;
			var rLeft = right.d;
			var rRight = right.e;
			if ((left.$ === -1) && (!left.a)) {
				var _v3 = left.a;
				var lK = left.b;
				var lV = left.c;
				var lLeft = left.d;
				var lRight = left.e;
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					0,
					key,
					value,
					A5($elm$core$Dict$RBNode_elm_builtin, 1, lK, lV, lLeft, lRight),
					A5($elm$core$Dict$RBNode_elm_builtin, 1, rK, rV, rLeft, rRight));
			} else {
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					color,
					rK,
					rV,
					A5($elm$core$Dict$RBNode_elm_builtin, 0, key, value, left, rLeft),
					rRight);
			}
		} else {
			if ((((left.$ === -1) && (!left.a)) && (left.d.$ === -1)) && (!left.d.a)) {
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
					0,
					lK,
					lV,
					A5($elm$core$Dict$RBNode_elm_builtin, 1, llK, llV, llLeft, llRight),
					A5($elm$core$Dict$RBNode_elm_builtin, 1, key, value, lRight, right));
			} else {
				return A5($elm$core$Dict$RBNode_elm_builtin, color, key, value, left, right);
			}
		}
	});
var $elm$core$Basics$compare = _Utils_compare;
var $elm$core$Dict$insertHelp = F3(
	function (key, value, dict) {
		if (dict.$ === -2) {
			return A5($elm$core$Dict$RBNode_elm_builtin, 0, key, value, $elm$core$Dict$RBEmpty_elm_builtin, $elm$core$Dict$RBEmpty_elm_builtin);
		} else {
			var nColor = dict.a;
			var nKey = dict.b;
			var nValue = dict.c;
			var nLeft = dict.d;
			var nRight = dict.e;
			var _v1 = A2($elm$core$Basics$compare, key, nKey);
			switch (_v1) {
				case 0:
					return A5(
						$elm$core$Dict$balance,
						nColor,
						nKey,
						nValue,
						A3($elm$core$Dict$insertHelp, key, value, nLeft),
						nRight);
				case 1:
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
		if ((_v0.$ === -1) && (!_v0.a)) {
			var _v1 = _v0.a;
			var k = _v0.b;
			var v = _v0.c;
			var l = _v0.d;
			var r = _v0.e;
			return A5($elm$core$Dict$RBNode_elm_builtin, 1, k, v, l, r);
		} else {
			var x = _v0;
			return x;
		}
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
var $elm$core$Maybe$map = F2(
	function (f, maybe) {
		if (!maybe.$) {
			var value = maybe.a;
			return $elm$core$Maybe$Just(
				f(value));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	});
var $elm$core$Basics$neq = _Utils_notEqual;
var $elm$core$String$trim = _String_trim;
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
var $elm$json$Json$Decode$decodeString = _Json_runOnString;
var $elm$json$Json$Decode$keyValuePairs = _Json_decodeKeyValuePairs;
var $elm$json$Json$Decode$dict = function (decoder) {
	return A2(
		$elm$json$Json$Decode$map,
		$elm$core$Dict$fromList,
		$elm$json$Json$Decode$keyValuePairs(decoder));
};
var $elm$json$Json$Decode$string = _Json_decodeString;
var $elm$core$Result$withDefault = F2(
	function (def, result) {
		if (!result.$) {
			var a = result.a;
			return a;
		} else {
			return def;
		}
	});
var $author$project$Main$decodeDecklists = function (text) {
	return A2(
		$elm$core$Result$withDefault,
		$elm$core$Dict$empty,
		A2(
			$elm$json$Json$Decode$decodeString,
			$elm$json$Json$Decode$dict($elm$json$Json$Decode$string),
			text));
};
var $elm$http$Http$BadStatus_ = F2(
	function (a, b) {
		return {$: 3, a: a, b: b};
	});
var $elm$http$Http$BadUrl_ = function (a) {
	return {$: 0, a: a};
};
var $elm$http$Http$GoodStatus_ = F2(
	function (a, b) {
		return {$: 4, a: a, b: b};
	});
var $elm$http$Http$NetworkError_ = {$: 2};
var $elm$http$Http$Receiving = function (a) {
	return {$: 1, a: a};
};
var $elm$http$Http$Sending = function (a) {
	return {$: 0, a: a};
};
var $elm$http$Http$Timeout_ = {$: 1};
var $elm$core$Maybe$isJust = function (maybe) {
	if (!maybe.$) {
		return true;
	} else {
		return false;
	}
};
var $elm$core$Platform$sendToSelf = _Platform_sendToSelf;
var $elm$core$Dict$get = F2(
	function (targetKey, dict) {
		get:
		while (true) {
			if (dict.$ === -2) {
				return $elm$core$Maybe$Nothing;
			} else {
				var key = dict.b;
				var value = dict.c;
				var left = dict.d;
				var right = dict.e;
				var _v1 = A2($elm$core$Basics$compare, targetKey, key);
				switch (_v1) {
					case 0:
						var $temp$targetKey = targetKey,
							$temp$dict = left;
						targetKey = $temp$targetKey;
						dict = $temp$dict;
						continue get;
					case 1:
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
var $elm$core$Dict$getMin = function (dict) {
	getMin:
	while (true) {
		if ((dict.$ === -1) && (dict.d.$ === -1)) {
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
	if (((dict.$ === -1) && (dict.d.$ === -1)) && (dict.e.$ === -1)) {
		if ((dict.e.d.$ === -1) && (!dict.e.d.a)) {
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
				0,
				rlK,
				rlV,
				A5(
					$elm$core$Dict$RBNode_elm_builtin,
					1,
					k,
					v,
					A5($elm$core$Dict$RBNode_elm_builtin, 0, lK, lV, lLeft, lRight),
					rlL),
				A5($elm$core$Dict$RBNode_elm_builtin, 1, rK, rV, rlR, rRight));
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
			if (clr === 1) {
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					1,
					k,
					v,
					A5($elm$core$Dict$RBNode_elm_builtin, 0, lK, lV, lLeft, lRight),
					A5($elm$core$Dict$RBNode_elm_builtin, 0, rK, rV, rLeft, rRight));
			} else {
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					1,
					k,
					v,
					A5($elm$core$Dict$RBNode_elm_builtin, 0, lK, lV, lLeft, lRight),
					A5($elm$core$Dict$RBNode_elm_builtin, 0, rK, rV, rLeft, rRight));
			}
		}
	} else {
		return dict;
	}
};
var $elm$core$Dict$moveRedRight = function (dict) {
	if (((dict.$ === -1) && (dict.d.$ === -1)) && (dict.e.$ === -1)) {
		if ((dict.d.d.$ === -1) && (!dict.d.d.a)) {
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
				0,
				lK,
				lV,
				A5($elm$core$Dict$RBNode_elm_builtin, 1, llK, llV, llLeft, llRight),
				A5(
					$elm$core$Dict$RBNode_elm_builtin,
					1,
					k,
					v,
					lRight,
					A5($elm$core$Dict$RBNode_elm_builtin, 0, rK, rV, rLeft, rRight)));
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
			if (clr === 1) {
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					1,
					k,
					v,
					A5($elm$core$Dict$RBNode_elm_builtin, 0, lK, lV, lLeft, lRight),
					A5($elm$core$Dict$RBNode_elm_builtin, 0, rK, rV, rLeft, rRight));
			} else {
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					1,
					k,
					v,
					A5($elm$core$Dict$RBNode_elm_builtin, 0, lK, lV, lLeft, lRight),
					A5($elm$core$Dict$RBNode_elm_builtin, 0, rK, rV, rLeft, rRight));
			}
		}
	} else {
		return dict;
	}
};
var $elm$core$Dict$removeHelpPrepEQGT = F7(
	function (targetKey, dict, color, key, value, left, right) {
		if ((left.$ === -1) && (!left.a)) {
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
				A5($elm$core$Dict$RBNode_elm_builtin, 0, key, value, lRight, right));
		} else {
			_v2$2:
			while (true) {
				if ((right.$ === -1) && (right.a === 1)) {
					if (right.d.$ === -1) {
						if (right.d.a === 1) {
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
	if ((dict.$ === -1) && (dict.d.$ === -1)) {
		var color = dict.a;
		var key = dict.b;
		var value = dict.c;
		var left = dict.d;
		var lColor = left.a;
		var lLeft = left.d;
		var right = dict.e;
		if (lColor === 1) {
			if ((lLeft.$ === -1) && (!lLeft.a)) {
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
				if (_v4.$ === -1) {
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
		if (dict.$ === -2) {
			return $elm$core$Dict$RBEmpty_elm_builtin;
		} else {
			var color = dict.a;
			var key = dict.b;
			var value = dict.c;
			var left = dict.d;
			var right = dict.e;
			if (_Utils_cmp(targetKey, key) < 0) {
				if ((left.$ === -1) && (left.a === 1)) {
					var _v4 = left.a;
					var lLeft = left.d;
					if ((lLeft.$ === -1) && (!lLeft.a)) {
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
						if (_v7.$ === -1) {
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
		if (dict.$ === -1) {
			var color = dict.a;
			var key = dict.b;
			var value = dict.c;
			var left = dict.d;
			var right = dict.e;
			if (_Utils_eq(targetKey, key)) {
				var _v1 = $elm$core$Dict$getMin(right);
				if (_v1.$ === -1) {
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
		if ((_v0.$ === -1) && (!_v0.a)) {
			var _v1 = _v0.a;
			var k = _v0.b;
			var v = _v0.c;
			var l = _v0.d;
			var r = _v0.e;
			return A5($elm$core$Dict$RBNode_elm_builtin, 1, k, v, l, r);
		} else {
			var x = _v0;
			return x;
		}
	});
var $elm$core$Dict$update = F3(
	function (targetKey, alter, dictionary) {
		var _v0 = alter(
			A2($elm$core$Dict$get, targetKey, dictionary));
		if (!_v0.$) {
			var value = _v0.a;
			return A3($elm$core$Dict$insert, targetKey, value, dictionary);
		} else {
			return A2($elm$core$Dict$remove, targetKey, dictionary);
		}
	});
var $elm$core$Basics$composeR = F3(
	function (f, g, x) {
		return g(
			f(x));
	});
var $elm$http$Http$expectStringResponse = F2(
	function (toMsg, toResult) {
		return A3(
			_Http_expect,
			'',
			$elm$core$Basics$identity,
			A2($elm$core$Basics$composeR, toResult, toMsg));
	});
var $elm$http$Http$BadBody = function (a) {
	return {$: 4, a: a};
};
var $elm$http$Http$BadStatus = function (a) {
	return {$: 3, a: a};
};
var $elm$http$Http$BadUrl = function (a) {
	return {$: 0, a: a};
};
var $elm$http$Http$NetworkError = {$: 2};
var $elm$http$Http$Timeout = {$: 1};
var $elm$core$Result$mapError = F2(
	function (f, result) {
		if (!result.$) {
			var v = result.a;
			return $elm$core$Result$Ok(v);
		} else {
			var e = result.a;
			return $elm$core$Result$Err(
				f(e));
		}
	});
var $elm$http$Http$resolve = F2(
	function (toResult, response) {
		switch (response.$) {
			case 0:
				var url = response.a;
				return $elm$core$Result$Err(
					$elm$http$Http$BadUrl(url));
			case 1:
				return $elm$core$Result$Err($elm$http$Http$Timeout);
			case 2:
				return $elm$core$Result$Err($elm$http$Http$NetworkError);
			case 3:
				var metadata = response.a;
				return $elm$core$Result$Err(
					$elm$http$Http$BadStatus(metadata.hu));
			default:
				var body = response.b;
				return A2(
					$elm$core$Result$mapError,
					$elm$http$Http$BadBody,
					toResult(body));
		}
	});
var $elm$http$Http$expectString = function (toMsg) {
	return A2(
		$elm$http$Http$expectStringResponse,
		toMsg,
		$elm$http$Http$resolve($elm$core$Result$Ok));
};
var $author$project$Main$GotTrainingCourtLog = F4(
	function (a, b, c, d) {
		return {$: 3, a: a, b: b, c: c, d: d};
	});
var $elm$http$Http$emptyBody = _Http_emptyBody;
var $elm$http$Http$expectJson = F2(
	function (toMsg, decoder) {
		return A2(
			$elm$http$Http$expectStringResponse,
			toMsg,
			$elm$http$Http$resolve(
				function (string) {
					return A2(
						$elm$core$Result$mapError,
						$elm$json$Json$Decode$errorToString,
						A2($elm$json$Json$Decode$decodeString, decoder, string));
				}));
	});
var $elm$http$Http$Header = F2(
	function (a, b) {
		return {$: 0, a: a, b: b};
	});
var $elm$http$Http$header = $elm$http$Http$Header;
var $elm$json$Json$Decode$index = _Json_decodeIndex;
var $elm$http$Http$Request = function (a) {
	return {$: 1, a: a};
};
var $elm$http$Http$State = F2(
	function (reqs, subs) {
		return {fX: reqs, f6: subs};
	});
var $elm$http$Http$init = $elm$core$Task$succeed(
	A2($elm$http$Http$State, $elm$core$Dict$empty, _List_Nil));
var $elm$core$Process$kill = _Scheduler_kill;
var $elm$core$Process$spawn = _Scheduler_spawn;
var $elm$http$Http$updateReqs = F3(
	function (router, cmds, reqs) {
		updateReqs:
		while (true) {
			if (!cmds.b) {
				return $elm$core$Task$succeed(reqs);
			} else {
				var cmd = cmds.a;
				var otherCmds = cmds.b;
				if (!cmd.$) {
					var tracker = cmd.a;
					var _v2 = A2($elm$core$Dict$get, tracker, reqs);
					if (_v2.$ === 1) {
						var $temp$router = router,
							$temp$cmds = otherCmds,
							$temp$reqs = reqs;
						router = $temp$router;
						cmds = $temp$cmds;
						reqs = $temp$reqs;
						continue updateReqs;
					} else {
						var pid = _v2.a;
						return A2(
							$elm$core$Task$andThen,
							function (_v3) {
								return A3(
									$elm$http$Http$updateReqs,
									router,
									otherCmds,
									A2($elm$core$Dict$remove, tracker, reqs));
							},
							$elm$core$Process$kill(pid));
					}
				} else {
					var req = cmd.a;
					return A2(
						$elm$core$Task$andThen,
						function (pid) {
							var _v4 = req.hB;
							if (_v4.$ === 1) {
								return A3($elm$http$Http$updateReqs, router, otherCmds, reqs);
							} else {
								var tracker = _v4.a;
								return A3(
									$elm$http$Http$updateReqs,
									router,
									otherCmds,
									A3($elm$core$Dict$insert, tracker, pid, reqs));
							}
						},
						$elm$core$Process$spawn(
							A3(
								_Http_toTask,
								router,
								$elm$core$Platform$sendToApp(router),
								req)));
				}
			}
		}
	});
var $elm$http$Http$onEffects = F4(
	function (router, cmds, subs, state) {
		return A2(
			$elm$core$Task$andThen,
			function (reqs) {
				return $elm$core$Task$succeed(
					A2($elm$http$Http$State, reqs, subs));
			},
			A3($elm$http$Http$updateReqs, router, cmds, state.fX));
	});
var $elm$http$Http$maybeSend = F4(
	function (router, desiredTracker, progress, _v0) {
		var actualTracker = _v0.a;
		var toMsg = _v0.b;
		return _Utils_eq(desiredTracker, actualTracker) ? $elm$core$Maybe$Just(
			A2(
				$elm$core$Platform$sendToApp,
				router,
				toMsg(progress))) : $elm$core$Maybe$Nothing;
	});
var $elm$http$Http$onSelfMsg = F3(
	function (router, _v0, state) {
		var tracker = _v0.a;
		var progress = _v0.b;
		return A2(
			$elm$core$Task$andThen,
			function (_v1) {
				return $elm$core$Task$succeed(state);
			},
			$elm$core$Task$sequence(
				A2(
					$elm$core$List$filterMap,
					A3($elm$http$Http$maybeSend, router, tracker, progress),
					state.f6)));
	});
var $elm$http$Http$Cancel = function (a) {
	return {$: 0, a: a};
};
var $elm$http$Http$cmdMap = F2(
	function (func, cmd) {
		if (!cmd.$) {
			var tracker = cmd.a;
			return $elm$http$Http$Cancel(tracker);
		} else {
			var r = cmd.a;
			return $elm$http$Http$Request(
				{
					gr: r.gr,
					cL: r.cL,
					a5: A2(_Http_mapExpect, func, r.a5),
					gX: r.gX,
					cw: r.cw,
					hz: r.hz,
					hB: r.hB,
					J: r.J
				});
		}
	});
var $elm$http$Http$MySub = F2(
	function (a, b) {
		return {$: 0, a: a, b: b};
	});
var $elm$http$Http$subMap = F2(
	function (func, _v0) {
		var tracker = _v0.a;
		var toMsg = _v0.b;
		return A2(
			$elm$http$Http$MySub,
			tracker,
			A2($elm$core$Basics$composeR, toMsg, func));
	});
_Platform_effectManagers['Http'] = _Platform_createManager($elm$http$Http$init, $elm$http$Http$onEffects, $elm$http$Http$onSelfMsg, $elm$http$Http$cmdMap, $elm$http$Http$subMap);
var $elm$http$Http$command = _Platform_leaf('Http');
var $elm$http$Http$subscription = _Platform_leaf('Http');
var $elm$http$Http$request = function (r) {
	return $elm$http$Http$command(
		$elm$http$Http$Request(
			{gr: false, cL: r.cL, a5: r.a5, gX: r.gX, cw: r.cw, hz: r.hz, hB: r.hB, J: r.J}));
};
var $author$project$Main$trainingCourtAnonKey = 'eyJhbGciOiJIUzI1NiIsInR5cCI6IkpXVCJ9.eyJpc3MiOiJzdXBhYmFzZSIsInJlZiI6Inl1cnV2cGJnc3VrcWlhZWR1YWF5Iiwicm9sZSI6ImFub24iLCJpYXQiOjE3MjM2NDA2MDcsImV4cCI6MjAzOTIxNjYwN30.GtRRwMpiMMmbcpUci9xXqthWhgL5daKvsUZUaRgFPkI';
var $author$project$Main$trainingCourtSupabaseUrl = 'https://yuruvpbgsukqiaeduaay.supabase.co';
var $author$project$Main$fetchTrainingCourtLog = F4(
	function (uuid, idx, gIdx, flip) {
		return $elm$http$Http$request(
			{
				cL: $elm$http$Http$emptyBody,
				a5: A2(
					$elm$http$Http$expectJson,
					A3($author$project$Main$GotTrainingCourtLog, idx, gIdx, flip),
					A2(
						$elm$json$Json$Decode$index,
						0,
						A2($elm$json$Json$Decode$field, 'log', $elm$json$Json$Decode$string))),
				gX: _List_fromArray(
					[
						A2($elm$http$Http$header, 'apikey', $author$project$Main$trainingCourtAnonKey),
						A2($elm$http$Http$header, 'Authorization', 'Bearer ' + $author$project$Main$trainingCourtAnonKey)
					]),
				cw: 'GET',
				hz: $elm$core$Maybe$Nothing,
				hB: $elm$core$Maybe$Nothing,
				J: $author$project$Main$trainingCourtSupabaseUrl + ('/rest/v1/logs?select=log&id=eq.' + uuid)
			});
	});
var $elm$http$Http$get = function (r) {
	return $elm$http$Http$request(
		{cL: $elm$http$Http$emptyBody, a5: r.a5, gX: _List_Nil, cw: 'GET', hz: $elm$core$Maybe$Nothing, hB: $elm$core$Maybe$Nothing, J: r.J});
};
var $elm$core$Platform$Cmd$batch = _Platform_batch;
var $elm$core$Platform$Cmd$none = $elm$core$Platform$Cmd$batch(_List_Nil);
var $elm$core$List$head = function (list) {
	if (list.b) {
		var x = list.a;
		var xs = list.b;
		return $elm$core$Maybe$Just(x);
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $elm$core$Maybe$withDefault = F2(
	function (_default, maybe) {
		if (!maybe.$) {
			var value = maybe.a;
			return value;
		} else {
			return _default;
		}
	});
var $author$project$Main$trainingCourtLogId = function (url) {
	var _v0 = A2($elm$core$String$split, 'trainingcourt.app/ptcg/logs/', url);
	if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
		var _v1 = _v0.b;
		var rest = _v1.a;
		var uuid = A2(
			$elm$core$Maybe$withDefault,
			'',
			$elm$core$List$head(
				A2($elm$core$String$split, '?', rest)));
		return $elm$core$String$isEmpty(uuid) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(uuid);
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$CardSource$languages = _List_fromArray(
	[
		_Utils_Tuple2('de', 'Deutsch'),
		_Utils_Tuple2('en', 'English'),
		_Utils_Tuple2('es', 'Español'),
		_Utils_Tuple2('fr', 'Français'),
		_Utils_Tuple2('it', 'Italiano'),
		_Utils_Tuple2('ptbr', 'Português')
	]);
var $elm$core$List$member = F2(
	function (x, xs) {
		return A2(
			$elm$core$List$any,
			function (a) {
				return _Utils_eq(a, x);
			},
			xs);
	});
var $author$project$Main$validLanguage = function (code) {
	return A2(
		$elm$core$List$member,
		code,
		A2($elm$core$List$map, $elm$core$Tuple$first, $author$project$CardSource$languages)) ? code : 'en';
};
var $author$project$Main$init = function (flags) {
	var url = $elm$core$String$trim(flags.fW);
	if ($elm$core$String$isEmpty(url)) {
		return _Utils_Tuple2(
			A3(
				$author$project$Main$EnteringUrl,
				'',
				$author$project$Main$validLanguage(flags.i),
				$author$project$Main$decodeDecklists(flags.ad)),
			$elm$core$Platform$Cmd$none);
	} else {
		var ctx = {
			h: $author$project$Main$decodeChoices(flags.h),
			aF: flags.aF,
			ad: $author$project$Main$decodeDecklists(flags.ad),
			m: flags.m,
			i: $author$project$Main$validLanguage(flags.i)
		};
		var _v0 = $author$project$Main$trainingCourtLogId(url);
		if (!_v0.$) {
			var uuid = _v0.a;
			return _Utils_Tuple2(
				A4($author$project$Main$Loading, url, flags.c8, flags.W, ctx),
				A4($author$project$Main$fetchTrainingCourtLog, uuid, flags.c8, flags.W, flags.m));
		} else {
			return _Utils_Tuple2(
				A4($author$project$Main$Loading, url, flags.c8, flags.W, ctx),
				$elm$http$Http$get(
					{
						a5: $elm$http$Http$expectString($author$project$Main$GotReplay),
						J: url
					}));
		}
	}
};
var $elm$json$Json$Decode$int = _Json_decodeInt;
var $elm$browser$Browser$Events$Document = 0;
var $elm$browser$Browser$Events$MySub = F3(
	function (a, b, c) {
		return {$: 0, a: a, b: b, c: c};
	});
var $elm$browser$Browser$Events$State = F2(
	function (subs, pids) {
		return {fI: pids, f6: subs};
	});
var $elm$browser$Browser$Events$init = $elm$core$Task$succeed(
	A2($elm$browser$Browser$Events$State, _List_Nil, $elm$core$Dict$empty));
var $elm$browser$Browser$Events$nodeToKey = function (node) {
	if (!node) {
		return 'd_';
	} else {
		return 'w_';
	}
};
var $elm$browser$Browser$Events$addKey = function (sub) {
	var node = sub.a;
	var name = sub.b;
	return _Utils_Tuple2(
		_Utils_ap(
			$elm$browser$Browser$Events$nodeToKey(node),
			name),
		sub);
};
var $elm$core$Dict$foldl = F3(
	function (func, acc, dict) {
		foldl:
		while (true) {
			if (dict.$ === -2) {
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
var $elm$core$Dict$merge = F6(
	function (leftStep, bothStep, rightStep, leftDict, rightDict, initialResult) {
		var stepState = F3(
			function (rKey, rValue, _v0) {
				stepState:
				while (true) {
					var list = _v0.a;
					var result = _v0.b;
					if (!list.b) {
						return _Utils_Tuple2(
							list,
							A3(rightStep, rKey, rValue, result));
					} else {
						var _v2 = list.a;
						var lKey = _v2.a;
						var lValue = _v2.b;
						var rest = list.b;
						if (_Utils_cmp(lKey, rKey) < 0) {
							var $temp$rKey = rKey,
								$temp$rValue = rValue,
								$temp$_v0 = _Utils_Tuple2(
								rest,
								A3(leftStep, lKey, lValue, result));
							rKey = $temp$rKey;
							rValue = $temp$rValue;
							_v0 = $temp$_v0;
							continue stepState;
						} else {
							if (_Utils_cmp(lKey, rKey) > 0) {
								return _Utils_Tuple2(
									list,
									A3(rightStep, rKey, rValue, result));
							} else {
								return _Utils_Tuple2(
									rest,
									A4(bothStep, lKey, lValue, rValue, result));
							}
						}
					}
				}
			});
		var _v3 = A3(
			$elm$core$Dict$foldl,
			stepState,
			_Utils_Tuple2(
				$elm$core$Dict$toList(leftDict),
				initialResult),
			rightDict);
		var leftovers = _v3.a;
		var intermediateResult = _v3.b;
		return A3(
			$elm$core$List$foldl,
			F2(
				function (_v4, result) {
					var k = _v4.a;
					var v = _v4.b;
					return A3(leftStep, k, v, result);
				}),
			intermediateResult,
			leftovers);
	});
var $elm$browser$Browser$Events$Event = F2(
	function (key, event) {
		return {dA: event, bX: key};
	});
var $elm$browser$Browser$Events$spawn = F3(
	function (router, key, _v0) {
		var node = _v0.a;
		var name = _v0.b;
		var actualNode = function () {
			if (!node) {
				return _Browser_doc;
			} else {
				return _Browser_window;
			}
		}();
		return A2(
			$elm$core$Task$map,
			function (value) {
				return _Utils_Tuple2(key, value);
			},
			A3(
				_Browser_on,
				actualNode,
				name,
				function (event) {
					return A2(
						$elm$core$Platform$sendToSelf,
						router,
						A2($elm$browser$Browser$Events$Event, key, event));
				}));
	});
var $elm$core$Dict$union = F2(
	function (t1, t2) {
		return A3($elm$core$Dict$foldl, $elm$core$Dict$insert, t2, t1);
	});
var $elm$browser$Browser$Events$onEffects = F3(
	function (router, subs, state) {
		var stepRight = F3(
			function (key, sub, _v6) {
				var deads = _v6.a;
				var lives = _v6.b;
				var news = _v6.c;
				return _Utils_Tuple3(
					deads,
					lives,
					A2(
						$elm$core$List$cons,
						A3($elm$browser$Browser$Events$spawn, router, key, sub),
						news));
			});
		var stepLeft = F3(
			function (_v4, pid, _v5) {
				var deads = _v5.a;
				var lives = _v5.b;
				var news = _v5.c;
				return _Utils_Tuple3(
					A2($elm$core$List$cons, pid, deads),
					lives,
					news);
			});
		var stepBoth = F4(
			function (key, pid, _v2, _v3) {
				var deads = _v3.a;
				var lives = _v3.b;
				var news = _v3.c;
				return _Utils_Tuple3(
					deads,
					A3($elm$core$Dict$insert, key, pid, lives),
					news);
			});
		var newSubs = A2($elm$core$List$map, $elm$browser$Browser$Events$addKey, subs);
		var _v0 = A6(
			$elm$core$Dict$merge,
			stepLeft,
			stepBoth,
			stepRight,
			state.fI,
			$elm$core$Dict$fromList(newSubs),
			_Utils_Tuple3(_List_Nil, $elm$core$Dict$empty, _List_Nil));
		var deadPids = _v0.a;
		var livePids = _v0.b;
		var makeNewPids = _v0.c;
		return A2(
			$elm$core$Task$andThen,
			function (pids) {
				return $elm$core$Task$succeed(
					A2(
						$elm$browser$Browser$Events$State,
						newSubs,
						A2(
							$elm$core$Dict$union,
							livePids,
							$elm$core$Dict$fromList(pids))));
			},
			A2(
				$elm$core$Task$andThen,
				function (_v1) {
					return $elm$core$Task$sequence(makeNewPids);
				},
				$elm$core$Task$sequence(
					A2($elm$core$List$map, $elm$core$Process$kill, deadPids))));
	});
var $elm$browser$Browser$Events$onSelfMsg = F3(
	function (router, _v0, state) {
		var key = _v0.bX;
		var event = _v0.dA;
		var toMessage = function (_v2) {
			var subKey = _v2.a;
			var _v3 = _v2.b;
			var node = _v3.a;
			var name = _v3.b;
			var decoder = _v3.c;
			return _Utils_eq(subKey, key) ? A2(_Browser_decodeEvent, decoder, event) : $elm$core$Maybe$Nothing;
		};
		var messages = A2($elm$core$List$filterMap, toMessage, state.f6);
		return A2(
			$elm$core$Task$andThen,
			function (_v1) {
				return $elm$core$Task$succeed(state);
			},
			$elm$core$Task$sequence(
				A2(
					$elm$core$List$map,
					$elm$core$Platform$sendToApp(router),
					messages)));
	});
var $elm$browser$Browser$Events$subMap = F2(
	function (func, _v0) {
		var node = _v0.a;
		var name = _v0.b;
		var decoder = _v0.c;
		return A3(
			$elm$browser$Browser$Events$MySub,
			node,
			name,
			A2($elm$json$Json$Decode$map, func, decoder));
	});
_Platform_effectManagers['Browser.Events'] = _Platform_createManager($elm$browser$Browser$Events$init, $elm$browser$Browser$Events$onEffects, $elm$browser$Browser$Events$onSelfMsg, 0, $elm$browser$Browser$Events$subMap);
var $elm$browser$Browser$Events$subscription = _Platform_leaf('Browser.Events');
var $elm$browser$Browser$Events$on = F3(
	function (node, name, decoder) {
		return $elm$browser$Browser$Events$subscription(
			A3($elm$browser$Browser$Events$MySub, node, name, decoder));
	});
var $elm$browser$Browser$Events$onKeyDown = A2($elm$browser$Browser$Events$on, 0, 'keydown');
var $author$project$Main$onSwipe = _Platform_incomingPort('onSwipe', $elm$json$Json$Decode$string);
var $author$project$Main$CardNotFound = function (a) {
	return {$: 5, a: a};
};
var $author$project$Main$CloseCard = {$: 32};
var $author$project$Main$DeckPile = function (a) {
	return {$: 2, a: a};
};
var $author$project$Main$DiscardPile = {$: 0};
var $author$project$Main$Failed = F2(
	function (a, b) {
		return {$: 4, a: a, b: b};
	});
var $author$project$Main$FetchingCard = F2(
	function (a, b) {
		return {$: 0, a: a, b: b};
	});
var $author$project$Main$FetchingMove = F2(
	function (a, b) {
		return {$: 1, a: a, b: b};
	});
var $author$project$Main$KnownTab = 0;
var $author$project$Main$Loaded = F7(
	function (a, b, c, d, e, f, g) {
		return {$: 3, a: a, b: b, c: c, d: d, e: e, f: f, g: g};
	});
var $author$project$Main$NextSection = {$: 6};
var $author$project$Main$PrevSection = {$: 5};
var $author$project$Main$PrizePile = {$: 1};
var $author$project$Main$Retrying = F4(
	function (a, b, c, d) {
		return {$: 2, a: a, b: b, c: c, d: d};
	});
var $author$project$Main$ShowingBoardImage = {$: 9};
var $author$project$Main$ShowingCard = F2(
	function (a, b) {
		return {$: 2, a: a, b: b};
	});
var $author$project$Main$ShowingDamageInfo = function (a) {
	return {$: 4, a: a};
};
var $author$project$Main$ShowingHalves = function (a) {
	return {$: 8, a: a};
};
var $author$project$Main$ShowingMove = F2(
	function (a, b) {
		return {$: 3, a: a, b: b};
	});
var $author$project$Main$ShowingPile = F3(
	function (a, b, c) {
		return {$: 6, a: a, b: b, c: c};
	});
var $author$project$Main$ShowingStack = F2(
	function (a, b) {
		return {$: 7, a: a, b: b};
	});
var $author$project$Main$StackStep = function (a) {
	return {$: 19, a: a};
};
var $elm$core$Maybe$andThen = F2(
	function (callback, maybeValue) {
		if (!maybeValue.$) {
			var value = maybeValue.a;
			return callback(value);
		} else {
			return $elm$core$Maybe$Nothing;
		}
	});
var $author$project$Main$apiCardToCardData = function (card) {
	return {
		ev: A2(
			$elm$core$List$map,
			function (a) {
				return {dh: 'Ability', aQ: a.gd, bx: a.bx};
			},
			card.ev),
		eC: A2(
			$elm$core$List$map,
			function (a) {
				return {eQ: a.eQ, gJ: a.gJ, aQ: a.gd, bx: a.bx};
			},
			card.eC),
		eK: $elm$core$Maybe$Just(card.eK),
		ae: $elm$core$Maybe$Just(card.fm),
		b_: $elm$core$Maybe$Nothing,
		bx: $elm$core$Maybe$Just(card.bx),
		fU: card.fU,
		c: card.c,
		bE: (card.eK === 'pokemon') ? $elm$core$Maybe$Just(
			{
				e4: card.e4,
				fl: card.fl,
				fZ: A2(
					$elm$core$Maybe$map,
					function (m) {
						return {gR: m.gR, hE: m.hE};
					},
					card.fZ),
				c2: card.f$,
				gh: card.gh,
				gj: A2(
					$elm$core$Maybe$map,
					function (m) {
						return {gR: m.gR, hE: m.hE};
					},
					card.gj)
			}) : $elm$core$Maybe$Nothing,
		f8: card.f8
	};
};
var $elm$core$String$replace = F3(
	function (before, after, string) {
		return A2(
			$elm$core$String$join,
			after,
			A2($elm$core$String$split, before, string));
	});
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
var $author$project$Main$basicEnergyImageUrl = function (name) {
	return A2(
		$elm$core$Maybe$map,
		function (n) {
			return 'https://images.pokedata.ovh/en/SVE/' + $elm$core$String$fromInt(n);
		},
		$author$project$CardSource$energyTypeNumber(name));
};
var $author$project$Main$basicEnergyCardData = function (name) {
	return A2(
		$elm$core$Maybe$map,
		function (u) {
			return {
				ev: _List_Nil,
				eC: _List_Nil,
				eK: $elm$core$Maybe$Just('energy'),
				ae: $elm$core$Maybe$Just(u),
				b_: $elm$core$Maybe$Nothing,
				bx: $elm$core$Maybe$Just(name),
				fU: $elm$core$Maybe$Nothing,
				c: $elm$core$Maybe$Nothing,
				bE: $elm$core$Maybe$Nothing,
				f8: _List_fromArray(
					['Basic Energy'])
			};
		},
		$author$project$Main$basicEnergyImageUrl(name));
};
var $elm$core$Basics$min = F2(
	function (x, y) {
		return (_Utils_cmp(x, y) < 0) ? x : y;
	});
var $author$project$Main$clampIndex = F2(
	function (items, index) {
		return A2(
			$elm$core$Basics$max,
			0,
			A2(
				$elm$core$Basics$min,
				$elm$core$List$length(items) - 1,
				index));
	});
var $author$project$Main$currentChoices = function (model) {
	switch (model.$) {
		case 1:
			var ctx = model.d;
			return ctx.h;
		case 2:
			var ctx = model.d;
			return ctx.h;
		case 3:
			var ctx = model.g;
			return ctx.h;
		default:
			return $elm$core$Dict$empty;
	}
};
var $author$project$Main$currentDebug = function (model) {
	switch (model.$) {
		case 1:
			var ctx = model.d;
			return ctx.aF;
		case 2:
			var ctx = model.d;
			return ctx.aF;
		case 3:
			var ctx = model.g;
			return ctx.aF;
		default:
			return false;
	}
};
var $author$project$Main$currentDecklists = function (model) {
	switch (model.$) {
		case 0:
			var decklists = model.c;
			return decklists;
		case 1:
			var ctx = model.d;
			return ctx.ad;
		case 2:
			var ctx = model.d;
			return ctx.ad;
		case 3:
			var ctx = model.g;
			return ctx.ad;
		default:
			return $elm$core$Dict$empty;
	}
};
var $author$project$Main$currentFlipOpponent = function (model) {
	switch (model.$) {
		case 1:
			var ctx = model.d;
			return ctx.m;
		case 2:
			var ctx = model.d;
			return ctx.m;
		case 3:
			var ctx = model.g;
			return ctx.m;
		default:
			return false;
	}
};
var $author$project$Main$currentLanguage = function (model) {
	switch (model.$) {
		case 0:
			var language = model.b;
			return language;
		case 1:
			var ctx = model.d;
			return ctx.i;
		case 2:
			var ctx = model.d;
			return ctx.i;
		case 3:
			var ctx = model.g;
			return ctx.i;
		default:
			return 'en';
	}
};
var $author$project$Main$currentUrl = function (model) {
	switch (model.$) {
		case 0:
			var url = model.a;
			return url;
		case 1:
			var url = model.a;
			return url;
		case 2:
			var url = model.a;
			return url;
		case 3:
			var url = model.a;
			return url;
		default:
			var url = model.a;
			return url;
	}
};
var $author$project$CardSource$ApiMatchup = F2(
	function (energy, value) {
		return {gR: energy, hE: value};
	});
var $author$project$CardSource$andMap = $elm$json$Json$Decode$map2($elm$core$Basics$apR);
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
var $elm$json$Json$Decode$list = _Json_decodeList;
var $elm$json$Json$Decode$oneOf = _Json_oneOf;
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
				eQ: cost,
				gJ: damage,
				bx: name,
				gd: $author$project$CardSource$cleanText(text)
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
var $elm$core$String$toLower = _String_toLower;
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
																																			ev: abilities,
																																			eC: attacks,
																																			eK: category,
																																			e4: evolves,
																																			fl: hp,
																																			fm: image,
																																			bX: $elm$core$String$toLower(set) + ('|' + number),
																																			bx: $author$project$CardSource$sanitiseName(name),
																																			fU: regulation,
																																			fZ: resistance,
																																			f$: retreat,
																																			c: A2($elm$core$Maybe$map, $author$project$CardSource$cleanText, rule),
																																			f8: (_Utils_eq(
																																				rarity,
																																				$elm$core$Maybe$Just('Ace')) && (!A2($elm$core$List$member, 'ACE SPEC', subtypes))) ? _Utils_ap(
																																				subtypes,
																																				_List_fromArray(
																																					['ACE SPEC'])) : subtypes,
																																			gh: types,
																																			gj: weakness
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
var $elm$core$Result$toMaybe = function (result) {
	if (!result.$) {
		var v = result.a;
		return $elm$core$Maybe$Just(v);
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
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
										gC: _Utils_ap(
											pokemon,
											_Utils_ap(trainer, energy)),
										e3: errors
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
						{gC: _List_Nil, e3: _List_Nil})
					])),
			body));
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
var $elm$core$List$sortBy = _List_sortBy;
var $author$project$Main$encodeChoices = function (choices) {
	return A2(
		$elm$core$String$join,
		',',
		A2(
			$elm$core$List$map,
			function (_v0) {
				var k = _v0.a;
				var v = _v0.b;
				return k + (':' + $elm$core$String$fromInt(v));
			},
			A2(
				$elm$core$List$sortBy,
				$elm$core$Tuple$first,
				$elm$core$Dict$toList(choices))));
};
var $author$project$CardSource$energyLookup = function (card) {
	return A2(
		$elm$core$Maybe$map,
		function (n) {
			return {
				bX: 'sve|' + $elm$core$String$fromInt(n),
				dU: '1 X SVE ' + $elm$core$String$fromInt(n)
			};
		},
		$author$project$CardSource$energyTypeNumber(card.bx));
};
var $author$project$Main$GotCards = F2(
	function (a, b) {
		return {$: 28, a: a, b: b};
	});
var $author$project$Main$cardEndpoint = 'https://pokedata.ovh/decklist/';
var $elm$core$List$isEmpty = function (xs) {
	if (!xs.b) {
		return true;
	} else {
		return false;
	}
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
				bX: $elm$core$String$toLower(set) + ('|' + num),
				dU: '1 X ' + (set + (' ' + num))
			};
		},
		$author$project$CardSource$splitId(card.bt));
};
var $elm$http$Http$post = function (r) {
	return $elm$http$Http$request(
		{cL: r.cL, a5: r.a5, gX: _List_Nil, cw: 'POST', hz: $elm$core$Maybe$Nothing, hB: $elm$core$Maybe$Nothing, J: r.J});
};
var $elm$url$Url$percentEncode = _Url_percentEncode;
var $author$project$CardSource$requestBody = F2(
	function (lang, lines) {
		return 'decklist=' + ($elm$url$Url$percentEncode(
			A2($elm$core$String$join, '\n', lines)) + ('&lang=' + lang));
	});
var $elm$http$Http$stringBody = _Http_pair;
var $author$project$Main$uniqueStrings = A2(
	$elm$core$List$foldl,
	F2(
		function (x, acc) {
			return A2($elm$core$List$member, x, acc) ? acc : _Utils_ap(
				acc,
				_List_fromArray(
					[x]));
		}),
	_List_Nil);
var $author$project$Main$fetchCards = function (refs) {
	var lines = $author$project$Main$uniqueStrings(
		A2(
			$elm$core$List$map,
			function ($) {
				return $.dU;
			},
			A2($elm$core$List$filterMap, $author$project$CardSource$lookupFor, refs)));
	return $elm$core$List$isEmpty(lines) ? $elm$core$Platform$Cmd$none : $elm$http$Http$post(
		{
			cL: A2(
				$elm$http$Http$stringBody,
				'application/x-www-form-urlencoded',
				A2($author$project$CardSource$requestBody, 'en', lines)),
			a5: $elm$http$Http$expectString(
				$author$project$Main$GotCards(refs)),
			J: $author$project$Main$cardEndpoint
		});
};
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
				return (c === ' ') || (c === '\t');
			},
			$elm$core$String$uncons(text)));
};
var $elm$core$String$cons = _String_cons;
var $author$project$Odds$takeDigits = function (text) {
	var _v0 = $elm$core$String$uncons(text);
	if (!_v0.$) {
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
		if (!_v2.$) {
			var _v3 = _v2.a;
			var x = _v3.a;
			var more = _v3.b;
			return (((x === 'x') || (x === 'X')) && $author$project$Odds$startsWithSpace(more)) ? $elm$core$Maybe$Just(
				$elm$core$String$trim(more)) : $elm$core$Maybe$Nothing;
		} else {
			return $elm$core$Maybe$Nothing;
		}
	}();
	if (digits === '') {
		return $elm$core$Maybe$Nothing;
	} else {
		var _v0 = _Utils_Tuple2(afterX, plain);
		if (!_v0.a.$) {
			var name = _v0.a.a;
			return A2($author$project$Odds$finish, digits, name);
		} else {
			if (!_v0.b.$) {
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
				return (c >= 'a') && (c <= 'z');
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
				return $elm$core$Char$isAlphaNum(c) || (c === '-');
			},
			w)));
	};
	var isNumber = function (w) {
		var _v3 = $elm$core$String$uncons(
			$elm$core$String$reverse(w));
		if (!_v3.$) {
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
var $author$project$Odds$decklistLines = function (text) {
	return A2(
		$elm$core$List$filterMap,
		function (raw) {
			var line = $elm$core$String$trim(raw);
			return ((line === '') || (A2($elm$core$String$startsWith, '#', line) || (A2($elm$core$String$startsWith, '//', line) || $author$project$Odds$isHeader(line)))) ? $elm$core$Maybe$Nothing : A2(
				$elm$core$Maybe$map,
				function (_v0) {
					var count = _v0.a;
					var name = _v0.b;
					var bare = $elm$core$String$trim(
						$author$project$Odds$withoutSetAndNumber(name));
					return {
						E: count,
						bx: bare,
						fL: function () {
							var _v1 = $elm$core$List$reverse(
								$elm$core$String$words(name));
							if (_v1.b && _v1.b.b) {
								var number = _v1.a;
								var _v2 = _v1.b;
								var set = _v2.a;
								return (!_Utils_eq(
									bare,
									$elm$core$String$trim(name))) ? $elm$core$Maybe$Just(
									_Utils_Tuple2(set, number)) : $elm$core$Maybe$Nothing;
							} else {
								return $elm$core$Maybe$Nothing;
							}
						}()
					};
				},
				$author$project$Odds$countAndName(line));
		},
		$elm$core$String$lines(text));
};
var $author$project$Main$withoutLeadingZeros = function (number) {
	withoutLeadingZeros:
	while (true) {
		var _v0 = $elm$core$String$uncons(number);
		if ((!_v0.$) && ('0' === _v0.a.a)) {
			var _v1 = _v0.a;
			var rest = _v1.b;
			if (rest === '') {
				return number;
			} else {
				var $temp$number = rest;
				number = $temp$number;
				continue withoutLeadingZeros;
			}
		} else {
			return number;
		}
	}
};
var $author$project$Main$deckLineRefs = function (decklist) {
	return A2(
		$elm$core$List$filterMap,
		function (line) {
			return A2(
				$elm$core$Maybe$map,
				function (_v0) {
					var set = _v0.a;
					var number = _v0.b;
					return _Utils_Tuple2(
						{
							bt: $elm$core$String$toLower(set) + ('_' + $author$project$Main$withoutLeadingZeros(number)),
							bx: line.bx
						},
						line.E);
				},
				line.fL);
		},
		$author$project$Odds$decklistLines(decklist));
};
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
var $elm$core$Dict$member = F2(
	function (key, dict) {
		var _v0 = A2($elm$core$Dict$get, key, dict);
		if (!_v0.$) {
			return true;
		} else {
			return false;
		}
	});
var $author$project$Main$fetchDeckCards = F2(
	function (cache, decklist) {
		return $author$project$Main$fetchCards(
			A2(
				$elm$core$List$filter,
				function (ref) {
					return !A2($elm$core$Dict$member, ref.bt, cache);
				},
				A2(
					$elm$core$List$map,
					$elm$core$Tuple$first,
					$author$project$Main$deckLineRefs(decklist))));
	});
var $author$project$Main$GotFallbackCards = F2(
	function (a, b) {
		return {$: 29, a: a, b: b};
	});
var $author$project$CardSource$nameLookup = function (card) {
	return {
		bX: 'name|' + $elm$core$String$toLower(card.bx),
		dU: '1 ' + card.bx
	};
};
var $author$project$Main$fetchFallbackCards = function (refs) {
	var lines = $author$project$Main$uniqueStrings(
		A2(
			$elm$core$List$map,
			function (ref) {
				return A2(
					$elm$core$Maybe$withDefault,
					$author$project$CardSource$nameLookup(ref),
					$author$project$CardSource$energyLookup(ref)).dU;
			},
			refs));
	return $elm$core$List$isEmpty(lines) ? $elm$core$Platform$Cmd$none : $elm$http$Http$post(
		{
			cL: A2(
				$elm$http$Http$stringBody,
				'application/x-www-form-urlencoded',
				A2($author$project$CardSource$requestBody, 'en', lines)),
			a5: $elm$http$Http$expectString(
				$author$project$Main$GotFallbackCards(refs)),
			J: $author$project$Main$cardEndpoint
		});
};
var $author$project$Main$fetchMissingCards = F2(
	function (cache, cards) {
		return $author$project$Main$fetchCards(
			A2(
				$elm$core$List$filter,
				function (c) {
					return !A2($elm$core$Dict$member, c.bt, cache);
				},
				cards));
	});
var $author$project$Main$GotTranslations = F3(
	function (a, b, c) {
		return {$: 31, a: a, b: b, c: c};
	});
var $author$project$Main$orElseMaybe = F2(
	function (fallback, primary) {
		if (!primary.$) {
			return primary;
		} else {
			return fallback;
		}
	});
var $author$project$Main$translationLookup = function (ref) {
	return A2(
		$author$project$Main$orElseMaybe,
		$author$project$CardSource$energyLookup(ref),
		$author$project$CardSource$lookupFor(ref));
};
var $author$project$Main$fetchTranslations = F2(
	function (language, refs) {
		var lines = $author$project$Main$uniqueStrings(
			A2(
				$elm$core$List$map,
				function ($) {
					return $.dU;
				},
				A2($elm$core$List$filterMap, $author$project$Main$translationLookup, refs)));
		return $elm$core$List$isEmpty(lines) ? $elm$core$Platform$Cmd$none : $elm$http$Http$post(
			{
				cL: A2(
					$elm$http$Http$stringBody,
					'application/x-www-form-urlencoded',
					A2($author$project$CardSource$requestBody, language, lines)),
				a5: $elm$http$Http$expectString(
					A2($author$project$Main$GotTranslations, language, refs)),
				J: $author$project$Main$cardEndpoint
			});
	});
var $author$project$Main$httpErrorToString = function (err) {
	switch (err.$) {
		case 0:
			return 'Invalid URL';
		case 1:
			return 'Request timed out';
		case 2:
			return 'Network error — check your connection';
		case 3:
			if (err.a === 404) {
				return 'No replay content found — check the URL';
			} else {
				var status = err.a;
				return 'Server error (' + ($elm$core$String$fromInt(status) + ')');
			}
		default:
			return 'Unexpected response format';
	}
};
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
		$author$project$CardSource$splitId(card.bt));
};
var $author$project$Main$imageOnlyCardData = function (ref) {
	return A2(
		$elm$core$Maybe$map,
		function (url) {
			return {
				ev: _List_Nil,
				eC: _List_Nil,
				eK: $elm$core$Maybe$Nothing,
				ae: $elm$core$Maybe$Just(url),
				b_: $elm$core$Maybe$Nothing,
				bx: $elm$core$Maybe$Just(ref.bx),
				fU: $elm$core$Maybe$Nothing,
				c: $elm$core$Maybe$Nothing,
				bE: $elm$core$Maybe$Nothing,
				f8: _List_Nil
			};
		},
		$author$project$CardSource$exactImageFor(ref));
};
var $elm$core$Dict$isEmpty = function (dict) {
	if (dict.$ === -2) {
		return true;
	} else {
		return false;
	}
};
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
		if (_v0.$ === 1) {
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
			return $elm$core$Char$isAlpha(c) || ($elm$core$Char$isDigit(c) || ((c === '_') || (c === '-')));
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
				{bt: rawId, bx: name}) : $elm$core$Maybe$Nothing;
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		var name = $author$project$Action$extractFirstName(trimmed);
		return $elm$core$String$isEmpty(name) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
			{bt: name, bx: name});
	}
};
var $author$project$Main$cardRefsInContent = function (content) {
	return A3(
		$elm$core$List$foldl,
		F2(
			function (card, _v0) {
				var seen = _v0.a;
				var acc = _v0.b;
				return A2($elm$core$List$member, card.bt, seen) ? _Utils_Tuple2(seen, acc) : _Utils_Tuple2(
					A2($elm$core$List$cons, card.bt, seen),
					_Utils_ap(
						acc,
						_List_fromArray(
							[card])));
			}),
		_Utils_Tuple2(_List_Nil, _List_Nil),
		A2(
			$elm$core$List$filterMap,
			function (segment) {
				return $author$project$Action$parseCardRef('(' + segment);
			},
			A2(
				$elm$core$List$drop,
				1,
				A2($elm$core$String$split, '(', content)))).b;
};
var $author$project$Main$GotSidecarChoices = function (a) {
	return {$: 14, a: a};
};
var $author$project$Main$fetchSidecarChoices = function (url) {
	return A2($elm$core$String$endsWith, '.txt', url) ? $elm$http$Http$get(
		{
			a5: $elm$http$Http$expectString($author$project$Main$GotSidecarChoices),
			J: A2($elm$core$String$dropRight, 4, url) + '.choices'
		}) : $elm$core$Platform$Cmd$none;
};
var $author$project$Replay$emptyState = {bM: $elm$core$Maybe$Nothing, a1: _List_Nil, Z: _List_Nil, cd: 0};
var $author$project$Replay$ResultSection = function (a) {
	return {$: 3, a: a};
};
var $author$project$Replay$TurnSection = F2(
	function (a, b) {
		return {$: 1, a: a, b: b};
	});
var $elm$core$Tuple$pair = F2(
	function (a, b) {
		return _Utils_Tuple2(a, b);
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
					hl: A2(
						$elm$core$String$join,
						' ',
						$elm$core$List$reverse(reasonWords)),
					gm: winner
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
					if (!line.$) {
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
	if (lastResult.$ === 1) {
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
	if (_v0.b && (_v0.a.$ === 1)) {
		var _v1 = _v0.a;
		var turn = _v1.a;
		var lines = _v1.b;
		var rest = _v0.b;
		var _v2 = $author$project$Replay$findMatchResult(lines);
		if (!_v2.$) {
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
	return {$: 2, a: a};
};
var $author$project$Replay$SetupSection = function (a) {
	return {$: 0, a: a};
};
var $author$project$Replay$buildSection = F2(
	function (kind, lines) {
		switch (kind.$) {
			case 0:
				return $author$project$Replay$SetupSection(lines);
			case 1:
				var turn = kind.a;
				return A2($author$project$Replay$TurnSection, turn, lines);
			default:
				return $author$project$Replay$CheckupSection(lines);
		}
	});
var $author$project$Replay$finalizeSections = function (state) {
	var _v0 = state.bM;
	if (_v0.$ === 1) {
		return state.Z;
	} else {
		var kind = _v0.a;
		return _Utils_ap(
			state.Z,
			_List_fromArray(
				[
					A2(
					$author$project$Replay$buildSection,
					kind,
					$elm$core$List$reverse(state.a1))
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
				if (!found.$) {
					return _Utils_Tuple2(waitingFor, found);
				} else {
					switch (line.$) {
						case 0:
							var text = line.a;
							return A2($elm$core$String$endsWith, drawSuffix, text) ? _Utils_Tuple2(
								$elm$core$Maybe$Just(
									A2($elm$core$String$dropRight, suffixLen, text)),
								$elm$core$Maybe$Nothing) : _Utils_Tuple2($elm$core$Maybe$Nothing, $elm$core$Maybe$Nothing);
						case 2:
							if (!waitingFor.$) {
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
	if (sections.b && (!sections.a.$)) {
		var lines = sections.a.a;
		var drawSuffix = ' drew 7 cards for the opening hand.';
		var drewPlayers = A2(
			$elm$core$List$filterMap,
			function (line) {
				if (!line.$) {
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
		if (((!_v1.a.$) && _v1.b.b) && _v1.b.b.b) {
			var red = _v1.a.a;
			var _v2 = _v1.b;
			var p1 = _v2.a;
			var _v3 = _v2.b;
			var p2 = _v3.a;
			return $elm$core$Maybe$Just(
				{
					eG: _Utils_eq(p1, red) ? p2 : p1,
					fS: red
				});
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Replay$KindCheckup = {$: 2};
var $author$project$Replay$KindSetup = {$: 0};
var $author$project$Replay$KindTurn = function (a) {
	return {$: 1, a: a};
};
var $author$project$Replay$BulletLine = function (a) {
	return {$: 2, a: a};
};
var $author$project$Replay$DetailLine = function (a) {
	return {$: 1, a: a};
};
var $author$project$Replay$TopLine = function (a) {
	return {$: 0, a: a};
};
var $author$project$Replay$classifyLine = function (line) {
	return A2($elm$core$String$startsWith, '   •', line) ? $author$project$Replay$BulletLine(
		$elm$core$String$trim(
			A2($elm$core$String$dropLeft, 4, line))) : (A2($elm$core$String$startsWith, '- ', line) ? $author$project$Replay$DetailLine(
		A2($elm$core$String$dropLeft, 2, line)) : $author$project$Replay$TopLine(line));
};
var $author$project$Replay$commitSection = function (state) {
	var _v0 = state.bM;
	if (_v0.$ === 1) {
		return state.Z;
	} else {
		var kind = _v0.a;
		return _Utils_ap(
			state.Z,
			_List_fromArray(
				[
					A2(
					$author$project$Replay$buildSection,
					kind,
					$elm$core$List$reverse(state.a1))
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
						dX: $elm$core$Maybe$Just(n),
						f: A2($elm$core$String$dropRight, 7, playerPart)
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
					dX: $elm$core$Maybe$Nothing,
					f: A2($elm$core$String$dropRight, 7, line)
				});
		} else {
			return $elm$core$Maybe$Nothing;
		}
	}
};
var $author$project$Replay$startSection = F2(
	function (kind, state) {
		return {
			bM: $elm$core$Maybe$Just(kind),
			a1: _List_Nil,
			Z: $author$project$Replay$commitSection(state),
			cd: state.cd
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
				if (!_v0.$) {
					var player = _v0.a.f;
					var maybeNumber = _v0.a.dX;
					var newCount = state.cd + 1;
					var turn = {
						fB: A2($elm$core$Maybe$withDefault, newCount, maybeNumber),
						f: player
					};
					return {
						bM: $elm$core$Maybe$Just(
							$author$project$Replay$KindTurn(turn)),
						a1: _List_Nil,
						Z: $author$project$Replay$commitSection(state),
						cd: newCount
					};
				} else {
					return $elm$core$String$isEmpty(
						$elm$core$String$trim(line)) ? state : _Utils_update(
						state,
						{
							a1: A2(
								$elm$core$List$cons,
								$author$project$Replay$classifyLine(line),
								state.a1)
						});
				}
			}
		}
	});
var $author$project$Replay$orElseMaybe = F2(
	function (fallback, primary) {
		if (!primary.$) {
			return primary;
		} else {
			return fallback;
		}
	});
var $author$project$Replay$resolveTurnPlayers = F2(
	function (maybePlayers, sections) {
		if (maybePlayers.$ === 1) {
			return sections;
		} else {
			var players = maybePlayers.a;
			var other = function (name) {
				return _Utils_eq(name, players.fS) ? players.eG : players.fS;
			};
			var isKnown = function (name) {
				return _Utils_eq(name, players.fS) || _Utils_eq(name, players.eG);
			};
			var actor = function (lines) {
				return $elm$core$List$head(
					A2(
						$elm$core$List$filterMap,
						function (line) {
							if (!line.$) {
								var text = line.a;
								return $elm$core$List$head(
									A2(
										$elm$core$List$filter,
										function (n) {
											return A2($elm$core$String$startsWith, n + ' ', text) || A2($elm$core$String$startsWith, n + '\'s ', text);
										},
										_List_fromArray(
											[players.fS, players.eG])));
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
					if (section.$ === 1) {
						var turn = section.a;
						var lines = section.b;
						var resolved = isKnown(turn.f) ? turn.f : A2(
							$elm$core$Maybe$withDefault,
							turn.f,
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
											{f: resolved}),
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
		y: players,
		Z: A2($author$project$Replay$resolveTurnPlayers, players, sections)
	};
};
var $elm$json$Json$Encode$bool = _Json_wrap;
var $elm$json$Json$Encode$int = _Json_wrap;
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
			_Json_emptyObject(0),
			pairs));
};
var $elm$json$Json$Encode$string = _Json_wrap;
var $author$project$Main$pushUrl = _Platform_outgoingPort(
	'pushUrl',
	function ($) {
		return $elm$json$Json$Encode$object(
			_List_fromArray(
				[
					_Utils_Tuple2(
					'choices',
					$elm$json$Json$Encode$string($.h)),
					_Utils_Tuple2(
					'flipOpponent',
					$elm$json$Json$Encode$bool($.m)),
					_Utils_Tuple2(
					'groupIndex',
					$elm$json$Json$Encode$int($.W)),
					_Utils_Tuple2(
					'index',
					$elm$json$Json$Encode$int($.ct)),
					_Utils_Tuple2(
					'language',
					$elm$json$Json$Encode$string($.i)),
					_Utils_Tuple2(
					'url',
					$elm$json$Json$Encode$string($.J))
				]));
	});
var $author$project$Enrich$asDetailWithBullets = function (g) {
	return {
		bk: g.bk,
		dp: A2(
			$elm$core$List$map,
			function (d) {
				return {bk: d.bk, bB: d.bB};
			},
			g.eX),
		bB: g.bB
	};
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
		return _Utils_eq(a.f, b.f) && _Utils_eq(a.j.bt, b.j.bt);
	});
var $author$project$Enrich$absorb = F2(
	function (prev, g) {
		var _v0 = _Utils_Tuple2(prev.bk, g.bk);
		_v0$5:
		while (true) {
			switch (_v0.a.$) {
				case 20:
					if (_v0.b.$ === 22) {
						var attacker = _v0.a.a.dk;
						var pokemon = _v0.b.a.an;
						return (!_Utils_eq(pokemon.f, attacker.f)) ? $elm$core$Maybe$Just(
							_Utils_update(
								prev,
								{
									eX: _Utils_ap(
										prev.eX,
										_List_fromArray(
											[
												{bk: g.bk, dp: _List_Nil, bB: g.bB}
											]))
								})) : $elm$core$Maybe$Nothing;
					} else {
						break _v0$5;
					}
				case 7:
					if (_v0.b.$ === 7) {
						var a = _v0.a.a;
						var b = _v0.b.a;
						return ($author$project$CardKnowledge$isPairedStadium(a.j.bx) && (_Utils_eq(a.j.bx, b.j.bx) && (_Utils_eq(a.f, b.f) && $elm$core$List$isEmpty(prev.eX)))) ? $elm$core$Maybe$Just(
							_Utils_update(
								prev,
								{
									eX: A2(
										$elm$core$List$cons,
										{bk: g.bk, dp: _List_Nil, bB: g.bB},
										g.eX)
								})) : $elm$core$Maybe$Nothing;
					} else {
						break _v0$5;
					}
				case 41:
					if (_v0.b.$ === 31) {
						var taker = _v0.a.a;
						var added = _v0.b.a;
						return (!_Utils_eq(taker.f, added.f)) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
							_Utils_update(
								prev,
								{
									eX: _Utils_ap(
										prev.eX,
										_List_fromArray(
											[
												{bk: g.bk, dp: _List_Nil, bB: g.bB}
											]))
								}));
					} else {
						break _v0$5;
					}
				case 21:
					switch (_v0.b.$) {
						case 29:
							var pokemon = _v0.a.a.an;
							var info = _v0.b.a;
							return A2($author$project$Enrich$sameCard, pokemon, info.an) ? $elm$core$Maybe$Just(
								_Utils_update(
									prev,
									{
										eX: _Utils_ap(
											prev.eX,
											_List_fromArray(
												[
													$author$project$Enrich$asDetailWithBullets(g)
												]))
									})) : $elm$core$Maybe$Nothing;
						case 30:
							var pokemon = _v0.a.a.an;
							var info = _v0.b.a;
							return A2($author$project$Enrich$sameCard, pokemon, info.an) ? $elm$core$Maybe$Just(
								_Utils_update(
									prev,
									{
										eX: _Utils_ap(
											prev.eX,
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
		return {bk: g.bk, dp: _List_Nil, bB: g.bB};
	};
	var addedCount = function (g) {
		return $elm$core$List$length(
			A2(
				$elm$core$List$filter,
				function (d) {
					var _v12 = d.bk;
					if (_v12.$ === 31) {
						return true;
					} else {
						return false;
					}
				},
				g.eX));
	};
	var _v0 = A3(
		$elm$core$List$foldl,
		F2(
			function (_v1, _v2) {
				var i = _v1.a;
				var g = _v1.b;
				var open = _v2.a;
				var assigned = _v2.b;
				var _v3 = g.bk;
				switch (_v3.$) {
					case 41:
						var player = _v3.a.f;
						var count = _v3.a.E;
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
					case 31:
						var player = _v3.a.f;
						if ($elm$core$List$isEmpty(g.eX)) {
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
					eX: _Utils_ap(
						g.eX,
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
	return {$: 54, a: a};
};
var $author$project$Action$orTry = F2(
	function (second, first) {
		if (!first.$) {
			return first;
		} else {
			return second;
		}
	});
var $author$project$Action$ActiveSpot = 0;
var $author$project$Action$Attached = function (a) {
	return {$: 13, a: a};
};
var $author$project$Action$BenchSpot = 1;
var $author$project$Action$tryAttached = function (raw) {
	if (A2($elm$core$String$contains, ' attached ', raw)) {
		var position = A2($elm$core$String$contains, ' on the Bench.', raw) ? $elm$core$Maybe$Just(1) : (A2($elm$core$String$contains, ' in the Active Spot.', raw) ? $elm$core$Maybe$Just(0) : $elm$core$Maybe$Nothing);
		if (position.$ === 1) {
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
					if ((!_v5.a.$) && (!_v5.b.$)) {
						var itemCard = _v5.a.a;
						var pCard = _v5.b.a;
						var pokemon = {j: pCard, aR: $elm$core$Maybe$Nothing, f: player};
						return $elm$core$Maybe$Just(
							$author$project$Action$Attached(
								{g0: itemCard, f: player, bz: pos, cE: pokemon}));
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
	return {$: 28, a: a};
};
var $author$project$Action$tryCardActivated = function (raw) {
	return A2($elm$core$String$endsWith, ' was activated.', raw) ? A2(
		$elm$core$Maybe$map,
		function (card) {
			return $author$project$Action$CardActivated(
				{j: card});
		},
		$author$project$Action$parseCardRef(raw)) : $elm$core$Maybe$Nothing;
};
var $author$project$Action$CardAddedToHand = function (a) {
	return {$: 31, a: a};
};
var $author$project$Action$tryCardAddedToHandHidden = function (raw) {
	if (A2($elm$core$String$startsWith, 'A card was added to ', raw) && A2($elm$core$String$endsWith, '\'s hand.', raw)) {
		var player = A2(
			$elm$core$String$dropRight,
			8,
			A2($elm$core$String$dropLeft, 20, raw));
		return $elm$core$String$isEmpty(player) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
			$author$project$Action$CardAddedToHand(
				{j: $elm$core$Maybe$Nothing, f: player}));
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
			if (!_v2.$) {
				var card = _v2.a;
				var player = A2($elm$core$String$dropRight, 8, playerHand);
				return $elm$core$Maybe$Just(
					$author$project$Action$CardAddedToHand(
						{
							j: $elm$core$Maybe$Just(card),
							f: player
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
	return {$: 29, a: a};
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
					j: {bt: rawId, bx: name},
					aR: $elm$core$Maybe$Nothing,
					f: player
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
					j: {bt: name, bx: name},
					aR: $elm$core$Maybe$Nothing,
					f: player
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
			if ((!_v2.a.$) && (!_v2.b.$)) {
				var card = _v2.a.a;
				var pokemon = _v2.b.a;
				return $elm$core$Maybe$Just(
					$author$project$Action$CardDiscardedFrom(
						{j: card, an: pokemon}));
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
	return {$: 53, a: a};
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
	return {$: 51, a: a};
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
						hk: $elm$core$String$trimRight(option),
						f: player
					}));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$CoinFlipChoice = function (a) {
	return {$: 0, a: a};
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
					{gF: choice, f: player}));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$CoinFlipResult = function (a) {
	return {$: 52, a: a};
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
							e7: 1,
							fh: (outcome === 'heads') ? 1 : 0,
							f: player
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
					if ((!_v4.a.$) && (!_v4.b.$)) {
						var flipped = _v4.a.a;
						var heads = _v4.b.a;
						return $elm$core$Maybe$Just(
							$author$project$Action$CoinFlipResult(
								{e7: flipped, fh: heads, f: player}));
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
	return {$: 1, a: a};
};
var $author$project$Action$tryCoinTossWon = function (raw) {
	if (A2($elm$core$String$endsWith, ' won the coin toss.', raw)) {
		var player = A2($elm$core$String$dropRight, 19, raw);
		return $elm$core$String$isEmpty(player) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
			$author$project$Action$CoinTossWon(
				{f: player}));
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$ConditionApplied = function (a) {
	return {$: 23, a: a};
};
var $author$project$Action$tryConditionApplied = function (raw) {
	if (A2($elm$core$String$contains, ' is now ', raw) && (!A2($elm$core$String$contains, ' is now in the Active Spot.', raw))) {
		var _v0 = A2($elm$core$String$split, ' is now ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var pokemonPart = _v0.a;
			var _v1 = _v0.b;
			var conditionDot = _v1.a;
			var _v2 = $author$project$Action$parsePokemonRef(pokemonPart);
			if (!_v2.$) {
				var pokemon = _v2.a;
				var condition = A3(
					$elm$core$String$replace,
					'.',
					'',
					$elm$core$String$trimRight(conditionDot));
				return $elm$core$Maybe$Just(
					$author$project$Action$ConditionApplied(
						{eN: condition, an: pokemon}));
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
	return {$: 24, a: a};
};
var $author$project$Action$tryConditionRemoved = function (raw) {
	if (A2($elm$core$String$contains, ' is no longer ', raw)) {
		var _v0 = A2($elm$core$String$split, ' is no longer ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var pokemonPart = _v0.a;
			var _v1 = _v0.b;
			var conditionDot = _v1.a;
			var _v2 = $author$project$Action$parsePokemonRef(pokemonPart);
			if (!_v2.$) {
				var pokemon = _v2.a;
				var condition = A3(
					$elm$core$String$replace,
					'.',
					'',
					$elm$core$String$trimRight(conditionDot));
				return $elm$core$Maybe$Just(
					$author$project$Action$ConditionRemoved(
						{eN: condition, an: pokemon}));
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
	return {$: 46, a: a};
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
					{an: card});
			},
			$author$project$Action$parseCardRef(inner));
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$Devolved = function (a) {
	return {$: 15, a: a};
};
var $author$project$Action$tryDevolved = function (raw) {
	if (A2($elm$core$String$contains, ' devolved ', raw)) {
		var position = A2($elm$core$String$contains, ' in the Active Spot.', raw) ? 0 : 1;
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
					if ((!_v6.a.$) && (!_v6.b.$)) {
						var from = _v6.a.a;
						var to = _v6.b.a;
						return $elm$core$Maybe$Just(
							$author$project$Action$Devolved(
								{cr: from, aR: $elm$core$Maybe$Nothing, fF: owner, f: player, bz: position, cG: to}));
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
	return {$: 39, a: a};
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
			if (!_v2.$) {
				var n = _v2.a;
				return $elm$core$Maybe$Just(
					$author$project$Action$Discarded(
						{E: n, f: player}));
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
	return {$: 40, a: a};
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
						{j: card, f: player});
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
	return {$: 9, a: a};
};
var $author$project$Action$tryDrew = function (raw) {
	if (A2($elm$core$String$contains, ' drew a card.', raw)) {
		var _v0 = A2($elm$core$String$split, ' drew a card.', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			return $elm$core$Maybe$Just(
				$author$project$Action$Drew(
					{j: $elm$core$Maybe$Nothing, f: player}));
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
								j: $elm$core$Maybe$Just(card),
								f: player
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
					if (!_v6.$) {
						var card = _v6.a;
						return $elm$core$Maybe$Just(
							$author$project$Action$Drew(
								{
									j: $elm$core$Maybe$Just(card),
									f: player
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
	return {$: 12, a: a};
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
							E: n,
							f: player,
							bz: toBench ? 1 : 0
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
	return {$: 11, a: a};
};
var $author$project$Action$tryDrewCard = function (raw) {
	if (A2($elm$core$String$contains, ' drew ', raw) && A2($elm$core$String$contains, ' and played it to ', raw)) {
		var _v0 = A2($elm$core$String$split, ' drew ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var player = _v0.a;
			var _v1 = _v0.b;
			var rest = _v1.a;
			var andPlayed = A2($elm$core$String$contains, ' and played it to the Active Spot.', rest) ? $elm$core$Maybe$Just(0) : (A2($elm$core$String$contains, ' and played it to the Bench.', rest) ? $elm$core$Maybe$Just(1) : $elm$core$Maybe$Nothing);
			var _v2 = $author$project$Action$parseCardRef(rest);
			if (!_v2.$) {
				var card = _v2.a;
				return $elm$core$Maybe$Just(
					$author$project$Action$DrewCard(
						{gs: andPlayed, j: card, f: player}));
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
	return {$: 10, a: a};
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
			if (!_v2.$) {
				var n = _v2.a;
				return $elm$core$Maybe$Just(
					$author$project$Action$DrewCount(
						{E: n, f: player}));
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
	return {$: 47, a: a};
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
						{cZ: move, an: card});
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
	return {$: 14, a: a};
};
var $author$project$Action$tryEvolved = function (raw) {
	if (A2($elm$core$String$contains, ' evolved ', raw)) {
		var position = A2($elm$core$String$contains, ' on the Bench.', raw) ? $elm$core$Maybe$Just(1) : (A2($elm$core$String$contains, ' in the Active Spot.', raw) ? $elm$core$Maybe$Just(0) : $elm$core$Maybe$Nothing);
		if (position.$ === 1) {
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
					if ((!_v5.a.$) && (!_v5.b.$)) {
						var from = _v5.a.a;
						var to = _v5.b.a;
						return $elm$core$Maybe$Just(
							$author$project$Action$Evolved(
								{cr: from, aR: $elm$core$Maybe$Nothing, f: player, bz: pos, cG: to}));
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
	return {$: 2, a: a};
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
					{gU: first, f: player}));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$HealedDamage = function (a) {
	return {$: 45, a: a};
};
var $author$project$Action$tryHealedDamage = function (raw) {
	if (A2($elm$core$String$endsWith, ' damage.', raw) && A2($elm$core$String$contains, ' healed ', raw)) {
		var _v0 = A2($elm$core$String$split, ' healed ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var pokemonPart = _v0.a;
			var _v1 = _v0.b;
			var amountStr = _v1.a;
			var _v2 = $author$project$Action$parsePokemonRef(pokemonPart);
			if (!_v2.$) {
				var pokemon = _v2.a;
				return A2(
					$elm$core$Maybe$map,
					function (n) {
						return $author$project$Action$HealedDamage(
							{ez: n, an: pokemon});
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
	return {$: 21, a: a};
};
var $author$project$Action$tryKnockedOut = function (raw) {
	if (A2($elm$core$String$endsWith, ' was Knocked Out!', raw)) {
		var _v0 = $author$project$Action$parsePokemonRef(
			A2($elm$core$String$dropRight, 17, raw));
		if (!_v0.$) {
			var pokemon = _v0.a;
			return $elm$core$Maybe$Just(
				$author$project$Action$KnockedOut(
					{an: pokemon}));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$MovedCardToDeck = function (a) {
	return {$: 17, a: a};
};
var $author$project$Action$tryMovedCardToDeck = function (raw) {
	var _v0 = A2($elm$core$String$split, ' moved ', raw);
	if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
		var mover = _v0.a;
		var _v1 = _v0.b;
		var rest = _v1.a;
		if (A2($elm$core$String$endsWith, ' to their deck.', raw)) {
			var _v2 = A2($elm$core$String$split, '\'s ', rest);
			if (_v2.b) {
				var ownerName = _v2.a;
				var more = _v2.b;
				return (_Utils_eq(ownerName, mover) && A2(
					$elm$core$String$startsWith,
					'(',
					A2($elm$core$String$join, '\'s ', more))) ? A2(
					$elm$core$Maybe$map,
					function (card) {
						return $author$project$Action$MovedCardToDeck(
							{j: card, f: mover});
					},
					$author$project$Action$parseCardRef(
						A2(
							$elm$core$String$dropRight,
							$elm$core$String$length(' to their deck.'),
							A2($elm$core$String$join, '\'s ', more)))) : $elm$core$Maybe$Nothing;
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
							{j: card, f: ownerName});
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
	return {$: 44, a: a};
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
			if (!count.$) {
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
						if ((!_v7.a.$) && (!_v7.b.$)) {
							var fromRef = _v7.a.a;
							var toRef = _v7.b.a;
							return $elm$core$Maybe$Just(
								$author$project$Action$MovedDamageCounters(
									{E: n, cr: fromRef, f: mover, cG: toRef}));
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
	return {$: 25, a: a};
};
var $author$project$Action$tryMovedToActive = function (raw) {
	return A2($elm$core$String$endsWith, ' is now in the Active Spot.', raw) ? A2(
		$elm$core$Maybe$map,
		function (pokemon) {
			return $author$project$Action$MovedToActive(
				{an: pokemon});
		},
		$author$project$Action$parsePokemonRef(
			A2($elm$core$String$dropRight, 27, raw))) : $elm$core$Maybe$Nothing;
};
var $author$project$Action$PutOnBottom = function (a) {
	return {$: 35, a: a};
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
				if (!_v4.$) {
					var n = _v4.a;
					return $elm$core$Maybe$Just(
						$author$project$Action$PutOnBottom(
							{
								j: $elm$core$Maybe$Nothing,
								E: $elm$core$Maybe$Just(n),
								f: mover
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
	return {$: 33, a: a};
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
				if (!_v4.$) {
					var n = _v4.a;
					return $elm$core$Maybe$Just(
						$author$project$Action$MovedToDiscard(
							{E: n, g8: mover, fF: ownerName}));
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
	return {$: 32, a: a};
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
									j: $elm$core$Maybe$Just(card),
									E: $elm$core$Maybe$Nothing,
									f: mover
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
					if (!_v4.$) {
						var n = _v4.a;
						return $elm$core$Maybe$Just(
							$author$project$Action$MovedToHand(
								{
									j: $elm$core$Maybe$Nothing,
									E: $elm$core$Maybe$Just(n),
									f: mover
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
	return {$: 5, a: a};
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
				if (!_v4.$) {
					var count = _v4.a;
					return $elm$core$Maybe$Just(
						$author$project$Action$MulliganBonus(
							{
								gx: A3(
									$elm$core$String$replace,
									'.',
									'',
									$elm$core$String$trimRight(because)),
								E: count,
								f: player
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
	return {$: 4, a: a};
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
			if (!count.$) {
				var n = count.a;
				return $elm$core$Maybe$Just(
					$author$project$Action$MulliganTaken(
						{E: n, f: player}));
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
	return {$: 30, a: a};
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
			if (!_v2.$) {
				var count = _v2.a;
				var _v3 = $author$project$Action$parsePokemonRef(
					A2($elm$core$String$dropRight, 1, pokemonFull));
				if (!_v3.$) {
					var pokemon = _v3.a;
					return $elm$core$Maybe$Just(
						$author$project$Action$NCardsDiscardedFrom(
							{E: count, an: pokemon}));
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
	return {$: 3, a: a};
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
			if (!count.$) {
				var n = count.a;
				return $elm$core$Maybe$Just(
					$author$project$Action$OpeningDraw(
						{E: n, f: player}));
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
	return {$: 43, a: a};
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
			if (!count.$) {
				var n = count.a;
				var _v3 = A2($elm$core$String$split, ' on ', rest);
				if ((_v3.b && _v3.b.b) && (!_v3.b.b.b)) {
					var _v4 = _v3.b;
					var pokemonFull = _v4.a;
					return A2(
						$elm$core$Maybe$map,
						function (pokemon) {
							return $author$project$Action$PlacedDamageCounters(
								{E: n, f: mover, an: pokemon});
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
	return {$: 6, a: a};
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
							{j: card, f: player, bz: 0});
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
								{j: card, f: player, bz: 1});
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
	return {$: 7, a: a};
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
						{j: card, f: player});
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
	return {$: 8, a: a};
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
						{j: card, f: player});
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
	return {$: 42, a: a};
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
			if (!counters.$) {
				var n = counters.a;
				var _v3 = A2($elm$core$String$split, ' for the Special Condition', pokemonAndRest);
				if ((_v3.b && _v3.b.b) && (!_v3.b.b.b)) {
					var pokemonFull = _v3.a;
					var _v4 = _v3.b;
					return A2(
						$elm$core$Maybe$map,
						function (pokemon) {
							return $author$project$Action$PoisonCheckupDamage(
								{gI: n, an: pokemon});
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
								j: $elm$core$Maybe$Just(card),
								E: $elm$core$Maybe$Nothing,
								f: player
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
								j: $elm$core$Maybe$Nothing,
								E: $elm$core$Maybe$Just(1),
								f: player
							}));
				} else {
					var _v3 = $elm$core$String$toInt(countStr);
					if (!_v3.$) {
						var n = _v3.a;
						return $elm$core$Maybe$Just(
							$author$project$Action$PutOnBottom(
								{
									j: $elm$core$Maybe$Nothing,
									E: $elm$core$Maybe$Just(n),
									f: player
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
	return {$: 34, a: a};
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
						{j: card, f: player});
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
	return {$: 26, a: a};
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
						{j: card, aR: $elm$core$Maybe$Nothing, f: player});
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
	return {$: 38, a: a};
};
var $author$project$Action$tryShuffledCards = function (raw) {
	if (A2($elm$core$String$endsWith, ' shuffled their cards.', raw)) {
		var player = A2($elm$core$String$dropRight, 22, raw);
		return $elm$core$String$isEmpty(player) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
			$author$project$Action$ShuffledCards(
				{f: player}));
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$ShuffledDeck = function (a) {
	return {$: 37, a: a};
};
var $author$project$Action$tryShuffledDeck = function (raw) {
	if (A2($elm$core$String$endsWith, ' shuffled their deck.', raw)) {
		var player = A2($elm$core$String$dropRight, 21, raw);
		return $elm$core$String$isEmpty(player) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
			$author$project$Action$ShuffledDeck(
				{f: player}));
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$ShuffledInto = function (a) {
	return {$: 36, a: a};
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
								j: $elm$core$Maybe$Just(card),
								E: $elm$core$Maybe$Nothing,
								f: player
							});
					},
					$author$project$Action$parseCardRef(content));
			} else {
				if (content === 'a card') {
					return $elm$core$Maybe$Just(
						$author$project$Action$ShuffledInto(
							{
								j: $elm$core$Maybe$Nothing,
								E: $elm$core$Maybe$Just(1),
								f: player
							}));
				} else {
					var _v2 = A2(
						$elm$core$Maybe$andThen,
						$elm$core$String$toInt,
						$elm$core$List$head(
							A2($elm$core$String$split, ' ', content)));
					if (!_v2.$) {
						var n = _v2.a;
						return $elm$core$Maybe$Just(
							$author$project$Action$ShuffledInto(
								{
									j: $elm$core$Maybe$Nothing,
									E: $elm$core$Maybe$Just(n),
									f: player
								}));
					} else {
						return A2(
							$elm$core$Maybe$map,
							function (card) {
								return $author$project$Action$ShuffledInto(
									{
										j: $elm$core$Maybe$Just(card),
										E: $elm$core$Maybe$Nothing,
										f: player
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
	return {$: 48, a: a};
};
var $author$project$Action$trySpecialConditionImmune = function (raw) {
	return A2($elm$core$String$endsWith, ' cannot be affected by Special Conditions.', raw) ? A2(
		$elm$core$Maybe$map,
		function (card) {
			return $author$project$Action$SpecialConditionImmune(
				{an: card});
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
				if ((!_v4.a.$) && (!_v4.b.$)) {
					var item = _v4.a.a;
					var target = _v4.b.a;
					return (_Utils_eq(item.bx, target.bx) && (!_Utils_eq(item.bt, target.bt))) ? $elm$core$Maybe$Just(
						$author$project$Action$PlayedStadium(
							{j: item, f: player})) : $elm$core$Maybe$Nothing;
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
var $author$project$Action$SwapIn = function (a) {
	return {$: 16, a: a};
};
var $author$project$Action$trySwapIn = function (raw) {
	var position = A2($elm$core$String$endsWith, ' to the Active Spot.', raw) ? $elm$core$Maybe$Just(
		_Utils_Tuple2(
			0,
			$elm$core$String$length(' to the Active Spot.'))) : (A2($elm$core$String$endsWith, ' to the Bench.', raw) ? $elm$core$Maybe$Just(
		_Utils_Tuple2(
			1,
			$elm$core$String$length(' to the Bench.'))) : $elm$core$Maybe$Nothing);
	var _v0 = _Utils_Tuple2(
		position,
		A2($elm$core$String$split, ' moved ', raw));
	if ((((!_v0.a.$) && _v0.b.b) && _v0.b.b.b) && (!_v0.b.b.b.b)) {
		var _v1 = _v0.a.a;
		var pos = _v1.a;
		var suffix = _v1.b;
		var _v2 = _v0.b;
		var mover = _v2.a;
		var _v3 = _v2.b;
		var rest = _v3.a;
		var _v4 = A2($elm$core$String$split, '\'s ', rest);
		if (_v4.b) {
			var ownerName = _v4.a;
			var more = _v4.b;
			return A2(
				$elm$core$Maybe$andThen,
				function (a) {
					return _Utils_eq(ownerName, mover) ? $elm$core$Maybe$Just(a) : $elm$core$Maybe$Nothing;
				},
				A2(
					$elm$core$Maybe$map,
					function (card) {
						return $author$project$Action$SwapIn(
							{j: card, f: mover, bz: pos});
					},
					A2(
						$elm$core$String$startsWith,
						'(',
						A2($elm$core$String$join, '\'s ', more)) ? $author$project$Action$parseCardRef(
						A2(
							$elm$core$String$dropRight,
							suffix,
							A2($elm$core$String$join, '\'s ', more))) : $elm$core$Maybe$Nothing));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$Switched = function (a) {
	return {$: 27, a: a};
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
			if ((!_v2.a.$) && (!_v2.b.$)) {
				var fromRef = _v2.a.a;
				var toRef = _v2.b.a;
				return $elm$core$Maybe$Just(
					$author$project$Action$Switched(
						{cr: fromRef.j, gV: $elm$core$Maybe$Nothing, f: fromRef.f, cG: toRef.j, hA: $elm$core$Maybe$Nothing}));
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
	return {$: 50, a: a};
};
var $author$project$Action$tryTimeout = function (raw) {
	if (A2($elm$core$String$endsWith, ' didn\'t take an action in time.', raw)) {
		var player = A2($elm$core$String$dropRight, 31, raw);
		return $elm$core$String$isEmpty(player) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
			$author$project$Action$Timeout(
				{f: player}));
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$TookDamage = function (a) {
	return {$: 22, a: a};
};
var $author$project$Action$tryTookDamage = function (raw) {
	if (A2($elm$core$String$endsWith, ' damage.', raw) && (A2($elm$core$String$contains, ' took ', raw) && A2($elm$core$String$contains, '\'s (', raw))) {
		var _v0 = A2($elm$core$String$split, ' took ', raw);
		if ((_v0.b && _v0.b.b) && (!_v0.b.b.b)) {
			var pokemonPart = _v0.a;
			var _v1 = _v0.b;
			var amountDamage = _v1.a;
			var _v2 = $author$project$Action$parsePokemonRef(pokemonPart);
			if (!_v2.$) {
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
				if (!_v3.$) {
					var amount = _v3.a;
					return $elm$core$Maybe$Just(
						$author$project$Action$TookDamage(
							{ez: amount, an: pokemon}));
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
	return {$: 41, a: a};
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
			if (!count.$) {
				var n = count.a;
				return $elm$core$Maybe$Just(
					$author$project$Action$TookPrize(
						{E: n, f: player}));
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
	return {$: 49, a: a};
};
var $author$project$Action$tryTurnEnded = function (raw) {
	if (A2($elm$core$String$endsWith, ' ended their turn.', raw)) {
		var player = A2($elm$core$String$dropRight, 18, raw);
		return $elm$core$String$isEmpty(player) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
			$author$project$Action$TurnEnded(
				{f: player}));
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Action$UsedAttack = function (a) {
	return {$: 20, a: a};
};
var $author$project$Action$Resistance = F2(
	function (a, b) {
		return {$: 1, a: a, b: b};
	});
var $author$project$Action$Weakness = F2(
	function (a, b) {
		return {$: 0, a: a, b: b};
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
		if (!amount.$) {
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
		if (!_v2.$) {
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
					if (!_v7.$) {
						var defender = _v7.a;
						var _v8 = $author$project$Action$parseDamageAndModifier(damageAndMore);
						var damage = _v8.a;
						var modifier = _v8.b;
						return $elm$core$Maybe$Just(
							$author$project$Action$UsedAttack(
								{
									dk: attacker,
									dZ: modifier,
									cZ: move,
									cE: $elm$core$Maybe$Just(
										{gJ: damage, gN: defender})
								}));
					} else {
						return $elm$core$Maybe$Just(
							$author$project$Action$UsedAttack(
								{
									dk: attacker,
									dZ: $elm$core$Maybe$Nothing,
									cZ: stripTrailingDot(rest),
									cE: $elm$core$Maybe$Nothing
								}));
					}
				} else {
					return $elm$core$Maybe$Nothing;
				}
			} else {
				return $elm$core$Maybe$Just(
					$author$project$Action$UsedAttack(
						{
							dk: attacker,
							dZ: $elm$core$Maybe$Nothing,
							cZ: stripTrailingDot(
								$elm$core$String$trimRight(rest)),
							cE: $elm$core$Maybe$Nothing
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
																																												$author$project$Action$tryMovedCardToDeck(raw),
																																												A2(
																																													$author$project$Action$orTry,
																																													$author$project$Action$trySwapIn(raw),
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
																																																									$author$project$Action$tryKnockedOut(raw)))))))))))))))))))))))))))))))))))))))))))))))))))))))));
};
var $author$project$Action$collectBullets = F2(
	function (lines, acc) {
		collectBullets:
		while (true) {
			if (lines.b && (lines.a.$ === 2)) {
				var raw = lines.a.a;
				var rest = lines.b;
				var $temp$lines = rest,
					$temp$acc = A2(
					$elm$core$List$cons,
					{
						bk: $author$project$Action$parseAction(raw),
						bB: raw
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
					case 0:
						return _Utils_Tuple2(
							$elm$core$List$reverse(acc),
							lines);
					case 1:
						var raw = lines.a.a;
						var rest = lines.b;
						var _v1 = A2($author$project$Action$collectBullets, rest, _List_Nil);
						var bullets = _v1.a;
						var remaining = _v1.b;
						var detail = {
							bk: $author$project$Action$parseAction(raw),
							dp: bullets,
							bB: raw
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
							bk: $author$project$Action$parseAction(raw),
							dp: _List_Nil,
							bB: raw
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
				if (!lines.a.$) {
					var raw = lines.a.a;
					var rest = lines.b;
					var action = $author$project$Action$parseAction(raw);
					var _v1 = A2($author$project$Action$collectDetails, rest, _List_Nil);
					var details = _v1.a;
					var remaining = _v1.b;
					var $temp$lines = remaining,
						$temp$acc = A2(
						$elm$core$List$cons,
						{bk: action, eM: _List_Nil, eX: details, e1: _List_Nil, fu: _List_Nil, fO: _List_Nil, bB: raw, gc: _List_Nil},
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
		var _v0 = prize.bk;
		if (_v0.$ === 41) {
			var player = _v0.a.f;
			var count = _v0.a.E;
			var isEarlierLine = function (g) {
				var _v1 = g.bk;
				if (_v1.$ === 31) {
					var a = _v1.a;
					return _Utils_eq(a.f, player) && $elm$core$List$isEmpty(g.eX);
				} else {
					return false;
				}
			};
			var taken = A2(
				$author$project$Enrich$takeWhileList,
				isEarlierLine,
				A2($elm$core$List$take, count, acc));
			var asDetail = function (g) {
				return {bk: g.bk, dp: _List_Nil, bB: g.bB};
			};
			return _Utils_Tuple2(
				_Utils_update(
					prize,
					{
						eX: _Utils_ap(
							A2(
								$elm$core$List$map,
								asDetail,
								$elm$core$List$reverse(taken)),
							prize.eX)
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
						var _v0 = g.bk;
						if (_v0.$ === 41) {
							var _v1 = A2($author$project$Enrich$pullEarlierPrizeLines, g, acc);
							var withEarlier = _v1.a;
							var rest = _v1.b;
							return A2($elm$core$List$cons, withEarlier, rest);
						} else {
							if (acc.b) {
								var prev = acc.a;
								var rest = acc.b;
								var _v3 = A2($author$project$Enrich$absorb, prev, g);
								if (!_v3.$) {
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
var $author$project$Main$sectionGroupCount = function (section) {
	switch (section.$) {
		case 0:
			var lines = section.a;
			return $elm$core$List$length(
				$author$project$Enrich$groupSection(lines));
		case 1:
			var lines = section.b;
			return $elm$core$List$length(
				$author$project$Enrich$groupSection(lines));
		case 2:
			var lines = section.a;
			return $elm$core$List$length(
				$author$project$Enrich$groupSection(lines));
		default:
			return 1;
	}
};
var $author$project$Main$loadReplay = F5(
	function (url, requestedIndex, requestedGroupIndex, ctx, content) {
		var replay = $author$project$Replay$parse(content);
		var index = A2(
			$elm$core$Basics$min,
			A2($elm$core$Basics$max, 0, requestedIndex),
			A2(
				$elm$core$Basics$max,
				0,
				$elm$core$List$length(replay.Z) - 1));
		var groupIndex = function () {
			var section = $elm$core$List$head(
				A2($elm$core$List$drop, index, replay.Z));
			var maxGroup = function (n) {
				return A2($elm$core$Basics$max, 0, n - 1);
			}(
				A2(
					$elm$core$Maybe$withDefault,
					0,
					A2($elm$core$Maybe$map, $author$project$Main$sectionGroupCount, section)));
			return A2(
				$elm$core$Basics$min,
				A2($elm$core$Basics$max, 0, requestedGroupIndex),
				maxGroup);
		}();
		return $elm$core$List$isEmpty(replay.Z) ? _Utils_Tuple2(
			A2($author$project$Main$Failed, url, 'No replay content found — check the URL'),
			$elm$core$Platform$Cmd$none) : _Utils_Tuple2(
			A7($author$project$Main$Loaded, url, replay, index, groupIndex, $elm$core$Maybe$Nothing, $elm$core$Dict$empty, ctx),
			$elm$core$Platform$Cmd$batch(
				_List_fromArray(
					[
						$author$project$Main$pushUrl(
						{
							h: $author$project$Main$encodeChoices(ctx.h),
							m: ctx.m,
							W: groupIndex,
							ct: index,
							i: ctx.i,
							J: url
						}),
						$author$project$Main$fetchCards(
						$author$project$Main$cardRefsInContent(content)),
						$author$project$Main$fetchSidecarChoices(url)
					])));
	});
var $elm$core$String$filter = _String_filter;
var $author$project$CardSource$nameKey = function (name) {
	return A2(
		$elm$core$String$filter,
		$elm$core$Char$isAlphaNum,
		$elm$core$String$toLower(name));
};
var $author$project$Main$proxyUrl = function (url) {
	return 'https://api.allorigins.win/raw?url=' + $elm$url$Url$percentEncode(url);
};
var $author$project$Main$resolveCardPopup = F3(
	function (cache, waiting, popup) {
		var resolve = function (inner) {
			switch (inner.$) {
				case 0:
					var id = inner.a;
					var _v3 = A2($elm$core$Dict$get, id, cache);
					if (!_v3.$) {
						var data = _v3.a;
						return _Utils_eq(data.ae, $elm$core$Maybe$Nothing) ? $author$project$Main$CardNotFound(id) : A2($author$project$Main$ShowingCard, id, data);
					} else {
						return A2($elm$core$List$member, id, waiting) ? inner : $author$project$Main$CardNotFound(id);
					}
				case 1:
					var id = inner.a;
					var move = inner.b;
					var _v4 = A2($elm$core$Dict$get, id, cache);
					if (!_v4.$) {
						var data = _v4.a;
						return A2($author$project$Main$ShowingMove, data, move);
					} else {
						return A2($elm$core$List$member, id, waiting) ? inner : $author$project$Main$CardNotFound(id);
					}
				default:
					return inner;
			}
		};
		if (!popup.$) {
			if ((popup.a.$ === 6) && (!popup.a.c.$)) {
				var _v1 = popup.a;
				var kind = _v1.a;
				var player = _v1.b;
				var inner = _v1.c.a;
				return $elm$core$Maybe$Just(
					A3(
						$author$project$Main$ShowingPile,
						kind,
						player,
						$elm$core$Maybe$Just(
							resolve(inner))));
			} else {
				var other = popup.a;
				return $elm$core$Maybe$Just(
					resolve(other));
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	});
var $author$project$Main$saveDecklist = _Platform_outgoingPort(
	'saveDecklist',
	function ($) {
		return $elm$json$Json$Encode$object(
			_List_fromArray(
				[
					_Utils_Tuple2(
					'player',
					$elm$json$Json$Encode$string($.f)),
					_Utils_Tuple2(
					'text',
					$elm$json$Json$Encode$string($.gd))
				]));
	});
var $author$project$Main$NoOp = {$: 33};
var $elm$core$Task$onError = _Scheduler_onError;
var $elm$core$Task$attempt = F2(
	function (resultToMessage, task) {
		return $elm$core$Task$command(
			A2(
				$elm$core$Task$onError,
				A2(
					$elm$core$Basics$composeL,
					A2($elm$core$Basics$composeL, $elm$core$Task$succeed, resultToMessage),
					$elm$core$Result$Err),
				A2(
					$elm$core$Task$andThen,
					A2(
						$elm$core$Basics$composeL,
						A2($elm$core$Basics$composeL, $elm$core$Task$succeed, resultToMessage),
						$elm$core$Result$Ok),
					task)));
	});
var $elm$browser$Browser$Dom$setViewportOf = _Browser_setViewportOf;
var $author$project$Main$scrollToTop = A2(
	$elm$core$Task$attempt,
	function (_v0) {
		return $author$project$Main$NoOp;
	},
	A3($elm$browser$Browser$Dom$setViewportOf, 'action-content', 0, 0));
var $author$project$Main$withExactImage = F2(
	function (ref, data) {
		var _v0 = $author$project$CardSource$exactImageFor(ref);
		if (!_v0.$) {
			var url = _v0.a;
			return _Utils_update(
				data,
				{
					ae: $elm$core$Maybe$Just(url)
				});
		} else {
			return data;
		}
	});
var $author$project$CardSource$inLanguage = F2(
	function (lang, url) {
		var _v0 = A2($elm$core$String$split, '/', url);
		if ((((((((_v0.b && (_v0.a === 'https:')) && _v0.b.b) && (_v0.b.a === '')) && _v0.b.b.b) && _v0.b.b.b.b) && _v0.b.b.b.b.b) && _v0.b.b.b.b.b.b) && (!_v0.b.b.b.b.b.b.b)) {
			var _v1 = _v0.b;
			var _v2 = _v1.b;
			var host = _v2.a;
			var _v3 = _v2.b;
			var _v4 = _v3.b;
			var set = _v4.a;
			var _v5 = _v4.b;
			var number = _v5.a;
			return A2(
				$elm$core$String$join,
				'/',
				_List_fromArray(
					['https:', '', host, lang, set, number]));
		} else {
			return url;
		}
	});
var $author$project$Main$withTranslation = F4(
	function (language, ref, api, entry) {
		var translated = $author$project$Main$apiCardToCardData(api);
		var picture = function () {
			var _v0 = $author$project$CardSource$exactImageFor(ref);
			if (!_v0.$) {
				var exact = _v0.a;
				return $elm$core$Maybe$Just(
					A2($author$project$CardSource$inLanguage, language, exact));
			} else {
				return translated.ae;
			}
		}();
		return _Utils_update(
			entry,
			{
				ae: A2($author$project$Main$orElseMaybe, entry.ae, picture),
				b_: (language === 'en') ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
					{
						ev: translated.ev,
						eC: translated.eC,
						bx: A2($elm$core$Maybe$withDefault, '', translated.bx),
						c: translated.c
					})
			});
	});
var $author$project$Main$update = F2(
	function (msg, model) {
		update:
		while (true) {
			switch (msg.$) {
				case 0:
					var url = msg.a;
					return _Utils_Tuple2(
						A3(
							$author$project$Main$EnteringUrl,
							url,
							$author$project$Main$currentLanguage(model),
							$author$project$Main$currentDecklists(model)),
						$elm$core$Platform$Cmd$none);
				case 1:
					var url = $elm$core$String$trim(
						$author$project$Main$currentUrl(model));
					var flip = $author$project$Main$currentFlipOpponent(model);
					var debug = $author$project$Main$currentDebug(model);
					if ($elm$core$String$isEmpty(url)) {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					} else {
						var ctx = {
							h: $author$project$Main$currentChoices(model),
							aF: debug,
							ad: $author$project$Main$currentDecklists(model),
							m: flip,
							i: $author$project$Main$currentLanguage(model)
						};
						var _v1 = $author$project$Main$trainingCourtLogId(url);
						if (!_v1.$) {
							var uuid = _v1.a;
							return _Utils_Tuple2(
								A4($author$project$Main$Loading, url, 0, 0, ctx),
								A4($author$project$Main$fetchTrainingCourtLog, uuid, 0, 0, flip));
						} else {
							return _Utils_Tuple2(
								A4($author$project$Main$Loading, url, 0, 0, ctx),
								$elm$http$Http$get(
									{
										a5: $elm$http$Http$expectString($author$project$Main$GotReplay),
										J: url
									}));
						}
					}
				case 2:
					var result = msg.a;
					switch (model.$) {
						case 1:
							var url = model.a;
							var idx = model.b;
							var gIdx = model.c;
							var ctx = model.d;
							if (!result.$) {
								var content = result.a;
								return A5($author$project$Main$loadReplay, url, idx, gIdx, ctx, content);
							} else {
								if (result.a.$ === 2) {
									var _v4 = result.a;
									return _Utils_Tuple2(
										A4($author$project$Main$Retrying, url, idx, gIdx, ctx),
										$elm$http$Http$get(
											{
												a5: $elm$http$Http$expectString($author$project$Main$GotReplay),
												J: $author$project$Main$proxyUrl(url)
											}));
								} else {
									var err = result.a;
									return _Utils_Tuple2(
										A2(
											$author$project$Main$Failed,
											url,
											$author$project$Main$httpErrorToString(err)),
										$elm$core$Platform$Cmd$none);
								}
							}
						case 2:
							var url = model.a;
							var idx = model.b;
							var gIdx = model.c;
							var ctx = model.d;
							if (!result.$) {
								var content = result.a;
								return A5($author$project$Main$loadReplay, url, idx, gIdx, ctx, content);
							} else {
								var err = result.a;
								return _Utils_Tuple2(
									A2(
										$author$project$Main$Failed,
										url,
										$author$project$Main$httpErrorToString(err)),
									$elm$core$Platform$Cmd$none);
							}
						default:
							return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 3:
					var idx = msg.a;
					var gIdx = msg.b;
					var flip = msg.c;
					var result = msg.d;
					if (model.$ === 1) {
						var url = model.a;
						var ctx = model.d;
						if (!result.$) {
							var content = result.a;
							return A5($author$project$Main$loadReplay, url, idx, gIdx, ctx, content);
						} else {
							var err = result.a;
							return _Utils_Tuple2(
								A2(
									$author$project$Main$Failed,
									url,
									$author$project$Main$httpErrorToString(err)),
								$elm$core$Platform$Cmd$none);
						}
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 4:
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var cache = model.f;
						var ctx = model.g;
						return _Utils_Tuple2(
							A7($author$project$Main$Loaded, url, replay, 0, 0, $elm$core$Maybe$Nothing, cache, ctx),
							$elm$core$Platform$Cmd$batch(
								_List_fromArray(
									[
										$author$project$Main$pushUrl(
										{
											h: $author$project$Main$encodeChoices(ctx.h),
											m: ctx.m,
											W: 0,
											ct: 0,
											i: ctx.i,
											J: url
										}),
										$author$project$Main$scrollToTop,
										$elm$core$Platform$Cmd$none
									])));
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 5:
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var cache = model.f;
						var ctx = model.g;
						if (g > 0) {
							return _Utils_Tuple2(
								A7($author$project$Main$Loaded, url, replay, i, g - 1, $elm$core$Maybe$Nothing, cache, ctx),
								$elm$core$Platform$Cmd$batch(
									_List_fromArray(
										[
											$author$project$Main$pushUrl(
											{
												h: $author$project$Main$encodeChoices(ctx.h),
												m: ctx.m,
												W: g - 1,
												ct: i,
												i: ctx.i,
												J: url
											}),
											$author$project$Main$scrollToTop,
											$elm$core$Platform$Cmd$none
										])));
						} else {
							if (i > 0) {
								var newI = i - 1;
								var prevSection = $elm$core$List$head(
									A2($elm$core$List$drop, newI, replay.Z));
								var prevCount = A2(
									$elm$core$Maybe$withDefault,
									1,
									A2($elm$core$Maybe$map, $author$project$Main$sectionGroupCount, prevSection));
								var newG = A2($elm$core$Basics$max, 0, prevCount - 1);
								return _Utils_Tuple2(
									A7($author$project$Main$Loaded, url, replay, newI, newG, $elm$core$Maybe$Nothing, cache, ctx),
									$elm$core$Platform$Cmd$batch(
										_List_fromArray(
											[
												$author$project$Main$pushUrl(
												{
													h: $author$project$Main$encodeChoices(ctx.h),
													m: ctx.m,
													W: newG,
													ct: newI,
													i: ctx.i,
													J: url
												}),
												$author$project$Main$scrollToTop,
												$elm$core$Platform$Cmd$none
											])));
							} else {
								return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
							}
						}
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 6:
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var cache = model.f;
						var ctx = model.g;
						var totalSections = $elm$core$List$length(replay.Z);
						var currentSection = $elm$core$List$head(
							A2($elm$core$List$drop, i, replay.Z));
						var totalGroups = A2(
							$elm$core$Maybe$withDefault,
							1,
							A2($elm$core$Maybe$map, $author$project$Main$sectionGroupCount, currentSection));
						return (_Utils_cmp(g, totalGroups - 1) < 0) ? _Utils_Tuple2(
							A7($author$project$Main$Loaded, url, replay, i, g + 1, $elm$core$Maybe$Nothing, cache, ctx),
							$elm$core$Platform$Cmd$batch(
								_List_fromArray(
									[
										$author$project$Main$pushUrl(
										{
											h: $author$project$Main$encodeChoices(ctx.h),
											m: ctx.m,
											W: g + 1,
											ct: i,
											i: ctx.i,
											J: url
										}),
										$author$project$Main$scrollToTop,
										$elm$core$Platform$Cmd$none
									]))) : ((_Utils_cmp(i, totalSections - 1) < 0) ? _Utils_Tuple2(
							A7($author$project$Main$Loaded, url, replay, i + 1, 0, $elm$core$Maybe$Nothing, cache, ctx),
							$elm$core$Platform$Cmd$batch(
								_List_fromArray(
									[
										$author$project$Main$pushUrl(
										{
											h: $author$project$Main$encodeChoices(ctx.h),
											m: ctx.m,
											W: 0,
											ct: i + 1,
											i: ctx.i,
											J: url
										}),
										$author$project$Main$scrollToTop,
										$elm$core$Platform$Cmd$none
									]))) : _Utils_Tuple2(model, $elm$core$Platform$Cmd$none));
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 7:
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var cache = model.f;
						var ctx = model.g;
						var lastI = $elm$core$List$length(replay.Z) - 1;
						var lastSection = $elm$core$List$head(
							A2($elm$core$List$drop, lastI, replay.Z));
						var lastCount = A2(
							$elm$core$Maybe$withDefault,
							1,
							A2($elm$core$Maybe$map, $author$project$Main$sectionGroupCount, lastSection));
						var lastG = A2($elm$core$Basics$max, 0, lastCount - 1);
						return _Utils_Tuple2(
							A7($author$project$Main$Loaded, url, replay, lastI, lastG, $elm$core$Maybe$Nothing, cache, ctx),
							$elm$core$Platform$Cmd$batch(
								_List_fromArray(
									[
										$author$project$Main$pushUrl(
										{
											h: $author$project$Main$encodeChoices(ctx.h),
											m: ctx.m,
											W: lastG,
											ct: lastI,
											i: ctx.i,
											J: url
										}),
										$author$project$Main$scrollToTop,
										$elm$core$Platform$Cmd$none
									])));
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 8:
					var direction = msg.a;
					switch (direction) {
						case 'left':
							var $temp$msg = $author$project$Main$NextSection,
								$temp$model = model;
							msg = $temp$msg;
							model = $temp$model;
							continue update;
						case 'right':
							var $temp$msg = $author$project$Main$PrevSection,
								$temp$model = model;
							msg = $temp$msg;
							model = $temp$model;
							continue update;
						default:
							return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 9:
					var key = msg.a;
					var _v13 = _Utils_Tuple2(key, model);
					switch (_v13.a) {
						case 'ArrowLeft':
							if ((_v13.b.$ === 3) && (!_v13.b.e.$)) {
								if (_v13.b.e.a.$ === 7) {
									var _v14 = _v13.b;
									var _v15 = _v14.e.a;
									var $temp$msg = $author$project$Main$StackStep(-1),
										$temp$model = model;
									msg = $temp$msg;
									model = $temp$model;
									continue update;
								} else {
									var _v18 = _v13.b;
									return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
								}
							} else {
								var $temp$msg = $author$project$Main$PrevSection,
									$temp$model = model;
								msg = $temp$msg;
								model = $temp$model;
								continue update;
							}
						case 'ArrowRight':
							if ((_v13.b.$ === 3) && (!_v13.b.e.$)) {
								if (_v13.b.e.a.$ === 7) {
									var _v16 = _v13.b;
									var _v17 = _v16.e.a;
									var $temp$msg = $author$project$Main$StackStep(1),
										$temp$model = model;
									msg = $temp$msg;
									model = $temp$model;
									continue update;
								} else {
									var _v19 = _v13.b;
									return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
								}
							} else {
								var $temp$msg = $author$project$Main$NextSection,
									$temp$model = model;
								msg = $temp$msg;
								model = $temp$model;
								continue update;
							}
						case 'Escape':
							var $temp$msg = $author$project$Main$CloseCard,
								$temp$model = model;
							msg = $temp$msg;
							model = $temp$model;
							continue update;
						default:
							return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 10:
					var id = msg.a;
					var fallbackName = msg.b;
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var cache = model.f;
						var ctx = model.g;
						var _v21 = A2($elm$core$Dict$get, id, cache);
						if (!_v21.$) {
							var cardData = _v21.a;
							return _Utils_Tuple2(
								A7(
									$author$project$Main$Loaded,
									url,
									replay,
									i,
									g,
									$elm$core$Maybe$Just(
										A2($author$project$Main$ShowingCard, id, cardData)),
									cache,
									ctx),
								$elm$core$Platform$Cmd$none);
						} else {
							var _v22 = _Utils_Tuple2(
								$author$project$Main$basicEnergyCardData(fallbackName),
								$author$project$CardSource$lookupFor(
									{bt: id, bx: fallbackName}));
							if (!_v22.a.$) {
								var energy = _v22.a.a;
								return _Utils_Tuple2(
									A7(
										$author$project$Main$Loaded,
										url,
										replay,
										i,
										g,
										$elm$core$Maybe$Just(
											A2($author$project$Main$ShowingCard, id, energy)),
										cache,
										ctx),
									$elm$core$Platform$Cmd$none);
							} else {
								if (!_v22.b.$) {
									var _v23 = _v22.a;
									return _Utils_Tuple2(
										A7(
											$author$project$Main$Loaded,
											url,
											replay,
											i,
											g,
											$elm$core$Maybe$Just(
												A2($author$project$Main$FetchingCard, id, fallbackName)),
											cache,
											ctx),
										$author$project$Main$fetchCards(
											_List_fromArray(
												[
													{bt: id, bx: fallbackName}
												])));
								} else {
									var _v24 = _v22.a;
									var _v25 = _v22.b;
									return _Utils_Tuple2(
										A7(
											$author$project$Main$Loaded,
											url,
											replay,
											i,
											g,
											$elm$core$Maybe$Just(
												$author$project$Main$CardNotFound(id)),
											cache,
											ctx),
										$elm$core$Platform$Cmd$none);
								}
							}
						}
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 11:
					var cards = msg.a;
					var index = msg.b;
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var cache = model.f;
						var ctx = model.g;
						return _Utils_Tuple2(
							A7(
								$author$project$Main$Loaded,
								url,
								replay,
								i,
								g,
								$elm$core$Maybe$Just(
									A2($author$project$Main$ShowingStack, cards, index)),
								cache,
								ctx),
							A2(
								$author$project$Main$fetchMissingCards,
								cache,
								A2($elm$core$List$map, $elm$core$Tuple$first, cards)));
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 12:
					var cards = msg.a;
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var cache = model.f;
						var ctx = model.g;
						return _Utils_Tuple2(
							A7(
								$author$project$Main$Loaded,
								url,
								replay,
								i,
								g,
								$elm$core$Maybe$Just(
									$author$project$Main$ShowingHalves(cards)),
								cache,
								ctx),
							A2($author$project$Main$fetchMissingCards, cache, cards));
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 14:
					var result = msg.a;
					var _v28 = _Utils_Tuple2(model, result);
					if ((_v28.a.$ === 3) && (!_v28.b.$)) {
						var _v29 = _v28.a;
						var url = _v29.a;
						var replay = _v29.b;
						var i = _v29.c;
						var g = _v29.d;
						var popup = _v29.e;
						var cache = _v29.f;
						var ctx = _v29.g;
						var body = _v28.b.a;
						var saved = $author$project$Main$decodeChoices(
							A3(
								$elm$core$String$replace,
								'choices=',
								'',
								$elm$core$String$trim(body)));
						return $elm$core$Dict$isEmpty(saved) ? _Utils_Tuple2(model, $elm$core$Platform$Cmd$none) : _Utils_Tuple2(
							A7(
								$author$project$Main$Loaded,
								url,
								replay,
								i,
								g,
								popup,
								cache,
								_Utils_update(
									ctx,
									{
										h: A2($elm$core$Dict$union, ctx.h, saved)
									})),
							$elm$core$Platform$Cmd$none);
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 15:
					var key = msg.a;
					var iid = msg.b;
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var popup = model.e;
						var cache = model.f;
						var ctx = model.g;
						var choices = _Utils_eq(
							A2($elm$core$Dict$get, key, ctx.h),
							$elm$core$Maybe$Just(iid)) ? A2($elm$core$Dict$remove, key, ctx.h) : A3($elm$core$Dict$insert, key, iid, ctx.h);
						return _Utils_Tuple2(
							A7(
								$author$project$Main$Loaded,
								url,
								replay,
								i,
								g,
								popup,
								cache,
								_Utils_update(
									ctx,
									{h: choices})),
							$author$project$Main$pushUrl(
								{
									h: $author$project$Main$encodeChoices(choices),
									m: ctx.m,
									W: g,
									ct: i,
									i: ctx.i,
									J: url
								}));
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 16:
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var popup = model.e;
						var cache = model.f;
						var ctx = model.g;
						return _Utils_Tuple2(
							A7(
								$author$project$Main$Loaded,
								url,
								replay,
								i,
								g,
								popup,
								cache,
								_Utils_update(
									ctx,
									{h: $elm$core$Dict$empty})),
							$author$project$Main$pushUrl(
								{h: '', m: ctx.m, W: g, ct: i, i: ctx.i, J: url}));
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 17:
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var cache = model.f;
						var ctx = model.g;
						return _Utils_Tuple2(
							A7(
								$author$project$Main$Loaded,
								url,
								replay,
								i,
								g,
								$elm$core$Maybe$Just($author$project$Main$ShowingBoardImage),
								cache,
								ctx),
							$elm$core$Platform$Cmd$none);
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 18:
					var section = msg.a;
					var group = msg.b;
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var cache = model.f;
						var ctx = model.g;
						var i = A2($author$project$Main$clampIndex, replay.Z, section);
						var g = A2(
							$elm$core$Maybe$withDefault,
							0,
							A2(
								$elm$core$Maybe$map,
								function (sec) {
									return A2(
										$author$project$Main$clampIndex,
										A2(
											$elm$core$List$range,
											1,
											$author$project$Main$sectionGroupCount(sec)),
										group);
								},
								$elm$core$List$head(
									A2($elm$core$List$drop, i, replay.Z))));
						return _Utils_Tuple2(
							A7($author$project$Main$Loaded, url, replay, i, g, $elm$core$Maybe$Nothing, cache, ctx),
							$elm$core$Platform$Cmd$batch(
								_List_fromArray(
									[
										$author$project$Main$pushUrl(
										{
											h: $author$project$Main$encodeChoices(ctx.h),
											m: ctx.m,
											W: g,
											ct: i,
											i: ctx.i,
											J: url
										}),
										$author$project$Main$scrollToTop,
										$elm$core$Platform$Cmd$none
									])));
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 13:
					var index = msg.a;
					if (((model.$ === 3) && (!model.e.$)) && (model.e.a.$ === 7)) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var _v35 = model.e.a;
						var cards = _v35.a;
						var cache = model.f;
						var ctx = model.g;
						return _Utils_Tuple2(
							A7(
								$author$project$Main$Loaded,
								url,
								replay,
								i,
								g,
								$elm$core$Maybe$Just(
									A2(
										$author$project$Main$ShowingStack,
										cards,
										A2($author$project$Main$clampIndex, cards, index))),
								cache,
								ctx),
							$elm$core$Platform$Cmd$none);
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 19:
					var delta = msg.a;
					if (((model.$ === 3) && (!model.e.$)) && (model.e.a.$ === 7)) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var _v37 = model.e.a;
						var cards = _v37.a;
						var index = _v37.b;
						var cache = model.f;
						var ctx = model.g;
						return _Utils_Tuple2(
							A7(
								$author$project$Main$Loaded,
								url,
								replay,
								i,
								g,
								$elm$core$Maybe$Just(
									A2(
										$author$project$Main$ShowingStack,
										cards,
										A2($author$project$Main$clampIndex, cards, index + delta))),
								cache,
								ctx),
							$elm$core$Platform$Cmd$none);
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 20:
					var player = msg.a;
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var cache = model.f;
						var ctx = model.g;
						return _Utils_Tuple2(
							A7(
								$author$project$Main$Loaded,
								url,
								replay,
								i,
								g,
								$elm$core$Maybe$Just(
									A3($author$project$Main$ShowingPile, $author$project$Main$DiscardPile, player, $elm$core$Maybe$Nothing)),
								cache,
								ctx),
							$elm$core$Platform$Cmd$none);
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 21:
					var player = msg.a;
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var cache = model.f;
						var ctx = model.g;
						return _Utils_Tuple2(
							A7(
								$author$project$Main$Loaded,
								url,
								replay,
								i,
								g,
								$elm$core$Maybe$Just(
									A3(
										$author$project$Main$ShowingPile,
										$author$project$Main$DeckPile(0),
										player,
										$elm$core$Maybe$Nothing)),
								cache,
								ctx),
							A2(
								$author$project$Main$fetchDeckCards,
								cache,
								A2(
									$elm$core$Maybe$withDefault,
									'',
									A2($elm$core$Dict$get, player, ctx.ad))));
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 22:
					var tab = msg.a;
					if ((((model.$ === 3) && (!model.e.$)) && (model.e.a.$ === 6)) && (model.e.a.a.$ === 2)) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var _v41 = model.e.a;
						var player = _v41.b;
						var inner = _v41.c;
						var cache = model.f;
						var ctx = model.g;
						return _Utils_Tuple2(
							A7(
								$author$project$Main$Loaded,
								url,
								replay,
								i,
								g,
								$elm$core$Maybe$Just(
									A3(
										$author$project$Main$ShowingPile,
										$author$project$Main$DeckPile(tab),
										player,
										inner)),
								cache,
								ctx),
							A2(
								$author$project$Main$fetchDeckCards,
								cache,
								A2(
									$elm$core$Maybe$withDefault,
									'',
									A2($elm$core$Dict$get, player, ctx.ad))));
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 23:
					var player = msg.a;
					var text = msg.b;
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var popup = model.e;
						var cache = model.f;
						var ctx = model.g;
						return _Utils_Tuple2(
							A7(
								$author$project$Main$Loaded,
								url,
								replay,
								i,
								g,
								popup,
								cache,
								_Utils_update(
									ctx,
									{
										ad: A3($elm$core$Dict$insert, player, text, ctx.ad)
									})),
							$elm$core$Platform$Cmd$batch(
								_List_fromArray(
									[
										$author$project$Main$saveDecklist(
										{f: player, gd: text}),
										A2($author$project$Main$fetchDeckCards, cache, text)
									])));
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 24:
					var player = msg.a;
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var cache = model.f;
						var ctx = model.g;
						return _Utils_Tuple2(
							A7(
								$author$project$Main$Loaded,
								url,
								replay,
								i,
								g,
								$elm$core$Maybe$Just(
									A3($author$project$Main$ShowingPile, $author$project$Main$PrizePile, player, $elm$core$Maybe$Nothing)),
								cache,
								ctx),
							$elm$core$Platform$Cmd$none);
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 25:
					var id = msg.a;
					var fallbackName = msg.b;
					if (((model.$ === 3) && (!model.e.$)) && (model.e.a.$ === 6)) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var _v45 = model.e.a;
						var kind = _v45.a;
						var player = _v45.b;
						var cache = model.f;
						var ctx = model.g;
						var open = F2(
							function (inner, cmd) {
								return _Utils_Tuple2(
									A7(
										$author$project$Main$Loaded,
										url,
										replay,
										i,
										g,
										$elm$core$Maybe$Just(
											A3(
												$author$project$Main$ShowingPile,
												kind,
												player,
												$elm$core$Maybe$Just(inner))),
										cache,
										ctx),
									cmd);
							});
						var _v46 = A2($elm$core$Dict$get, id, cache);
						if (!_v46.$) {
							var cardData = _v46.a;
							return A2(
								open,
								A2($author$project$Main$ShowingCard, id, cardData),
								$elm$core$Platform$Cmd$none);
						} else {
							var _v47 = _Utils_Tuple2(
								$author$project$Main$basicEnergyCardData(fallbackName),
								$author$project$CardSource$lookupFor(
									{bt: id, bx: fallbackName}));
							if (!_v47.a.$) {
								var energy = _v47.a.a;
								return A2(
									open,
									A2($author$project$Main$ShowingCard, id, energy),
									$elm$core$Platform$Cmd$none);
							} else {
								if (!_v47.b.$) {
									var _v48 = _v47.a;
									return A2(
										open,
										A2($author$project$Main$FetchingCard, id, fallbackName),
										$author$project$Main$fetchCards(
											_List_fromArray(
												[
													{bt: id, bx: fallbackName}
												])));
								} else {
									var _v49 = _v47.a;
									var _v50 = _v47.b;
									return A2(
										open,
										$author$project$Main$CardNotFound(id),
										$elm$core$Platform$Cmd$none);
								}
							}
						}
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 26:
					var cardId = msg.a;
					var moveName = msg.b;
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var cache = model.f;
						var ctx = model.g;
						var _v52 = A2($elm$core$Dict$get, cardId, cache);
						if (!_v52.$) {
							var cardData = _v52.a;
							return _Utils_Tuple2(
								A7(
									$author$project$Main$Loaded,
									url,
									replay,
									i,
									g,
									$elm$core$Maybe$Just(
										A2($author$project$Main$ShowingMove, cardData, moveName)),
									cache,
									ctx),
								$elm$core$Platform$Cmd$none);
						} else {
							var _v53 = $author$project$CardSource$lookupFor(
								{bt: cardId, bx: cardId});
							if (!_v53.$) {
								return _Utils_Tuple2(
									A7(
										$author$project$Main$Loaded,
										url,
										replay,
										i,
										g,
										$elm$core$Maybe$Just(
											A2($author$project$Main$FetchingMove, cardId, moveName)),
										cache,
										ctx),
									$author$project$Main$fetchCards(
										_List_fromArray(
											[
												{bt: cardId, bx: cardId}
											])));
							} else {
								return _Utils_Tuple2(
									A7(
										$author$project$Main$Loaded,
										url,
										replay,
										i,
										g,
										$elm$core$Maybe$Just(
											$author$project$Main$CardNotFound(cardId)),
										cache,
										ctx),
									$elm$core$Platform$Cmd$none);
							}
						}
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 27:
					var info = msg.a;
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var cache = model.f;
						var ctx = model.g;
						return _Utils_Tuple2(
							A7(
								$author$project$Main$Loaded,
								url,
								replay,
								i,
								g,
								$elm$core$Maybe$Just(
									$author$project$Main$ShowingDamageInfo(info)),
								cache,
								ctx),
							$elm$core$Platform$Cmd$none);
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 28:
					var refs = msg.a;
					var result = msg.b;
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var outerPopup = model.e;
						var cache = model.f;
						var ctx = model.g;
						if (!result.$) {
							var body = result.a;
							var answer = A2(
								$elm$core$Maybe$withDefault,
								{gC: _List_Nil, e3: _List_Nil},
								$author$project$CardSource$decodeResponse(body));
							var byKey = $elm$core$Dict$fromList(
								A2(
									$elm$core$List$map,
									function (c) {
										return _Utils_Tuple2(c.bX, c);
									},
									answer.gC));
							var found = A2(
								$elm$core$List$filterMap,
								function (ref) {
									return A2(
										$elm$core$Maybe$map,
										function (c) {
											return _Utils_Tuple2(
												ref.bt,
												A2(
													$author$project$Main$withExactImage,
													ref,
													$author$project$Main$apiCardToCardData(c)));
										},
										A2(
											$elm$core$Maybe$andThen,
											function (lookup) {
												return A2($elm$core$Dict$get, lookup.bX, byKey);
											},
											$author$project$CardSource$lookupFor(ref)));
								},
								refs);
							var newCache = A3(
								$elm$core$List$foldl,
								F2(
									function (_v57, acc) {
										var id = _v57.a;
										var data = _v57.b;
										return A3($elm$core$Dict$insert, id, data, acc);
									}),
								cache,
								found);
							var unresolved = A2(
								$elm$core$List$filter,
								function (ref) {
									return !A2($elm$core$Dict$member, ref.bt, newCache);
								},
								refs);
							return _Utils_Tuple2(
								A7(
									$author$project$Main$Loaded,
									url,
									replay,
									i,
									g,
									A3(
										$author$project$Main$resolveCardPopup,
										newCache,
										A2(
											$elm$core$List$map,
											function ($) {
												return $.bt;
											},
											unresolved),
										outerPopup),
									newCache,
									ctx),
								$elm$core$Platform$Cmd$batch(
									_List_fromArray(
										[
											$author$project$Main$fetchFallbackCards(unresolved),
											A2(
											$author$project$Main$fetchTranslations,
											ctx.i,
											A2(
												$elm$core$List$filter,
												function (ref) {
													return A2($elm$core$Dict$member, ref.bt, newCache);
												},
												refs))
										])));
						} else {
							return _Utils_Tuple2(
								A7(
									$author$project$Main$Loaded,
									url,
									replay,
									i,
									g,
									A3($author$project$Main$resolveCardPopup, cache, _List_Nil, outerPopup),
									cache,
									ctx),
								$elm$core$Platform$Cmd$none);
						}
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 29:
					var refs = msg.a;
					var result = msg.b;
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var outerPopup = model.e;
						var cache = model.f;
						var ctx = model.g;
						var cards = function () {
							if (!result.$) {
								var body = result.a;
								return A2(
									$elm$core$Maybe$withDefault,
									_List_Nil,
									A2(
										$elm$core$Maybe$map,
										function ($) {
											return $.gC;
										},
										$author$project$CardSource$decodeResponse(body)));
							} else {
								return _List_Nil;
							}
						}();
						var byName = $elm$core$Dict$fromList(
							A2(
								$elm$core$List$map,
								function (c) {
									return _Utils_Tuple2(
										$author$project$CardSource$nameKey(c.bx),
										c);
								},
								cards));
						var byKey = $elm$core$Dict$fromList(
							A2(
								$elm$core$List$map,
								function (c) {
									return _Utils_Tuple2(c.bX, c);
								},
								cards));
						var found = A2(
							$elm$core$List$filterMap,
							function (ref) {
								return A2(
									$elm$core$Maybe$map,
									function (data) {
										return _Utils_Tuple2(ref.bt, data);
									},
									A2(
										$author$project$Main$orElseMaybe,
										$author$project$Main$imageOnlyCardData(ref),
										A2(
											$elm$core$Maybe$map,
											function (c) {
												return A2(
													$author$project$Main$withExactImage,
													ref,
													$author$project$Main$apiCardToCardData(c));
											},
											function () {
												var _v60 = $author$project$CardSource$energyLookup(ref);
												if (!_v60.$) {
													var lookup = _v60.a;
													return A2($elm$core$Dict$get, lookup.bX, byKey);
												} else {
													return A2(
														$elm$core$Dict$get,
														$author$project$CardSource$nameKey(ref.bx),
														byName);
												}
											}())));
							},
							refs);
						var newCache = A3(
							$elm$core$List$foldl,
							F2(
								function (_v59, acc) {
									var id = _v59.a;
									var data = _v59.b;
									return A3($elm$core$Dict$insert, id, data, acc);
								}),
							cache,
							found);
						return _Utils_Tuple2(
							A7(
								$author$project$Main$Loaded,
								url,
								replay,
								i,
								g,
								A3($author$project$Main$resolveCardPopup, newCache, _List_Nil, outerPopup),
								newCache,
								ctx),
							A2(
								$author$project$Main$fetchTranslations,
								ctx.i,
								A2(
									$elm$core$List$filter,
									function (ref) {
										return A2($elm$core$Dict$member, ref.bt, newCache);
									},
									refs)));
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 30:
					var code = msg.a;
					if (model.$ === 3) {
						var url = model.a;
						var replay = model.b;
						var i = model.c;
						var g = model.d;
						var popup = model.e;
						var cache = model.f;
						var ctx = model.g;
						var refs = A2(
							$elm$core$List$map,
							function (_v63) {
								var id = _v63.a;
								var data = _v63.b;
								return {
									bt: id,
									bx: A2($elm$core$Maybe$withDefault, id, data.bx)
								};
							},
							$elm$core$Dict$toList(cache));
						var language = $author$project$Main$validLanguage(code);
						return _Utils_Tuple2(
							A7(
								$author$project$Main$Loaded,
								url,
								replay,
								i,
								g,
								popup,
								cache,
								_Utils_update(
									ctx,
									{i: language})),
							$elm$core$Platform$Cmd$batch(
								_List_fromArray(
									[
										$author$project$Main$pushUrl(
										{
											h: $author$project$Main$encodeChoices(ctx.h),
											m: ctx.m,
											W: g,
											ct: i,
											i: language,
											J: url
										}),
										A2($author$project$Main$fetchTranslations, language, refs)
									])));
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 31:
					var language = msg.a;
					var refs = msg.b;
					var result = msg.c;
					var _v64 = _Utils_Tuple2(model, result);
					if ((_v64.a.$ === 3) && (!_v64.b.$)) {
						var _v65 = _v64.a;
						var url = _v65.a;
						var replay = _v65.b;
						var i = _v65.c;
						var g = _v65.d;
						var popup = _v65.e;
						var cache = _v65.f;
						var ctx = _v65.g;
						var body = _v64.b.a;
						if (!_Utils_eq(language, ctx.i)) {
							return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
						} else {
							var byKey = $elm$core$Dict$fromList(
								A2(
									$elm$core$List$map,
									function (c) {
										return _Utils_Tuple2(c.bX, c);
									},
									A2(
										$elm$core$Maybe$withDefault,
										_List_Nil,
										A2(
											$elm$core$Maybe$map,
											function ($) {
												return $.gC;
											},
											$author$project$CardSource$decodeResponse(body)))));
							var newCache = A3(
								$elm$core$List$foldl,
								F2(
									function (ref, acc) {
										var _v68 = _Utils_Tuple2(
											A2($elm$core$Dict$get, ref.bt, acc),
											A2(
												$elm$core$Maybe$andThen,
												function (lookup) {
													return A2($elm$core$Dict$get, lookup.bX, byKey);
												},
												$author$project$Main$translationLookup(ref)));
										if ((!_v68.a.$) && (!_v68.b.$)) {
											var entry = _v68.a.a;
											var api = _v68.b.a;
											return A3(
												$elm$core$Dict$insert,
												ref.bt,
												A4($author$project$Main$withTranslation, language, ref, api, entry),
												acc);
										} else {
											return acc;
										}
									}),
								cache,
								refs);
							var refreshed = function () {
								if ((!popup.$) && (popup.a.$ === 2)) {
									var _v67 = popup.a;
									var id = _v67.a;
									return A2(
										$author$project$Main$orElseMaybe,
										popup,
										A2(
											$elm$core$Maybe$map,
											$author$project$Main$ShowingCard(id),
											A2($elm$core$Dict$get, id, newCache)));
								} else {
									return popup;
								}
							}();
							return _Utils_Tuple2(
								A7($author$project$Main$Loaded, url, replay, i, g, refreshed, newCache, ctx),
								$elm$core$Platform$Cmd$none);
						}
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				case 32:
					if (model.$ === 3) {
						if (((!model.e.$) && (model.e.a.$ === 6)) && (!model.e.a.c.$)) {
							var url = model.a;
							var replay = model.b;
							var i = model.c;
							var g = model.d;
							var _v70 = model.e.a;
							var kind = _v70.a;
							var player = _v70.b;
							var cache = model.f;
							var ctx = model.g;
							return _Utils_Tuple2(
								A7(
									$author$project$Main$Loaded,
									url,
									replay,
									i,
									g,
									$elm$core$Maybe$Just(
										A3($author$project$Main$ShowingPile, kind, player, $elm$core$Maybe$Nothing)),
									cache,
									ctx),
								$elm$core$Platform$Cmd$none);
						} else {
							var url = model.a;
							var replay = model.b;
							var i = model.c;
							var g = model.d;
							var cache = model.f;
							var ctx = model.g;
							return _Utils_Tuple2(
								A7($author$project$Main$Loaded, url, replay, i, g, $elm$core$Maybe$Nothing, cache, ctx),
								$elm$core$Platform$Cmd$none);
						}
					} else {
						return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
					}
				default:
					return _Utils_Tuple2(model, $elm$core$Platform$Cmd$none);
			}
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
var $elm$core$List$concatMap = F2(
	function (f, list) {
		return $elm$core$List$concat(
			A2($elm$core$List$map, f, list));
	});
var $author$project$Main$attentionPlaces = function (everything) {
	var each = function (f) {
		return A2(
			$elm$core$List$concatMap,
			function (e) {
				return A2(
					$elm$core$List$map,
					function (_v0) {
						return _Utils_Tuple2(e.bd, e.a7);
					},
					f(e.dz));
			},
			everything);
	};
	var pendingPlaces = each(
		function (g) {
			return A2(
				$elm$core$List$filter,
				A2(
					$elm$core$Basics$composeL,
					$elm$core$Basics$not,
					function ($) {
						return $.gK;
					}),
				g.eM);
		});
	var problemPlaces = each(
		function ($) {
			return $.fO;
		});
	return {
		d7: pendingPlaces,
		d8: $elm$core$List$length(pendingPlaces),
		ed: $elm$core$List$length(problemPlaces),
		fO: problemPlaces
	};
};
var $author$project$Main$sectionLines = function (section) {
	switch (section.$) {
		case 0:
			var lines = section.a;
			return lines;
		case 1:
			var lines = section.b;
			return lines;
		case 2:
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
							if (!section.$) {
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
									return {a7: gi, dN: isSetup, bB: g, bd: si};
								}),
							wanted);
					}),
				replay.Z));
	});
var $elm$core$Set$Set_elm_builtin = $elm$core$Basics$identity;
var $elm$core$Set$empty = $elm$core$Dict$empty;
var $author$project$Main$emptyAttachments = _List_Nil;
var $author$project$Main$emptyDiscard = {eG: _List_Nil, fS: _List_Nil};
var $author$project$Main$emptyHand = {eG: _List_Nil, fS: _List_Nil};
var $author$project$Instances$emptyInstances = {di: $elm$core$Dict$empty, cK: $elm$core$Dict$empty, gC: $elm$core$Dict$empty, cQ: $elm$core$Dict$empty, g1: $elm$core$Dict$empty, fz: 0};
var $author$project$Main$emptyPiles = {cl: 0, cm: 0, a2: 60, a3: 60, bp: 0, bq: 0, ba: 0, bb: 0};
var $author$project$Main$emptyKnown = {
	aw: $author$project$Main$emptyAttachments,
	gJ: $elm$core$Dict$empty,
	eU: $elm$core$Dict$empty,
	ay: $author$project$Main$emptyDiscard,
	O: $author$project$Main$emptyHand,
	r: $author$project$Instances$emptyInstances,
	F: $author$project$Main$emptyPiles,
	cB: $elm$core$Set$empty,
	en: $elm$core$Maybe$Nothing,
	ca: $elm$core$Maybe$Nothing,
	bG: {eG: 60, fS: 60}
};
var $author$project$Main$applyActionToAttachments = F2(
	function (action, state) {
		switch (action.$) {
			case 13:
				var item = action.a.g0;
				var target = action.a.cE;
				var _v1 = target.aR;
				if (!_v1.$) {
					var iid = _v1.a;
					return A2(
						$elm$core$List$any,
						function (e) {
							return _Utils_eq(e.aS, iid);
						},
						state) ? A2(
						$elm$core$List$map,
						function (e) {
							return _Utils_eq(e.aS, iid) ? _Utils_update(
								e,
								{
									aT: A2($elm$core$List$cons, item, e.aT)
								}) : e;
						},
						state) : _Utils_ap(
						state,
						_List_fromArray(
							[
								{
								aS: iid,
								aT: _List_fromArray(
									[item])
							}
							]));
				} else {
					return state;
				}
			case 21:
				var pokemon = action.a.an;
				var _v2 = pokemon.aR;
				if (!_v2.$) {
					var iid = _v2.a;
					return A2(
						$elm$core$List$filter,
						function (e) {
							return !_Utils_eq(e.aS, iid);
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
			return _Utils_eq(c.bx, name) ? rest : A2(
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
				return _Utils_eq(e.aS, iid) ? _Utils_update(
					e,
					{
						aT: A2($author$project$Main$removeFirstByName, cardName, e.aT)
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
								return A2($author$project$Main$applyActionToAttachments, bullet.bk, bs);
							}),
						A2($author$project$Main$applyActionToAttachments, detail.bk, s),
						detail.dp);
				}),
			A2($author$project$Main$applyActionToAttachments, group.bk, state),
			group.eX);
		return A3(
			$elm$core$List$foldl,
			F2(
				function (effect, st) {
					if (effect.$ === 1) {
						var iid = effect.a;
						var card = effect.b;
						return A3($author$project$Main$removeAttachment, iid, card.bx, st);
					} else {
						return st;
					}
				}),
			afterActions,
			group.e1);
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
				var _v4 = d.bk;
				if (_v4.$ === 46) {
					var pokemon = _v4.a.an;
					return $elm$core$Maybe$Just(pokemon.bt);
				} else {
					return $elm$core$Maybe$Nothing;
				}
			},
			group.eX);
		var add = F3(
			function (maybeIid, amount, st) {
				if (!maybeIid.$) {
					var iid = maybeIid.a;
					return A3($author$project$Main$addDamageHp, iid, amount, st);
				} else {
					return st;
				}
			});
		var apply = F2(
			function (action, st) {
				switch (action.$) {
					case 20:
						var target = action.a.cE;
						if (!target.$) {
							var defender = target.a.gN;
							var damage = target.a.gJ;
							return A2($elm$core$List$member, defender.j.bt, preventedIds) ? st : A3(add, defender.aR, damage, st);
						} else {
							return st;
						}
					case 22:
						var pokemon = action.a.an;
						var amount = action.a.ez;
						return A3(add, pokemon.aR, amount, st);
					case 42:
						var pokemon = action.a.an;
						var counters = action.a.gI;
						return A3(add, pokemon.aR, counters * 10, st);
					case 45:
						var pokemon = action.a.an;
						var amount = action.a.ez;
						return A3(add, pokemon.aR, -amount, st);
					case 43:
						var pokemon = action.a.an;
						var count = action.a.E;
						return A3(add, pokemon.aR, count * 10, st);
					case 44:
						var count = action.a.E;
						var from = action.a.cr;
						var to = action.a.cG;
						return A3(
							add,
							to.aR,
							count * 10,
							A3(add, from.aR, -(count * 10), st));
					case 21:
						var pokemon = action.a.an;
						var _v2 = pokemon.aR;
						if (!_v2.$) {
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
					return A2(apply, detail.bk, st);
				}),
			A2(apply, group.bk, state),
			group.eX);
	});
var $author$project$Action$ZDiscard = 2;
var $author$project$Main$discardAdd = F4(
	function (red, player, cards, state) {
		return _Utils_eq(player, red) ? _Utils_update(
			state,
			{
				fS: _Utils_ap(state.fS, cards)
			}) : _Utils_update(
			state,
			{
				eG: _Utils_ap(state.eG, cards)
			});
	});
var $author$project$Main$removeFirstById = F2(
	function (targetId, list) {
		if (!list.b) {
			return _List_Nil;
		} else {
			var c = list.a;
			var rest = list.b;
			return _Utils_eq(c.bt, targetId) ? rest : A2(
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
						return A2($author$project$Main$removeFirstById, c.bt, acc);
					}),
				pile,
				cards);
		};
		return _Utils_eq(player, red) ? _Utils_update(
			state,
			{
				fS: removeAll(state.fS)
			}) : _Utils_update(
			state,
			{
				eG: removeAll(state.eG)
			});
	});
var $author$project$Main$applyGroupToDiscard = F3(
	function (red, discard, group) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (m, d) {
					var afterRemove = (m.cr === 2) ? A4($author$project$Main$discardRemove, red, m.f, m.gC, d) : d;
					return (m.cG === 2) ? A4($author$project$Main$discardAdd, red, m.f, m.gC, afterRemove) : afterRemove;
				}),
			discard,
			group.fu);
	});
var $author$project$Action$ZHand = 0;
var $author$project$Main$addCard = F4(
	function (red, player, card, hand) {
		return _Utils_eq(player, red) ? _Utils_update(
			hand,
			{
				fS: _Utils_ap(
					hand.fS,
					_List_fromArray(
						[card]))
			}) : _Utils_update(
			hand,
			{
				eG: _Utils_ap(
					hand.eG,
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
			A2($elm$core$List$repeat, n, 0));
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
						return $.bx;
					},
					slot),
				$elm$core$Maybe$Just(card.bx));
		};
		var isId = function (slot) {
			return _Utils_eq(
				A2(
					$elm$core$Maybe$map,
					function ($) {
						return $.bt;
					},
					slot),
				$elm$core$Maybe$Just(card.bt));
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
				fS: attempt(hand.fS)
			}) : _Utils_update(
			hand,
			{
				eG: attempt(hand.eG)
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
				fS: A2(dropLast, n, hand.fS)
			}) : _Utils_update(
			hand,
			{
				eG: A2(dropLast, n, hand.eG)
			});
	});
var $author$project$Main$applyMoveToHand = F3(
	function (red, m, hand) {
		var afterRemove = (!m.cr) ? ($elm$core$List$isEmpty(m.gC) ? A4($author$project$Main$removeN, red, m.f, m.E, hand) : A3(
			$elm$core$List$foldl,
			F2(
				function (c, h) {
					return A4($author$project$Main$removeCard, red, m.f, c, h);
				}),
			hand,
			m.gC)) : hand;
		return (!m.cG) ? ($elm$core$List$isEmpty(m.gC) ? A4($author$project$Main$addUnknowns, red, m.f, m.E, afterRemove) : A4($author$project$Main$addKnownCards, red, m.f, m.gC, afterRemove)) : afterRemove;
	});
var $author$project$Main$applyGroupToHand = F3(
	function (red, hand, group) {
		return A3(
			$elm$core$List$foldl,
			$author$project$Main$applyMoveToHand(red),
			hand,
			group.fu);
	});
var $author$project$Instances$clearActiveIf = F3(
	function (player, iid, state) {
		return _Utils_eq(
			A2($elm$core$Dict$get, player, state.di),
			$elm$core$Maybe$Just(iid)) ? _Utils_update(
			state,
			{
				di: A2($elm$core$Dict$remove, player, state.di)
			}) : state;
	});
var $author$project$Instances$appendToBench = F3(
	function (player, iid, state) {
		return _Utils_update(
			state,
			{
				cK: A3(
					$elm$core$Dict$update,
					player,
					function (ex) {
						return $elm$core$Maybe$Just(
							_Utils_ap(
								A2($elm$core$Maybe$withDefault, _List_Nil, ex),
								_List_fromArray(
									[iid])));
					},
					state.cK)
			});
	});
var $author$project$Instances$setActive = F3(
	function (player, iid, state) {
		return _Utils_update(
			state,
			{
				di: A3($elm$core$Dict$insert, player, iid, state.di)
			});
	});
var $author$project$Instances$enterPlay = F4(
	function (player, card, position, state) {
		var iid = state.fz;
		var s1 = _Utils_update(
			state,
			{
				gC: A3($elm$core$Dict$insert, iid, card, state.gC),
				fz: iid + 1
			});
		if (position === 1) {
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
				g1: A2(
					$elm$core$Dict$filter,
					F2(
						function (_v0, _v1) {
							var owner = _v0.a;
							return !_Utils_eq(owner, player);
						}),
					state.g1)
			});
	});
var $author$project$Instances$preEvolutions = F2(
	function (state, iid) {
		return A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2($elm$core$Dict$get, iid, state.cQ));
	});
var $author$project$Instances$removeFromBench = F3(
	function (player, iid, state) {
		return _Utils_update(
			state,
			{
				cK: A3(
					$elm$core$Dict$update,
					player,
					$elm$core$Maybe$map(
						$elm$core$List$filter(
							function (i) {
								return !_Utils_eq(i, iid);
							})),
					state.cK)
			});
	});
var $author$project$Instances$prependToBench = F3(
	function (player, iid, state) {
		var withoutIid = A3($author$project$Instances$removeFromBench, player, iid, state);
		return _Utils_update(
			withoutIid,
			{
				cK: A3(
					$elm$core$Dict$update,
					player,
					function (ex) {
						return $elm$core$Maybe$Just(
							A2(
								$elm$core$List$cons,
								iid,
								A2($elm$core$Maybe$withDefault, _List_Nil, ex)));
					},
					withoutIid.cK)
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
			case 6:
				var player = action.a.f;
				var card = action.a.j;
				var position = action.a.bz;
				return A4($author$project$Instances$enterPlay, player, card, position, state);
			case 11:
				var player = action.a.f;
				var card = action.a.j;
				var andPlayed = action.a.gs;
				if (!andPlayed.$) {
					var pos = andPlayed.a;
					return A4($author$project$Instances$enterPlay, player, card, pos, state);
				} else {
					return state;
				}
			case 21:
				var pokemon = action.a.an;
				var _v2 = pokemon.aR;
				if (!_v2.$) {
					var iid = _v2.a;
					return A3($author$project$Instances$retireInstance, pokemon.f, iid, state);
				} else {
					return state;
				}
			case 14:
				var from = action.a.cr;
				var to = action.a.cG;
				var instance = action.a.aR;
				if (!instance.$) {
					var iid = instance.a;
					return _Utils_update(
						state,
						{
							gC: A3($elm$core$Dict$insert, iid, to, state.gC),
							cQ: A3(
								$elm$core$Dict$insert,
								iid,
								A2(
									$elm$core$List$cons,
									from,
									A2($author$project$Instances$preEvolutions, state, iid)),
								state.cQ)
						});
				} else {
					return state;
				}
			case 15:
				var to = action.a.cG;
				var instance = action.a.aR;
				if (!instance.$) {
					var iid = instance.a;
					return _Utils_update(
						state,
						{
							gC: A3($elm$core$Dict$insert, iid, to, state.gC),
							cQ: A3(
								$elm$core$Dict$insert,
								iid,
								A2(
									$elm$core$List$drop,
									1,
									A2($author$project$Instances$preEvolutions, state, iid)),
								state.cQ)
						});
				} else {
					return state;
				}
			case 18:
				var to = action.a.cG;
				var instance = action.a.aR;
				if (!instance.$) {
					var iid = instance.a;
					return _Utils_update(
						state,
						{
							gC: A3($elm$core$Dict$insert, iid, to, state.gC),
							cQ: A2($elm$core$Dict$remove, iid, state.cQ)
						});
				} else {
					return state;
				}
			case 25:
				var pokemon = action.a.an;
				var _v6 = pokemon.aR;
				if (!_v6.$) {
					var iid = _v6.a;
					return _Utils_eq(
						A2($elm$core$Dict$get, pokemon.f, state.di),
						$elm$core$Maybe$Just(iid)) ? state : A3(
						$author$project$Instances$setActive,
						pokemon.f,
						iid,
						A3(
							$author$project$Instances$removeFromBench,
							pokemon.f,
							iid,
							A2($author$project$Instances$forgetMoved, pokemon.f, state)));
				} else {
					return state;
				}
			case 27:
				var player = action.a.f;
				var to = action.a.cG;
				var fromInstance = action.a.gV;
				var toInstance = action.a.hA;
				var outgoing = function (s) {
					if (!toInstance.$) {
						var t = toInstance.a;
						return $elm$core$String$isEmpty(to.bt) ? s : A3(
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
										g1: A3(
											$elm$core$Dict$insert,
											_Utils_Tuple2(player, to.bt),
											t,
											s.g1)
									})));
					} else {
						return s;
					}
				};
				var incoming = function (s) {
					if (!fromInstance.$) {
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
			case 26:
				var player = action.a.f;
				var card = action.a.j;
				var instance = action.a.aR;
				if (!instance.$) {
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
									g1: A3(
										$elm$core$Dict$insert,
										_Utils_Tuple2(player, card.bt),
										iid,
										state.g1)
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
				var _v0 = b.bk;
				if (_v0.$ === 53) {
					var cards = _v0.a;
					return $elm$core$Maybe$Just(cards);
				} else {
					return $elm$core$Maybe$Nothing;
				}
			},
			detail.dp));
};
var $author$project$Instances$applyDetailToInstances = F2(
	function (detail, state) {
		var _v0 = detail.bk;
		if (_v0.$ === 12) {
			var player = _v0.a.f;
			var position = _v0.a.bz;
			if (position === 1) {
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
			return A2($author$project$Instances$applyActionToInstances, detail.bk, state);
		}
	});
var $author$project$Instances$applyEffectToInstances = F2(
	function (effect, state) {
		if (effect.$ === 2) {
			var player = effect.a;
			var iid = effect.b;
			return A3($author$project$Instances$retireInstance, player, iid, state);
		} else {
			return state;
		}
	});
var $author$project$Instances$applyGroupToInstances = F2(
	function (group, state) {
		var s1 = A2($author$project$Instances$applyActionToInstances, group.bk, state);
		var s2 = A3(
			$elm$core$List$foldl,
			F2(
				function (detail, s) {
					return A3(
						$elm$core$List$foldl,
						F2(
							function (bullet, bs) {
								return A2($author$project$Instances$applyActionToInstances, bullet.bk, bs);
							}),
						A2($author$project$Instances$applyDetailToInstances, detail, s),
						detail.dp);
				}),
			s1,
			group.eX);
		return A3($elm$core$List$foldl, $author$project$Instances$applyEffectToInstances, s2, group.e1);
	});
var $author$project$Action$ZBuried = 6;
var $author$project$Action$ZDeck = 1;
var $author$project$Action$ZPrizes = 3;
var $author$project$Main$pilesBuriedDelta = F4(
	function (red, player, delta, piles) {
		return _Utils_eq(player, red) ? _Utils_update(
			piles,
			{
				cm: A2($elm$core$Basics$max, 0, piles.cm + delta)
			}) : _Utils_update(
			piles,
			{
				cl: A2($elm$core$Basics$max, 0, piles.cl + delta)
			});
	});
var $author$project$Main$pilesDeckDelta = F4(
	function (red, player, delta, piles) {
		return _Utils_eq(player, red) ? _Utils_update(
			piles,
			{a3: piles.a3 + delta}) : _Utils_update(
			piles,
			{a2: piles.a2 + delta});
	});
var $author$project$Main$pilesDiscardDelta = F4(
	function (red, player, delta, piles) {
		return _Utils_eq(player, red) ? _Utils_update(
			piles,
			{bq: piles.bq + delta}) : _Utils_update(
			piles,
			{bp: piles.bp + delta});
	});
var $author$project$Main$pilesPrizeDelta = F4(
	function (red, player, delta, piles) {
		return _Utils_eq(player, red) ? _Utils_update(
			piles,
			{bb: piles.bb + delta}) : _Utils_update(
			piles,
			{ba: piles.ba + delta});
	});
var $author$project$Main$applyMoveToPiles = F3(
	function (red, m, piles) {
		var delta = function (zone) {
			return (_Utils_eq(m.cG, zone) ? m.E : 0) - (_Utils_eq(m.cr, zone) ? m.E : 0);
		};
		return A4(
			$author$project$Main$pilesBuriedDelta,
			red,
			m.f,
			delta(6),
			A4(
				$author$project$Main$pilesPrizeDelta,
				red,
				m.f,
				delta(3),
				A4(
					$author$project$Main$pilesDiscardDelta,
					red,
					m.f,
					delta(2),
					A4(
						$author$project$Main$pilesDeckDelta,
						red,
						m.f,
						delta(1),
						piles))));
	});
var $author$project$Main$applyGroupToPiles = F3(
	function (red, piles, group) {
		return A3(
			$elm$core$List$foldl,
			$author$project$Main$applyMoveToPiles(red),
			piles,
			group.fu);
	});
var $author$project$Action$ZStadium = 7;
var $author$project$Main$stadiumCards = function (st) {
	return A2($elm$core$List$cons, st.j, st.aW);
};
var $author$project$Main$applyGroupToStadium = F2(
	function (stadium, group) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (m, st) {
					if (m.cG === 7) {
						var _v0 = _Utils_Tuple2(
							st,
							$elm$core$List$head(m.gC));
						_v0$2:
						while (true) {
							if (!_v0.a.$) {
								if (!_v0.b.$) {
									var current = _v0.a.a;
									var card = _v0.b.a;
									return (_Utils_eq(card.bx, current.j.bx) && ((!_Utils_eq(card.bt, current.j.bt)) && (!A2(
										$elm$core$List$any,
										function (c) {
											return _Utils_eq(c.bt, card.bt);
										},
										current.aW)))) ? $elm$core$Maybe$Just(
										_Utils_update(
											current,
											{
												aW: _Utils_ap(
													current.aW,
													_List_fromArray(
														[card]))
											})) : $elm$core$Maybe$Just(
										{j: card, aW: _List_Nil, f: m.f});
								} else {
									break _v0$2;
								}
							} else {
								if (!_v0.b.$) {
									var _v1 = _v0.a;
									var card = _v0.b.a;
									return $elm$core$Maybe$Just(
										{j: card, aW: _List_Nil, f: m.f});
								} else {
									break _v0$2;
								}
							}
						}
						return st;
					} else {
						if (m.cr === 7) {
							var _v2 = _Utils_Tuple2(
								st,
								$elm$core$List$head(m.gC));
							if ((!_v2.a.$) && (!_v2.b.$)) {
								var current = _v2.a.a;
								var card = _v2.b.a;
								var _v3 = A2(
									$elm$core$List$filter,
									function (c) {
										return !_Utils_eq(c.bt, card.bt);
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
											{j: first, aW: rest})) : st;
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
			group.fu);
	});
var $author$project$Main$breakdownText = function (b) {
	return A2(
		$elm$core$String$join,
		', ',
		_List_fromArray(
			[
				'deck ' + $elm$core$String$fromInt(b.eT),
				'prizes ' + $elm$core$String$fromInt(b.fM),
				'hand ' + $elm$core$String$fromInt(b.O),
				'active ' + $elm$core$String$fromInt(b.di),
				'bench ' + $elm$core$String$fromInt(b.cK),
				'attached ' + $elm$core$String$fromInt(b.gu),
				'discard ' + $elm$core$String$fromInt(b.ay),
				'stadium ' + $elm$core$String$fromInt(b.en),
				'buried ' + $elm$core$String$fromInt(b.dq)
			]));
};
var $author$project$Instances$slotOf = F2(
	function (state, iid) {
		return A2(
			$elm$core$Maybe$map,
			function (c) {
				return {j: c, aR: iid};
			},
			A2($elm$core$Dict$get, iid, state.gC));
	});
var $author$project$Instances$activeSlot = F2(
	function (state, player) {
		return A2(
			$elm$core$Maybe$andThen,
			$author$project$Instances$slotOf(state),
			A2($elm$core$Dict$get, player, state.di));
	});
var $author$project$Instances$benchIds = F2(
	function (state, player) {
		return A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2($elm$core$Dict$get, player, state.cK));
	});
var $author$project$Instances$benchSlots = F2(
	function (state, player) {
		return A2(
			$elm$core$List$filterMap,
			$author$project$Instances$slotOf(state),
			A2($author$project$Instances$benchIds, state, player));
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
					A2($elm$core$Dict$get, player, state.di))),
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
					return $.aT;
				},
				$elm$core$List$head(
					A2(
						$elm$core$List$filter,
						function (e) {
							return _Utils_eq(e.aS, iid);
						},
						state))));
	});
var $elm$core$List$sum = function (numbers) {
	return A3($elm$core$List$foldl, $elm$core$Basics$add, 0, numbers);
};
var $author$project$Main$cardCounts = F2(
	function (players, known) {
		var side = F2(
			function (player, isRed) {
				var stadium = function () {
					var _v0 = known.ca;
					if (!_v0.$) {
						var st = _v0.a;
						return _Utils_eq(
							_Utils_eq(st.f, players.fS),
							isRed) ? $elm$core$List$length(
							$author$project$Main$stadiumCards(st)) : 0;
					} else {
						return 0;
					}
				}();
				var prizes = isRed ? known.F.bb : known.F.ba;
				var hand = $elm$core$List$length(
					isRed ? known.O.fS : known.O.eG);
				var discard = isRed ? known.F.bq : known.F.bp;
				var deck = isRed ? known.F.a3 : known.F.a2;
				var buried = isRed ? known.F.cm : known.F.cl;
				var bench = $elm$core$List$length(
					A2($author$project$Instances$benchSlots, known.r, player));
				var attached = $elm$core$List$sum(
					A2(
						$elm$core$List$map,
						function (iid) {
							return $elm$core$List$length(
								A2($author$project$Main$lookupAttachments, known.aw, iid));
						},
						A2($author$project$Instances$instancesOf, known.r, player)));
				var active = _Utils_eq(
					A2($author$project$Instances$activeSlot, known.r, player),
					$elm$core$Maybe$Nothing) ? 0 : 1;
				return {di: active, gu: attached, cK: bench, dq: buried, eT: deck, ay: discard, O: hand, fM: prizes, en: stadium, bF: (((((((deck + prizes) + hand) + active) + bench) + attached) + discard) + stadium) + buried};
			});
		return {
			eG: A2(side, players.eG, false),
			fS: A2(side, players.fS, true)
		};
	});
var $author$project$Enrich$deckTopAfter = F2(
	function (before, group) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (action, tops) {
					switch (action.$) {
						case 34:
							var player = action.a.f;
							var card = action.a.j;
							return A3($elm$core$Dict$insert, player, card.bt, tops);
						case 10:
							var player = action.a.f;
							return A2($elm$core$Dict$remove, player, tops);
						case 11:
							var player = action.a.f;
							return A2($elm$core$Dict$remove, player, tops);
						case 9:
							var player = action.a.f;
							return A2($elm$core$Dict$remove, player, tops);
						case 37:
							var player = action.a.f;
							return A2($elm$core$Dict$remove, player, tops);
						case 36:
							var player = action.a.f;
							return A2($elm$core$Dict$remove, player, tops);
						case 40:
							var player = action.a.f;
							return A2($elm$core$Dict$remove, player, tops);
						default:
							return tops;
					}
				}),
			before,
			A2(
				$elm$core$List$cons,
				group.bk,
				A2(
					$elm$core$List$map,
					function ($) {
						return $.bk;
					},
					group.eX)));
	});
var $author$project$Main$cardIsInHand = F4(
	function (red, player, cardId, hand) {
		var playerHand = _Utils_eq(player, red) ? hand.fS : hand.eG;
		return A2(
			$elm$core$List$any,
			function (slot) {
				if (!slot.$) {
					var c = slot.a;
					return _Utils_eq(c.bt, cardId);
				} else {
					return false;
				}
			},
			playerHand);
	});
var $elm$core$Set$member = F2(
	function (key, _v0) {
		var dict = _v0;
		return A2($elm$core$Dict$member, key, dict);
	});
var $author$project$Main$enrichContext = F4(
	function (players, isSetup, groupChoices, known) {
		var red = players.fS;
		var handOf = function (player) {
			return _Utils_eq(player, red) ? known.O.fS : known.O.eG;
		};
		var discardOf = function (player) {
			return _Utils_eq(player, red) ? known.ay.fS : known.ay.eG;
		};
		return {
			_: function (iid) {
				return A2(
					$elm$core$List$concatMap,
					function ($) {
						return $.aT;
					},
					A2(
						$elm$core$List$filter,
						function (e) {
							return _Utils_eq(e.aS, iid);
						},
						known.aw));
			},
			bL: F2(
				function (iid, cardName) {
					return $elm$core$List$length(
						A2(
							$elm$core$List$filter,
							function (c) {
								return _Utils_eq(c.bx, cardName);
							},
							A2(
								$elm$core$List$concatMap,
								function ($) {
									return $.aT;
								},
								A2(
									$elm$core$List$filter,
									function (e) {
										return _Utils_eq(e.aS, iid);
									},
									known.aw))));
				}),
			aN: function (iid) {
				return A2(
					$elm$core$Maybe$withDefault,
					0,
					A2($elm$core$Dict$get, iid, known.gJ));
			},
			eU: function (player) {
				return A2($elm$core$Dict$get, player, known.eU);
			},
			eZ: F2(
				function (player, cardId) {
					return A2(
						$elm$core$List$any,
						function (c) {
							return _Utils_eq(c.bt, cardId);
						},
						discardOf(player));
				}),
			az: groupChoices,
			dH: F2(
				function (player, cardId) {
					return A4($author$project$Main$cardIsInHand, red, player, cardId, known.O);
				}),
			fc: function (player) {
				return A2(
					$elm$core$List$any,
					$elm$core$Basics$eq($elm$core$Maybe$Nothing),
					handOf(player));
			},
			fd: F2(
				function (player, name) {
					return A2(
						$elm$core$Maybe$map,
						function ($) {
							return $.bt;
						},
						$elm$core$List$head(
							A2(
								$elm$core$List$filter,
								function (c) {
									return _Utils_eq(c.bx, name) && (!_Utils_eq(c.bt, c.bx));
								},
								A2(
									$elm$core$List$filterMap,
									$elm$core$Basics$identity,
									handOf(player)))));
				}),
			fe: function (player) {
				return $elm$core$List$length(
					handOf(player));
			},
			r: known.r,
			cu: function (cardId) {
				return A2($elm$core$Set$member, cardId, known.cB);
			},
			dN: isSetup,
			fy: $elm$core$Maybe$Nothing,
			y: players,
			c9: known.en
		};
	});
var $author$project$Action$LeftPlay = F2(
	function (a, b) {
		return {$: 2, a: a, b: b};
	});
var $author$project$Action$ZActive = 4;
var $author$project$Action$ZBench = 5;
var $author$project$Action$Transformed = function (a) {
	return {$: 18, a: a};
};
var $author$project$Enrich$setRoleInstance = F3(
	function (role, iid, action) {
		var set = function (ref) {
			return _Utils_update(
				ref,
				{
					aR: $elm$core$Maybe$Just(iid)
				});
		};
		var _v0 = _Utils_Tuple2(role, action);
		_v0$16:
		while (true) {
			switch (_v0.a) {
				case 1:
					switch (_v0.b.$) {
						case 20:
							var u = _v0.b.a;
							return $author$project$Action$UsedAttack(
								_Utils_update(
									u,
									{
										cE: A2(
											$elm$core$Maybe$map,
											function (t) {
												return _Utils_update(
													t,
													{
														gN: set(t.gN)
													});
											},
											u.cE)
									}));
						case 44:
							var d = _v0.b.a;
							return $author$project$Action$MovedDamageCounters(
								_Utils_update(
									d,
									{
										cG: set(d.cG)
									}));
						default:
							break _v0$16;
					}
				case 0:
					switch (_v0.b.$) {
						case 13:
							var a = _v0.b.a;
							return $author$project$Action$Attached(
								_Utils_update(
									a,
									{
										cE: set(a.cE)
									}));
						case 14:
							var e = _v0.b.a;
							return $author$project$Action$Evolved(
								_Utils_update(
									e,
									{
										aR: $elm$core$Maybe$Just(iid)
									}));
						case 15:
							var d = _v0.b.a;
							return $author$project$Action$Devolved(
								_Utils_update(
									d,
									{
										aR: $elm$core$Maybe$Just(iid)
									}));
						case 18:
							var t = _v0.b.a;
							return $author$project$Action$Transformed(
								_Utils_update(
									t,
									{
										aR: $elm$core$Maybe$Just(iid)
									}));
						case 21:
							var k = _v0.b.a;
							return $author$project$Action$KnockedOut(
								{
									an: set(k.an)
								});
						case 22:
							var d = _v0.b.a;
							return $author$project$Action$TookDamage(
								_Utils_update(
									d,
									{
										an: set(d.an)
									}));
						case 42:
							var d = _v0.b.a;
							return $author$project$Action$PoisonCheckupDamage(
								_Utils_update(
									d,
									{
										an: set(d.an)
									}));
						case 45:
							var d = _v0.b.a;
							return $author$project$Action$HealedDamage(
								_Utils_update(
									d,
									{
										an: set(d.an)
									}));
						case 43:
							var d = _v0.b.a;
							return $author$project$Action$PlacedDamageCounters(
								_Utils_update(
									d,
									{
										an: set(d.an)
									}));
						case 44:
							var d = _v0.b.a;
							return $author$project$Action$MovedDamageCounters(
								_Utils_update(
									d,
									{
										cr: set(d.cr)
									}));
						case 25:
							var m = _v0.b.a;
							return $author$project$Action$MovedToActive(
								{
									an: set(m.an)
								});
						case 27:
							var sw = _v0.b.a;
							return $author$project$Action$Switched(
								_Utils_update(
									sw,
									{
										gV: $elm$core$Maybe$Just(iid)
									}));
						case 29:
							var d = _v0.b.a;
							return $author$project$Action$CardDiscardedFrom(
								_Utils_update(
									d,
									{
										an: set(d.an)
									}));
						case 30:
							var d = _v0.b.a;
							return $author$project$Action$NCardsDiscardedFrom(
								_Utils_update(
									d,
									{
										an: set(d.an)
									}));
						default:
							break _v0$16;
					}
				default:
					break _v0$16;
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
				A2($author$project$Instances$instancesOf, ctx.r, ctx.y.fS)) || A2(
				$elm$core$List$member,
				iid,
				A2($author$project$Instances$instancesOf, ctx.r, ctx.y.eG));
		};
		var choices = ctx.az;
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
				bk: A2(applyAt, 0, group.bk),
				eX: A2(
					$elm$core$List$indexedMap,
					F2(
						function (i, d) {
							return _Utils_update(
								d,
								{
									bk: A2(applyAt, i + 1, d.bk)
								});
						}),
					group.eX)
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
			return A2(ctx.bL, iid, item.bx) - A2(
				$elm$core$Maybe$withDefault,
				0,
				A2(
					$elm$core$Dict$get,
					_Utils_Tuple2(iid, item.bx),
					taken));
		};
		var holders = A2(
			$elm$core$List$filter,
			function (iid) {
				return (!_Utils_eq(
					$elm$core$Maybe$Just(iid),
					receiving)) && (left(iid) > 0);
			},
			A2($author$project$Enrich$instancesOf, ctx.r, player));
		var activeInstance = A2(
			$elm$core$Maybe$map,
			function ($) {
				return $.aR;
			},
			A2($author$project$Instances$activeSlot, ctx.r, player));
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
					return _Utils_eq(c.bt, cardId);
				},
				A2($elm$core$Dict$get, iid, state.gC)));
	});
var $author$project$Instances$activeOf = F3(
	function (state, player, cardId) {
		return A2(
			$elm$core$Maybe$andThen,
			function (iid) {
				return A3($author$project$Instances$cardIs, state, cardId, iid) ? $elm$core$Maybe$Just(iid) : $elm$core$Maybe$Nothing;
			},
			A2($elm$core$Dict$get, player, state.di));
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
						A3($author$project$Instances$activeOf, ctx.r, player, cardId)
					]))) + $elm$core$List$length(
			A3($author$project$Instances$benchOf, ctx.r, player, cardId));
	});
var $author$project$CardKnowledge$FromActive = 2;
var $author$project$CardKnowledge$matches = F2(
	function (appearance, action) {
		var _v0 = _Utils_Tuple2(appearance, action);
		_v0$4:
		while (true) {
			switch (_v0.a.$) {
				case 0:
					if (_v0.b.$ === 8) {
						var name = _v0.a.a;
						var card = _v0.b.a.j;
						return _Utils_eq(card.bx, name);
					} else {
						break _v0$4;
					}
				case 1:
					if (_v0.b.$ === 20) {
						var used = _v0.a.a;
						var attacker = _v0.b.a.dk;
						var move = _v0.b.a.cZ;
						return _Utils_eq(attacker.j.bx, used.an) && _Utils_eq(move, used.cZ);
					} else {
						break _v0$4;
					}
				case 2:
					if (_v0.b.$ === 20) {
						var name = _v0.a.a;
						var move = _v0.b.a.cZ;
						return _Utils_eq(move, name);
					} else {
						break _v0$4;
					}
				default:
					if (_v0.b.$ === 28) {
						var name = _v0.a.a;
						var card = _v0.b.a.j;
						return _Utils_eq(card.bx, name);
					} else {
						break _v0$4;
					}
			}
		}
		return false;
	});
var $author$project$CardKnowledge$Activated = function (a) {
	return {$: 3, a: a};
};
var $author$project$CardKnowledge$CountersOnActive = 3;
var $author$project$CardKnowledge$CountersOnBench = 4;
var $author$project$CardKnowledge$NewestCopy = 0;
var $author$project$CardKnowledge$OnePokemon = 1;
var $author$project$CardKnowledge$UsedMove = function (a) {
	return {$: 1, a: a};
};
var $author$project$CardKnowledge$targetEntries = _List_fromArray(
	[
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Powerful Hand', an: 'Alakazam'}),
		bx: 'Alakazam',
		b: 'Place 2 damage counters on your opponent\'s Active Pokémon for each card in your hand.',
		cE: 3
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Ghostly Blow', an: 'Annihilape'}),
		bx: 'Annihilape',
		b: 'Place 5 damage counters on 1 of your opponent\'s Benched Pokémon.',
		cE: 4
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Sunny Assist', an: 'Castform Sunny Form'}),
		bx: 'Castform Sunny Form',
		b: 'Move all Energy from this Pokémon to 1 of your Benched Pokémon.',
		cE: 2
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Phantom Dive', an: 'Dragapult ex'}),
		bx: 'Dragapult ex',
		b: 'Put 6 damage counters on your opponent\'s Benched Pokémon in any way you like.',
		cE: 4
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Golden Flame', an: 'Ethan\'s Ho-Oh ex'}),
		bx: 'Ethan\'s Ho-Oh ex',
		b: 'Once during your turn, you may attach up to 2 Basic [ R ] Energy cards from your hand to 1 of your Benched Ethan\'s Pokémon.',
		cE: 1
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Hex Hurl', an: 'Flutter Mane'}),
		bx: 'Flutter Mane',
		b: 'Put 2 damage counters on your opponent\'s Benched Pokémon in any way you like.',
		cE: 4
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Cold Cyclone', an: 'Frosmoth'}),
		bx: 'Frosmoth',
		b: 'Move a [ W ] Energy from this Pokémon to 1 of your Benched Pokémon.',
		cE: 2
	},
		{
		a: $author$project$CardKnowledge$Activated('Handheld Fan'),
		bx: 'Handheld Fan',
		b: 'If the Pokémon this is attached to is Active and is damaged by an attack, move an Energy from the Attacking Pokémon to 1 of your opponent\'s Benched Pokémon.',
		cE: 2
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Haunt', an: 'Haunter'}),
		bx: 'Haunter',
		b: 'Place 3 damage counters on your opponent\'s Active Pokémon.',
		cE: 3
	},
		{
		a: $author$project$CardKnowledge$Activated('Heavy Baton'),
		bx: 'Heavy Baton',
		b: 'If the Pokémon this card is attached to has a Retreat Cost of exactly 4, is in the Active Spot, and is Knocked Out by damage from an attack from your opponent\'s Pokémon, move up to 3 Basic Energy cards from that Pokémon to your Benched Pokémon in any way you like.',
		cE: 2
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Swirling Resentment', an: 'Hisuian Zoroark'}),
		bx: 'Hisuian Zoroark',
		b: 'Place damage counters on your opponent\'s Active Pokémon until its remaining HP is 50.',
		cE: 3
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Volt Cyclone', an: 'Iron Thorns ex'}),
		bx: 'Iron Thorns ex',
		b: 'Move an Energy from this Pokémon to 1 of your Benched Pokémon.',
		cE: 2
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Wheel Pass', an: 'Iron Treads'}),
		bx: 'Iron Treads',
		b: 'Move an Energy from this Pokémon to 1 of your Benched Pokémon.',
		cE: 2
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Reflect Energy', an: 'Keldeo'}),
		bx: 'Keldeo',
		b: 'Move an Energy from this Pokémon to 1 of your Benched Pokémon.',
		cE: 2
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Chi-Atsu', an: 'Medicham ex'}),
		bx: 'Medicham ex',
		b: 'Put damage counters on your opponent\'s Active Pokémon until its remaining HP is 50.',
		cE: 3
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Void Gale', an: 'Mega Gengar ex'}),
		bx: 'Mega Gengar ex',
		b: 'Move an Energy from this Pokémon to 1 of your Benched Pokémon.',
		cE: 2
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Ruler\'s Roar', an: 'Mega Rayquaza ex'}),
		bx: 'Mega Rayquaza ex',
		b: 'It only works as the Pokémon is played, so the energy goes to the copy just played.',
		cE: 0
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Photon Cord', an: 'Miraidon'}),
		bx: 'Miraidon',
		b: 'If this Pokémon is in the Active Spot and is Knocked Out by damage from an attack from your opponent\'s Pokémon, move up to 2 Basic [ L ] Energy cards from this Pokémon to 1 of your Benched Pokémon.',
		cE: 2
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Assassin\'s Magic', an: 'Mismagius'}),
		bx: 'Mismagius',
		b: 'If your opponent\'s Active Pokémon is affected by a Special Condition, place 6 damage counters on 1 of your opponent\'s Benched Pokémon.',
		cE: 4
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Barite Jail', an: 'Palossand ex'}),
		bx: 'Palossand ex',
		b: 'Put damage counters on each of your opponent\'s Benched Pokémon until its remaining HP is 100.',
		cE: 4
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Furtive Drop', an: 'Poltchageist'}),
		bx: 'Poltchageist',
		b: 'Place 1 damage counter on your opponent\'s Active Pokémon.',
		cE: 3
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Dastardly Jab', an: 'Scolipede'}),
		bx: 'Scolipede',
		b: 'Put damage counters on your opponent\'s Active Pokémon until its remaining HP is 10.',
		cE: 3
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Reflect Energy', an: 'Shaymin'}),
		bx: 'Shaymin',
		b: 'Move an Energy from this Pokémon to 1 of your Benched Pokémon.',
		cE: 2
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Delightful Kiss', an: 'Smoochum'}),
		bx: 'Smoochum',
		b: 'Both Energy cards go to the same Benched Pokémon.',
		cE: 1
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Hurricane', an: 'Tornadus'}),
		bx: 'Tornadus',
		b: 'Move a Basic Energy from this Pokémon to 1 of your Benched Pokémon.',
		cE: 2
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Scorching Cyclone', an: 'Volcanion ex'}),
		bx: 'Volcanion ex',
		b: 'Move an Energy from this Pokémon to 1 of your Benched Pokémon.',
		cE: 2
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Jet Cyclone', an: 'Yanmega ex'}),
		bx: 'Yanmega ex',
		b: 'Move 3 Energy from this Pokémon to 1 of your Benched Pokémon.',
		cE: 2
	}
	]);
var $author$project$CardKnowledge$targetsOf = function (group) {
	return A2(
		$elm$core$List$map,
		function ($) {
			return $.cE;
		},
		A2(
			$elm$core$List$filter,
			function (entry) {
				return A2($author$project$CardKnowledge$matches, entry.a, group.bk);
			},
			$author$project$CardKnowledge$targetEntries));
};
var $author$project$Enrich$hasTarget = F2(
	function (target, group) {
		return A2(
			$elm$core$List$member,
			target,
			$author$project$CardKnowledge$targetsOf(group));
	});
var $author$project$Enrich$isActiveAttachGroup = $author$project$Enrich$hasTarget(2);
var $author$project$CardKnowledge$AttachesFromBoard = {$: 3};
var $author$project$CardKnowledge$AttachesFromDiscard = {$: 1};
var $author$project$CardKnowledge$Combo = function (a) {
	return {$: 12, a: a};
};
var $author$project$CardKnowledge$DiscardsFromBoard = {$: 8};
var $author$project$CardKnowledge$DiscardsFromDeck = {$: 4};
var $author$project$CardKnowledge$DiscardsFromOpponentHand = {$: 7};
var $author$project$CardKnowledge$PlayedTrainer = function (a) {
	return {$: 0, a: a};
};
var $author$project$CardKnowledge$PlaysFromDiscard = {$: 9};
var $author$project$CardKnowledge$PlaysTwoCopies = {$: 10};
var $author$project$CardKnowledge$PutsOnDeckFromDiscard = {$: 11};
var $author$project$CardKnowledge$ReturnsFromBoardToHand = {$: 2};
var $author$project$CardKnowledge$ShufflesFromDiscard = {$: 0};
var $author$project$CardKnowledge$ShufflesOpponentBench = {$: 6};
var $author$project$CardKnowledge$entries = _List_fromArray(
	[
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Gentle Fin', an: 'Alomomola'}),
		bx: 'Alomomola',
		b: 'Once during your turn, if this Pokémon is in the Active Spot, you may put a Basic Pokémon with 70 HP or less from your discard pile onto your Bench.',
		c: $author$project$CardKnowledge$PlaysFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Assemble Alloy', an: 'Archaludon ex'}),
		bx: 'Archaludon ex',
		b: 'When you play this Pokémon from your hand to evolve 1 of your Pokémon during your turn, you may attach up to 2 Basic [ M ] Energy cards from your discard pile to your [ M ] Pokémon in any way you like.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Iceberg Breaker', an: 'Avalugg'}),
		bx: 'Avalugg',
		b: 'Discard the top 6 cards of your deck, and this attack does 60 damage for each Basic [ W ] Energy card you discarded in this way.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Bubble Gathering', an: 'Azumarill ex'}),
		bx: 'Azumarill ex',
		b: 'As often as you like during your turn, you may use this Ability. Move an Energy from 1 of your other Pokémon to this Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Seething Spirit', an: 'Blaziken ex'}),
		bx: 'Blaziken ex',
		b: 'Once during your turn, you may attach a Basic Energy card from your discard pile to 1 of your Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Happy Switch', an: 'Blissey ex'}),
		bx: 'Blissey ex',
		b: 'Once during your turn, you may move a Basic Energy from 1 of your Pokémon to another of your Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$Activated('Boomerang Energy'),
		bx: 'Boomerang Energy',
		b: 'Discarded by an attack\'s cost, it attaches itself again from the discard pile.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Brilliant Blender'),
		bx: 'Brilliant Blender',
		b: 'Search your deck for up to 5 cards and discard them. Then, shuffle your deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Caretaker'),
		bx: 'Caretaker',
		b: 'Draw 2 cards. If you drew any cards in this way and if Community Center is in play, shuffle this Caretaker into your deck instead of discarding it.',
		c: $author$project$CardKnowledge$ShufflesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Sunny Assist', an: 'Castform Sunny Form'}),
		bx: 'Castform Sunny Form',
		b: 'Move all Energy from this Pokémon to 1 of your Benched Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Controlled Burn', an: 'Centiskorch'}),
		bx: 'Centiskorch',
		b: 'Discard the top 2 cards of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Icicle Loop', an: 'Chien-Pao'}),
		bx: 'Chien-Pao',
		b: 'Put an Energy attached to this Pokémon into your hand.',
		c: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Cragalanche', an: 'Coalossal'}),
		bx: 'Coalossal',
		b: 'Discard the top 2 cards of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Metal Road', an: 'Cobalion ex'}),
		bx: 'Cobalion ex',
		b: 'Once during your turn, when this Pokémon moves from your Bench to the Active Spot, you may use this Ability. Move any amount of [ M ] Energy from your other Pokémon to this Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Bug Out', an: 'Combee'}),
		bx: 'Combee',
		b: 'Reveal the bottom 7 cards of your deck, and this attack does 50 damage for each Pokémon you find there that has the Bug Out attack. Then, shuffle any revealed Pokémon back into your deck. Discard the other cards.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Fade Out', an: 'Combee'}),
		bx: 'Combee',
		b: 'Put this Pokémon and all attached cards into your hand.',
		c: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Mountain Ramming', an: 'Cornerstone Mask Ogerpon'}),
		bx: 'Cornerstone Mask Ogerpon',
		b: 'Discard the top card of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Snip Snip', an: 'Crawdaunt'}),
		bx: 'Crawdaunt',
		b: 'Flip 2 coins. For each heads, discard the top card of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Tail Generator', an: 'Dedenne'}),
		bx: 'Dedenne',
		b: 'Choose Basic [ L ] Energy cards from your discard pile up to the amount of Energy attached to all of your opponent\'s Pokémon and attach them to your [ L ] Pokémon in any way you like.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Stomp Off', an: 'Deino'}),
		bx: 'Deino',
		b: 'Discard the top card of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Wash Out', an: 'Dewgong'}),
		bx: 'Dewgong',
		b: 'As often as you like during your turn, you may use this Ability. Move a [ W ] Energy from 1 of your Benched Pokémon to your Active Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Reversed Clock', an: 'Dialga'}),
		bx: 'Dialga',
		b: 'Shuffle up to 3 in any combination of Pokémon and Basic Energy cards from your discard pile into your deck.',
		c: $author$project$CardKnowledge$ShufflesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Energy Loop', an: 'Dipplin'}),
		bx: 'Dipplin',
		b: 'Put an Energy attached to this Pokémon into your hand.',
		c: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Balloon Return', an: 'Drifblim'}),
		bx: 'Drifblim',
		b: 'Put this Pokémon and all attached cards into your hand.',
		c: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Burrow', an: 'Drilbur'}),
		bx: 'Drilbur',
		b: 'Discard the top card of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Dig Dig Dig', an: 'Drilbur'}),
		bx: 'Drilbur',
		b: 'When you play this Pokémon from your hand onto your Bench during your turn, you may search your deck for up to 3 Basic [ F ] Energy cards and discard them. Then, shuffle your deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Dragon\'s Fury', an: 'Druddigon'}),
		bx: 'Druddigon',
		b: 'Attach a Basic [ R ] Energy card from your discard pile to 1 of your [ N ] Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Sudden Shearing', an: 'Durant ex'}),
		bx: 'Durant ex',
		b: 'When you play this Pokémon from your hand onto your Bench during your turn, you may discard the top card of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Come and Get You', an: 'Duskull'}),
		bx: 'Duskull',
		b: 'Put up to 3 Duskull from your discard pile onto your Bench.',
		c: $author$project$CardKnowledge$PlaysFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Dynamotor', an: 'Eelektrik'}),
		bx: 'Eelektrik',
		b: 'Once during your turn, you may attach a Basic Lightning Energy card from your discard pile to 1 of your Benched Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Sky Return', an: 'Emolga'}),
		bx: 'Emolga',
		b: 'Put this Pokémon and all attached cards into your hand.',
		c: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Energy Recycler'),
		bx: 'Energy Recycler',
		b: 'Shuffle up to 4 Basic Energy cards from your discard pile into your deck.',
		c: $author$project$CardKnowledge$ShufflesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Energy Switch'),
		bx: 'Energy Switch',
		b: 'Move a basic Energy from 1 of your Benched Pokémon to your Active Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Digging Claw', an: 'Excadrill'}),
		bx: 'Excadrill',
		b: 'Discard the top card of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Explorer\'s Guidance'),
		bx: 'Explorer\'s Guidance',
		b: 'Look at the top 6 cards of your deck and put 2 of them into your hand. Discard the other cards.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Startling Drop', an: 'Ferrothorn'}),
		bx: 'Ferrothorn',
		b: 'During your opponent\'s turn, if this Pokémon is discarded from your deck by an effect of an attack or Ability from your opponent\'s Pokémon, or by an effect of your opponent\'s Item or Supporter cards, discard the top 8 cards of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Sandy Flapping', an: 'Flygon'}),
		bx: 'Flygon',
		b: 'Once during your turn, when you play this Pokémon from your hand to evolve 1 of your Pokémon, you may use this Ability. You may also use this Ability if this Pokémon is in the Active Spot and is Knocked Out by damage from an attack from your opponent\'s Pokémon. Discard the top 2 cards of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Dragon Pulse', an: 'Fraxure'}),
		bx: 'Fraxure',
		b: 'Discard the top card of your deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Cold Cyclone', an: 'Frosmoth'}),
		bx: 'Frosmoth',
		b: 'Move a [ W ] Energy from this Pokémon to 1 of your Benched Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Energy Assist', an: 'Furfrou'}),
		bx: 'Furfrou',
		b: 'Attach a Basic Energy card from your discard pile to 1 of your Benched Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Psychic Embrace', an: 'Gardevoir ex'}),
		bx: 'Gardevoir ex',
		b: 'As often as you like during your turn, you may attach a Basic Psychic Energy card from your discard pile to 1 of your Psychic Pokémon. If you attached Energy to a Pokémon in this way, put 2 damage counters on that Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Glass Trumpet'),
		bx: 'Glass Trumpet',
		b: 'You can use this card only if you have any Tera Pokémon in play. Choose up to 2 of your Benched [ C ] Pokémon and attach a Basic Energy card from your discard pile to each of them.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Dragon Pulse', an: 'Goodra'}),
		bx: 'Goodra',
		b: 'Discard the top card of your deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Mischievous Painting', an: 'Grafaiai'}),
		bx: 'Grafaiai',
		b: 'Attach up to 3 Energy cards from your opponent\'s discard pile to their Pokémon in any way you like.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Great Haul Net'),
		bx: 'Great Haul Net',
		b: 'Choose 1 or both: • Shuffle up to 3 [ W ] Pokémon from your discard pile into your deck. • Shuffle up to 3 Basic [ W ] Energy cards from your discard pile into your deck.',
		c: $author$project$CardKnowledge$ShufflesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Land Collapse', an: 'Great Tusk'}),
		bx: 'Great Tusk',
		b: 'Discard the top card of your opponent\'s deck. If you played an Ancient Supporter card from your hand during this turn, discard 3 more cards in this way.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Hammer Arm', an: 'Gurdurr'}),
		bx: 'Gurdurr',
		b: 'Discard the top card of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$Activated('Handheld Fan'),
		bx: 'Handheld Fan',
		b: 'If the Pokémon this is attached to is Active and is damaged by an attack, move an Energy from the Attacking Pokémon to 1 of your opponent\'s Benched Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Dragon Pulse', an: 'Haxorus'}),
		bx: 'Haxorus',
		b: 'Discard the top 3 cards of your deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Rewarm', an: 'Heat Rotom ex'}),
		bx: 'Heat Rotom ex',
		b: 'This attack does 30 damage for each Basic [ R ] Energy card in your discard pile. Then, shuffle those cards into your deck.',
		c: $author$project$CardKnowledge$ShufflesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$Activated('Heavy Baton'),
		bx: 'Heavy Baton',
		b: 'If the Pokémon this card is attached to has a Retreat Cost of exactly 4, is in the Active Spot, and is Knocked Out by damage from an attack from your opponent\'s Pokémon, move up to 3 Basic Energy cards from that Pokémon to your Benched Pokémon in any way you like.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Twister Spewing', an: 'Hippowdon'}),
		bx: 'Hippowdon',
		b: 'If you played Tarragon from your hand during this turn, discard the top 3 cards of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Flames of Revival', an: 'Ho-Oh'}),
		bx: 'Ho-Oh',
		b: 'Put up to 3 Basic Pokémon from your discard pile onto your Bench.',
		c: $author$project$CardKnowledge$PlaysFromDiscard
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Hole-Digging Shovel'),
		bx: 'Hole-Digging Shovel',
		b: 'Discard the top 2 cards of your deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Crashing Headbutt', an: 'Hydreigon ex'}),
		bx: 'Hydreigon ex',
		b: 'Discard the top 3 cards of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Rapid Vernier', an: 'Iron Leaves ex'}),
		bx: 'Iron Leaves ex',
		b: 'When you play this Pokémon from your hand onto your Bench during your turn, you may switch it with your Active Pokémon. If you do, you may move any amount of Energy from your other Pokémon to this Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Destructo-Press', an: 'Iron Thorns'}),
		bx: 'Iron Thorns',
		b: 'Reveal the top 5 cards of your deck. This attack does 70 damage for each Future card you find there. Then, discard those Future cards and shuffle the other cards back into your deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Volt Cyclone', an: 'Iron Thorns ex'}),
		bx: 'Iron Thorns ex',
		b: 'Move an Energy from this Pokémon to 1 of your Benched Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Wheel Pass', an: 'Iron Treads'}),
		bx: 'Iron Treads',
		b: 'Move an Energy from this Pokémon to 1 of your Benched Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Swelling Wish', an: 'Jirachi'}),
		bx: 'Jirachi',
		b: 'Attach a Basic Energy card from your discard pile to 1 of your Benched Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Reflect Energy', an: 'Keldeo'}),
		bx: 'Keldeo',
		b: 'Move an Energy from this Pokémon to 1 of your Benched Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'King\'s Order', an: 'Kingdra ex'}),
		bx: 'Kingdra ex',
		b: 'Put up to 3 [ W ] Pokémon from your discard pile onto your Bench.',
		c: $author$project$CardKnowledge$PlaysFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Riptide', an: 'Kyogre'}),
		bx: 'Kyogre',
		b: 'This attack does 20 damage for each Basic [ W ] Energy card in your discard pile. Then, shuffle those cards into your deck.',
		c: $author$project$CardKnowledge$ShufflesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Abundant Harvest', an: 'Landorus'}),
		bx: 'Landorus',
		b: 'Attach a Basic [ F ] Energy card from your discard pile to this Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Fist of Focus', an: 'Landorus'}),
		bx: 'Landorus',
		b: 'Attach an Energy card from your discard pile to this Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Screw Knuckle', an: 'Landorus'}),
		bx: 'Landorus',
		b: 'Put an Energy attached to this Pokémon into your hand.',
		c: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Lustrous Assist', an: 'Latios'}),
		bx: 'Latios',
		b: 'Once during your turn, when your Mega Latias ex moves from your Bench to the Active Spot, you may use this Ability. Move any amount of Energy from your Benched Pokémon to your Active Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Fade Out', an: 'Lillie\'s Comfey'}),
		bx: 'Lillie\'s Comfey',
		b: 'Put this Pokémon and all attached cards into your hand.',
		c: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Brighten and Burn', an: 'Litwick'}),
		bx: 'Litwick',
		b: 'Look at the top card of your deck. You may discard that card.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Spike-Clad', an: 'Lycanroc'}),
		bx: 'Lycanroc',
		b: 'When you play this Pokémon from your hand to evolve 1 of your Pokémon during your turn, you may attach up to 2 Spiky Energy cards from your discard pile to this Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Turbo Edge', an: 'Lycanroc'}),
		bx: 'Lycanroc',
		b: 'Attach up to 2 Basic [ F ] Energy cards from your discard pile to your Benched Pokémon in any way you like.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Ground Burn', an: 'Magcargo ex'}),
		bx: 'Magcargo ex',
		b: 'Discard the top card of each player\'s deck. This attack does 140 more damage for each Energy card discarded in this way.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Overvolt Discharge', an: 'Magneton'}),
		bx: 'Magneton',
		b: 'Once during your turn, you may attach up to 3 Basic Energy cards from your discard pile to your [ L ] Pokémon in any way you like. If you use this Ability, this Pokémon is Knocked Out.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Bug Out', an: 'Masquerain'}),
		bx: 'Masquerain',
		b: 'Reveal the bottom 7 cards of your deck, and this attack does 50 damage for each Pokémon you find there that has the Bug Out attack. Then, shuffle any revealed Pokémon back into your deck. Discard the other cards.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Gnaw Together', an: 'Maushold'}),
		bx: 'Maushold',
		b: 'Flip a coin for each Maushold you have in play. For each heads, discard the top 2 cards of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Hammer-lanche', an: 'Mega Abomasnow ex'}),
		bx: 'Mega Abomasnow ex',
		b: 'Discard the top 6 cards of your deck, and this attack does 100 damage for each Basic [ W ] Energy card that you discarded in this way.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Undermine', an: 'Mega Excadrill ex'}),
		bx: 'Mega Excadrill ex',
		b: 'Discard the top 2 cards of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Void Gale', an: 'Mega Gengar ex'}),
		bx: 'Mega Gengar ex',
		b: 'Move an Energy from this Pokémon to 1 of your Benched Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Ninja Spinner', an: 'Mega Greninja ex'}),
		bx: 'Mega Greninja ex',
		b: 'You may put a [ W ] Energy attached to this Pokémon into your hand and have this attack do 80 more damage.',
		c: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Mountain Ramming', an: 'Mega Heracross ex'}),
		bx: 'Mega Heracross ex',
		b: 'Discard the top 2 cards of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Aura Jab', an: 'Mega Lucario ex'}),
		bx: 'Mega Lucario ex',
		b: 'Attach up to 3 Basic Fighting Energy cards from your discard pile to your Benched Pokémon in any way you like.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Outlaw Leg', an: 'Mega Scrafty ex'}),
		bx: 'Mega Scrafty ex',
		b: 'Discard a random card from your opponent\'s hand. Discard the top card of your opponent\'s deck.',
		c: $author$project$CardKnowledge$Combo(
			_List_fromArray(
				[$author$project$CardKnowledge$DiscardsFromOpponentHand, $author$project$CardKnowledge$DiscardsFromDeck]))
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Solar Transfer', an: 'Mega Venusaur ex'}),
		bx: 'Mega Venusaur ex',
		b: 'As often as you like during your turn, you may use this Ability. Move a Basic Grass Energy from 1 of your Pokémon to another of your Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Tuck Tail', an: 'Meowth ex'}),
		bx: 'Meowth ex',
		b: 'Put this Pokémon and all attached cards into your hand.',
		c: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Empower', an: 'Mewtwo'}),
		bx: 'Mewtwo',
		b: 'Attach up to 2 Basic Energy cards from your discard pile to 1 of your Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Photon Cord', an: 'Miraidon'}),
		bx: 'Miraidon',
		b: 'If this Pokémon is in the Active Spot and is Knocked Out by damage from an attack from your opponent\'s Pokémon, move up to 2 Basic [ L ] Energy cards from this Pokémon to 1 of your Benched Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Splashing Panic', an: 'Misty\'s Gyarados'}),
		bx: 'Misty\'s Gyarados',
		b: 'Discard the top 7 cards of your deck, and this attack does 70 damage for each Misty\'s Pokémon that you discarded in this way.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Misty\'s Psyduck'),
		bx: 'Misty\'s Psyduck',
		b: 'Flustered Leap, logged as \"played\" when the Pokémon is a revealed copy: discard the bottom card of your deck, discard all cards from this Pokémon and put it on top of your deck.',
		c: $author$project$CardKnowledge$Combo(
			_List_fromArray(
				[$author$project$CardKnowledge$DiscardsFromDeck, $author$project$CardKnowledge$DiscardsFromBoard, $author$project$CardKnowledge$PutsOnDeckFromDiscard]))
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Flustered Leap', an: 'Misty\'s Psyduck'}),
		bx: 'Misty\'s Psyduck',
		b: 'Once during your turn, if this Pokémon is on your Bench, you may discard the bottom card of your deck. If you do, discard all cards from this Pokémon and put this Pokémon on top of your deck.',
		c: $author$project$CardKnowledge$Combo(
			_List_fromArray(
				[$author$project$CardKnowledge$DiscardsFromDeck, $author$project$CardKnowledge$DiscardsFromBoard, $author$project$CardKnowledge$PutsOnDeckFromDiscard]))
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Pick and Stick', an: 'Morpeko'}),
		bx: 'Morpeko',
		b: 'Attach up to 2 Basic Energy cards from your discard pile to your Pokémon in any way you like.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Select a Snack', an: 'Morpeko'}),
		bx: 'Morpeko',
		b: 'Discard the top 3 cards of your deck and put 1 of them into your hand.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Snack Seek', an: 'Morpeko'}),
		bx: 'Morpeko',
		b: 'Once during your turn, you may look at the top card of your deck. You may discard that card.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Mud Stock', an: 'Mudsdale'}),
		bx: 'Mudsdale',
		b: 'Attach a Basic [ F ] Energy card from your discard pile to each of your Benched Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('N\'s PP Up'),
		bx: 'N\'s PP Up',
		b: 'Attach a Basic Energy card from your discard pile to 1 of your Benched N\'s Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('N\'s Plan'),
		bx: 'N\'s Plan',
		b: 'Move up to 2 Energy from your Benched Pokémon to your Active Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Supernatural Shapeshifter', an: 'Ninetales'}),
		bx: 'Ninetales',
		b: 'Discard the top card of your deck, and if that card is a Supporter card, use the effect of that card as the effect of this attack.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Energy Assist', an: 'Oricorio'}),
		bx: 'Oricorio',
		b: 'Attach up to 2 Basic Energy cards from your discard pile to 1 of your Benched Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Crackling Charge', an: 'Pachirisu'}),
		bx: 'Pachirisu',
		b: 'Flip 3 coins. Attach a number of Basic [ L ] Energy cards up to the number of heads from your discard pile to your Benched Pokémon in any way you like.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Pal Pad'),
		bx: 'Pal Pad',
		b: 'Shuffle 2 Supporter cards from your discard pile into your deck.',
		c: $author$project$CardKnowledge$ShufflesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Generator\'s Touch', an: 'Pawmot'}),
		bx: 'Pawmot',
		b: 'Once during your turn, you may use this Ability. Attach a Basic [ L ] Energy card from your discard pile to 1 of your Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Penny'),
		bx: 'Penny',
		b: 'Put 1 of your Basic Pokémon and all attached cards into your hand.',
		c: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Philippe'),
		bx: 'Philippe',
		b: 'Attach up to 2 Basic [ M ] Energy cards from your discard pile to 1 of your [ M ] Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$Activated('Powerglass'),
		bx: 'Powerglass',
		b: 'At the end of your turn (after your attack), if the Pokémon this card is attached to is in the Active Spot, you may attach a Basic Energy card from your discard pile to it.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Drenched Headbutt', an: 'Quagsire'}),
		bx: 'Quagsire',
		b: 'Discard the top 3 cards of your deck. This attack does 80 damage for each Energy card you discarded in this way.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Reboot Pod'),
		bx: 'Reboot Pod',
		b: 'Attach a Basic Energy card from your discard pile to each of your Future Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Regi Charge', an: 'Regice ex'}),
		bx: 'Regice ex',
		b: 'Attach up to 2 Basic [ W ] Energy cards from your discard pile to this Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Regi Charge', an: 'Regirock ex'}),
		bx: 'Regirock ex',
		b: 'Attach up to 2 Basic [ F ] Energy cards from your discard pile to this Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Regi Charge', an: 'Registeel ex'}),
		bx: 'Registeel ex',
		b: 'Attach up to 2 Basic [ M ] Energy cards from your discard pile to this Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Dig It Up', an: 'Rockruff'}),
		bx: 'Rockruff',
		b: 'Look at the top card of your deck. You may discard that card.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Rosa\'s Encouragement'),
		bx: 'Rosa\'s Encouragement',
		b: 'You can use this card only if you have more Prize cards remaining than your opponent. Attach up to 2 Basic Energy cards from your discard pile to 1 of your Stage 2 Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Sacred Ash'),
		bx: 'Sacred Ash',
		b: 'Shuffle up to 5 Pokémon from your discard pile into your deck.',
		c: $author$project$CardKnowledge$ShufflesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Dragon Pulse', an: 'Salamence ex'}),
		bx: 'Salamence ex',
		b: 'Discard the top 2 cards of your deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Booming Call', an: 'Salamence ex'}),
		bx: 'Salamence ex',
		b: 'Put up to 3 [ N ] Pokémon from your discard pile onto your Bench.',
		c: $author$project$CardKnowledge$PlaysFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Digging Claw', an: 'Sandslash'}),
		bx: 'Sandslash',
		b: 'Discard the top card of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Scoop Up Cyclone'),
		bx: 'Scoop Up Cyclone',
		b: 'Put 1 of your Pokémon and all attached cards into your hand.',
		c: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Reflect Energy', an: 'Shaymin'}),
		bx: 'Shaymin',
		b: 'Move an Energy from this Pokémon to 1 of your Benched Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Energy Loop', an: 'Shiftry'}),
		bx: 'Shiftry',
		b: 'Put an Energy attached to this Pokémon into your hand.',
		c: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Re-Brew', an: 'Sinistcha ex'}),
		bx: 'Sinistcha ex',
		b: 'Put 2 damage counters on 1 of your opponent\'s Pokémon for each Basic [ G ] Energy card in your discard pile. Then, shuffle those Energy cards into your deck.',
		c: $author$project$CardKnowledge$ShufflesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Bug Out', an: 'Sizzlipede'}),
		bx: 'Sizzlipede',
		b: 'Reveal the bottom 7 cards of your deck, and this attack does 50 damage for each Pokémon you find there that has the Bug Out attack. Then, shuffle any revealed Pokémon back into your deck. Discard the other cards.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Controlled Burn', an: 'Sizzlipede'}),
		bx: 'Sizzlipede',
		b: 'Discard the top card of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Seek Inspiration', an: 'Slowking'}),
		bx: 'Slowking',
		b: 'Discard the top card of your deck, and if that card is a Pokémon that doesn\'t have a Rule Box, choose 1 of its attacks and use it as this attack.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Energizing Sketch', an: 'Smeargle'}),
		bx: 'Smeargle',
		b: 'Flip 3 coins. Attach an amount of Basic Energy up to the number of heads from your discard pile to your Benched Pokémon in any way you like.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Bug Out', an: 'Spinarak'}),
		bx: 'Spinarak',
		b: 'Reveal the bottom 7 cards of your deck, and this attack does 50 damage for each Pokémon you find there that has the Bug Out attack. Then, shuffle any revealed Pokémon back into your deck. Discard the other cards.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Mountain Breaker', an: 'Spiritomb'}),
		bx: 'Spiritomb',
		b: 'Discard the top card of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Super Rod'),
		bx: 'Super Rod',
		b: 'Put up to 3 in any combination of Pokémon and Basic Energy cards from your discard pile into your deck.',
		c: $author$project$CardKnowledge$ShufflesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Happy Return', an: 'Swoobat'}),
		bx: 'Swoobat',
		b: 'Put 1 of your Benched Pokémon and all attached cards into your hand.',
		c: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Angelite', an: 'Sylveon ex'}),
		bx: 'Sylveon ex',
		b: 'Choose 2 of your opponent\'s Benched Pokémon. Shuffle those Pokémon and all attached cards into your opponent\'s deck. If 1 of your Pokémon used Angelite during your last turn, this attack can\'t be used.',
		c: $author$project$CardKnowledge$ShufflesOpponentBench
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Relentless Burrowing', an: 'Team Rocket\'s Diglett'}),
		bx: 'Team Rocket\'s Diglett',
		b: 'Flip a coin until you get tails. For each heads, discard the top card of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Mountain Munch', an: 'Team Rocket\'s Larvitar'}),
		bx: 'Team Rocket\'s Larvitar',
		b: 'Discard the top card of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Charging Up', an: 'Team Rocket\'s Spidops'}),
		bx: 'Team Rocket\'s Spidops',
		b: 'Once during your turn, you may attach a Basic Energy card from your discard pile to this Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Hurricane', an: 'Tornadus'}),
		bx: 'Tornadus',
		b: 'Move a Basic Energy from this Pokémon to 1 of your Benched Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Transformation Tome'),
		bx: 'Transformation Tome',
		b: 'You must play 2 Transformation Tome cards at once. (This effect works one time for 2 cards.) Choose a Basic Pokémon in your discard pile and switch it with 1 of your Basic Pokémon in play.',
		c: $author$project$CardKnowledge$PlaysTwoCopies
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Cracking Stomp', an: 'Tyranitar'}),
		bx: 'Tyranitar',
		b: 'Discard the top 2 cards of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Wreak Havoc', an: 'Tyrantrum'}),
		bx: 'Tyrantrum',
		b: 'Flip a coin until you get tails. For each heads, discard the top card of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Metal Coating', an: 'Varoom'}),
		bx: 'Varoom',
		b: 'Attach a Basic [ M ] Energy card from your discard pile to this Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Backfire', an: 'Volcanion'}),
		bx: 'Volcanion',
		b: 'Put 2 [ R ] Energy attached to this Pokémon into your hand.',
		c: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Scorching Cyclone', an: 'Volcanion ex'}),
		bx: 'Volcanion ex',
		b: 'Move an Energy from this Pokémon to 1 of your Benched Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Wally\'s Compassion'),
		bx: 'Wally\'s Compassion',
		b: 'Heal all damage from 1 of your Mega Evolution Pokémon ex. If you healed any damage in this way, put all Energy attached to that Pokémon into your hand.',
		c: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Entangling Whip', an: 'Wo-Chien'}),
		bx: 'Wo-Chien',
		b: 'Discard the top 3 cards of your deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Wondrous Patch'),
		bx: 'Wondrous Patch',
		b: 'Attach a Basic Psychic Energy card from your discard pile to 1 of your Benched Psychic Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Scoop Water', an: 'Wooper'}),
		bx: 'Wooper',
		b: 'Shuffle up to 3 Basic [ W ] Energy cards from your discard pile into your deck.',
		c: $author$project$CardKnowledge$ShufflesFromDiscard
	},
		{
		a: $author$project$CardKnowledge$PlayedTrainer('Xerosic\'s Machinations'),
		bx: 'Xerosic\'s Machinations',
		b: 'Your opponent discards cards from their hand until they have 3 cards in their hand.',
		c: $author$project$CardKnowledge$DiscardsFromOpponentHand
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Jet Cyclone', an: 'Yanmega ex'}),
		bx: 'Yanmega ex',
		b: 'Move 3 Energy from this Pokémon to 1 of your Benched Pokémon.',
		c: $author$project$CardKnowledge$AttachesFromBoard
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Jungle Whip', an: 'Zarude'}),
		bx: 'Zarude',
		b: 'You may put all Energy attached to this Pokémon into your hand to have this attack do 80 more damage.',
		c: $author$project$CardKnowledge$ReturnsFromBoardToHand
	},
		{
		a: $author$project$CardKnowledge$UsedMove(
			{cZ: 'Stomp Off', an: 'Zweilous'}),
		bx: 'Zweilous',
		b: 'Discard the top 2 cards of your opponent\'s deck.',
		c: $author$project$CardKnowledge$DiscardsFromDeck
	}
	]);
var $author$project$CardKnowledge$expand = function (rule) {
	if (rule.$ === 12) {
		var parts = rule.a;
		return A2($elm$core$List$concatMap, $author$project$CardKnowledge$expand, parts);
	} else {
		return _List_fromArray(
			[rule]);
	}
};
var $author$project$CardKnowledge$rulesOf = function (group) {
	return A2(
		$elm$core$List$concatMap,
		A2(
			$elm$core$Basics$composeR,
			function ($) {
				return $.c;
			},
			$author$project$CardKnowledge$expand),
		A2(
			$elm$core$List$filter,
			function (entry) {
				return A2($author$project$CardKnowledge$matches, entry.a, group.bk);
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
var $author$project$Enrich$isBoardAttachGroup = function (group) {
	return A2($author$project$Enrich$has, $author$project$CardKnowledge$AttachesFromBoard, group);
};
var $author$project$Enrich$orElse = F2(
	function (fallback, primary) {
		if (!primary.$) {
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
					var _v0 = detail.bk;
					if (_v0.$ === 13) {
						var player = _v0.a.f;
						var item = _v0.a.g0;
						var target = _v0.a.cE;
						var receiver = (A3($author$project$Enrich$copiesInPlay, ctx, target.f, target.j.bt) === 1) ? target.aR : $elm$core$Maybe$Nothing;
						var holders = A6(
							$author$project$Enrich$attachHolders,
							ctx,
							$author$project$Enrich$isActiveAttachGroup(group),
							taken,
							player,
							item,
							target.aR);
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
							if (!source.$) {
								var iid = source.a;
								return A3(
									$elm$core$Dict$insert,
									_Utils_Tuple2(iid, item.bx),
									A2(
										$elm$core$Maybe$withDefault,
										0,
										A2(
											$elm$core$Dict$get,
											_Utils_Tuple2(iid, item.bx),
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
										{ci: allHolders, fj: holders, g0: item, dU: line, f: player, ee: receiver, b9: source}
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
					group.eX)).b;
		}
	});
var $author$project$Instances$cardOf = F2(
	function (state, iid) {
		return A2($elm$core$Dict$get, iid, state.gC);
	});
var $author$project$Enrich$attachSourceChoices = F2(
	function (ctx, group) {
		var state = ctx.r;
		var slotText = F2(
			function (player, iid) {
				return (_Utils_eq(
					$elm$core$Maybe$Just(iid),
					A2(
						$elm$core$Maybe$map,
						function ($) {
							return $.aR;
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
							return $.bx;
						},
						A2($author$project$Instances$cardOf, state, iid))));
			});
		var signature = F2(
			function (player, iid) {
				return _Utils_Tuple2(
					A2(
						$elm$core$Maybe$map,
						function ($) {
							return $.bt;
						},
						A2($author$project$Instances$cardOf, state, iid)),
					_Utils_Tuple2(
						_Utils_eq(
							$elm$core$Maybe$Just(iid),
							A2(
								$elm$core$Maybe$map,
								function ($) {
									return $.aR;
								},
								A2($author$project$Instances$activeSlot, state, player))),
						_Utils_Tuple2(
							$elm$core$List$sort(
								A2(
									$elm$core$List$map,
									function ($) {
										return $.bt;
									},
									ctx._(iid))),
							ctx.aN(iid))));
			});
		var guessed = $elm$core$Dict$fromList(
			A2(
				$elm$core$List$map,
				function (st) {
					return _Utils_Tuple2(st.dU, st.b9);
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
					return A2($elm$core$List$member, iid, st.ci) ? $elm$core$Maybe$Just(iid) : $elm$core$Maybe$Nothing;
				},
				A2(
					$elm$core$Maybe$map,
					function ($) {
						return $.aR;
					},
					A2($author$project$Instances$activeSlot, state, st.f)));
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
								st.ee);
						},
						holders);
				};
				var offered = function () {
					var _v2 = activeHolder(st);
					if (!_v2.$) {
						var active = _v2.a;
						return $author$project$Enrich$isActiveAttachGroup(group) ? _List_fromArray(
							[active]) : fromOthers(st.ci);
					} else {
						return fromOthers(st.ci);
					}
				}();
				var _v0 = _Utils_Tuple2(
					A2(distinct, st.f, offered),
					st.b9);
				if ((_v0.a.b && _v0.a.b.b) && (!_v0.b.$)) {
					var options = _v0.a;
					var _v1 = options.b;
					var chosen = _v0.b.a;
					return $elm$core$Maybe$Just(
						{
							gA: A2(
								$elm$core$List$map,
								function (iid) {
									return {
										gu: $elm$core$List$length(
											ctx._(iid)),
										aR: iid,
										ht: A2(slotText, st.f, iid)
									};
								},
								options),
							j: st.g0,
							gG: chosen,
							gK: A2(
								$elm$core$Dict$member,
								_Utils_Tuple2(st.dU, 1),
								ctx.az),
							gW: A2(
								$elm$core$Maybe$withDefault,
								chosen,
								A2(
									$elm$core$Maybe$andThen,
									$elm$core$Basics$identity,
									A2($elm$core$Dict$get, st.dU, guessed))),
							fr: 'Moved ' + (st.g0.bx + ' from which Pokémon?'),
							dU: st.dU,
							f: st.f,
							hr: 1
						});
				} else {
					return $elm$core$Maybe$Nothing;
				}
			},
			A3($author$project$Enrich$attachSourceRun, ctx, ctx.az, group));
	});
var $author$project$Enrich$removeOne = F2(
	function (card, list) {
		if (!list.b) {
			return $elm$core$Maybe$Nothing;
		} else {
			var x = list.a;
			var rest = list.b;
			return _Utils_eq(x.bx, card.bx) ? $elm$core$Maybe$Just(rest) : A2(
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
				if (!_v1.$) {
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
		_v0$16:
		while (true) {
			switch (_v0.a) {
				case 1:
					switch (_v0.b.$) {
						case 20:
							var u = _v0.b.a;
							return A2(
								$elm$core$Maybe$andThen,
								function (t) {
									return t.gN.aR;
								},
								u.cE);
						case 44:
							var d = _v0.b.a;
							return d.cG.aR;
						default:
							break _v0$16;
					}
				case 0:
					switch (_v0.b.$) {
						case 13:
							var a = _v0.b.a;
							return a.cE.aR;
						case 14:
							var e = _v0.b.a;
							return e.aR;
						case 15:
							var d = _v0.b.a;
							return d.aR;
						case 18:
							var t = _v0.b.a;
							return t.aR;
						case 21:
							var k = _v0.b.a;
							return k.an.aR;
						case 22:
							var d = _v0.b.a;
							return d.an.aR;
						case 42:
							var d = _v0.b.a;
							return d.an.aR;
						case 45:
							var d = _v0.b.a;
							return d.an.aR;
						case 43:
							var d = _v0.b.a;
							return d.an.aR;
						case 44:
							var d = _v0.b.a;
							return d.cr.aR;
						case 25:
							var m = _v0.b.a;
							return m.an.aR;
						case 27:
							var sw = _v0.b.a;
							return sw.gV;
						case 29:
							var d = _v0.b.a;
							return d.an.aR;
						case 30:
							var d = _v0.b.a;
							return d.an.aR;
						default:
							break _v0$16;
					}
				default:
					break _v0$16;
			}
		}
		return $elm$core$Maybe$Nothing;
	});
var $author$project$Enrich$choicePoint = F7(
	function (ctx, line, now, post, guessAction, finalAction, info) {
		var state = function () {
			var _v16 = info.dP;
			if (!_v16) {
				return now;
			} else {
				return post;
			}
		}();
		var notJustMoved = function (copies_) {
			var _v14 = _Utils_Tuple2(
				info.cy,
				A2(
					$elm$core$Dict$get,
					_Utils_Tuple2(info.f, info.j.bt),
					state.g1));
			if (_v14.a && (!_v14.b.$)) {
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
							return _Utils_eq(a.bx, c.bx);
						},
						ctx._(iid)) || A2(
						$elm$core$List$any,
						function (p) {
							return _Utils_eq(p.bt, c.bt);
						},
						A2($author$project$Instances$preEvolutions, state, iid));
				},
				info.b1);
		};
		var holdsAll = function (iid) {
			return A2(
				$author$project$Enrich$subsetOf,
				info.b1,
				_Utils_ap(
					ctx._(iid),
					A2($author$project$Instances$preEvolutions, state, iid)));
		};
		var decided = A2(
			$elm$core$Dict$member,
			_Utils_Tuple2(line, info.hr),
			ctx.az);
		var benchIds = A2($author$project$Instances$benchIds, state, info.f);
		var activeId = A3($author$project$Instances$activeOf, state, info.f, info.j.bt);
		var positioned = function () {
			var _v13 = info.eu;
			switch (_v13) {
				case 0:
					return _Utils_ap(
						A2(
							$elm$core$List$filterMap,
							$elm$core$Basics$identity,
							_List_fromArray(
								[activeId])),
						A3($author$project$Instances$benchOf, state, info.f, info.j.bt));
				case 1:
					return A2(
						$elm$core$List$filterMap,
						$elm$core$Basics$identity,
						_List_fromArray(
							[activeId]));
				default:
					return A3($author$project$Instances$benchOf, state, info.f, info.j.bt);
			}
		}();
		var holdingCopies = function () {
			if ($elm$core$List$isEmpty(info.b1)) {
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
			if (info.b0 <= 0) {
				return holdingCopies;
			} else {
				var _v10 = A2(
					$elm$core$List$filter,
					function (iid) {
						return _Utils_cmp(
							ctx.aN(iid),
							info.b0) > -1;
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
			var _v8 = info.cP;
			if (_v8.$ === 1) {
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
									return $.bt;
								},
								$elm$core$List$head(
									A2($author$project$Instances$preEvolutions, state, iid))),
							$elm$core$Maybe$Just(toCard.bt));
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
				var _v7 = info.cq;
				if (_v7.$ === 1) {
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
			var _v6 = info.cN;
			if (_v6.$ === 1) {
				return notExcluded;
			} else {
				var listedCards_ = _v6.a;
				return A4(
					$author$project$Enrich$fittingKnockOut,
					ctx._,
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
			A2($author$project$Enrich$roleInstance, info.hr, finalAction));
		if ((_v0.a.b && _v0.a.b.b) && (!_v0.b.$)) {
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
								return $.bx;
							},
							A2($author$project$Instances$preEvolutions, state, iid)),
						$elm$core$List$sort(
							A2(
								$elm$core$List$map,
								function ($) {
									return $.bx;
								},
								ctx._(iid))),
						ctx.aN(iid)));
			};
			var guess = A2(
				$elm$core$Maybe$withDefault,
				chosen,
				A2($author$project$Enrich$roleInstance, info.hr, guessAction));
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
						gA: A2(
							$elm$core$List$map,
							function (iid) {
								return {
									gu: $elm$core$List$length(
										ctx._(iid)),
									aR: iid,
									ht: slotOf(iid)
								};
							},
							distinct),
						j: info.j,
						gG: chosen,
						gK: decided,
						gW: guess,
						fr: 'Which ' + (info.j.bx + '?'),
						dU: line,
						f: info.f,
						hr: info.hr
					});
			} else {
				return $elm$core$Maybe$Nothing;
			}
		} else {
			return $elm$core$Maybe$Nothing;
		}
	});
var $author$project$Enrich$ActiveOnly = 1;
var $author$project$Enrich$Anywhere = 0;
var $author$project$Enrich$BenchOnly = 2;
var $author$project$Enrich$countersWhereOf = function (group) {
	return A2($author$project$Enrich$hasTarget, 3, group) ? 1 : (A2($author$project$Enrich$hasTarget, 4, group) ? 2 : 0);
};
var $author$project$Enrich$defenderOwnerOf = function (action) {
	if (action.$ === 20) {
		var target = action.a.cE;
		return A2(
			$elm$core$Maybe$map,
			function (t) {
				return t.gN.f;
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
				return _Utils_eq(player, info.f) && _Utils_eq(card.bt, info.j.bt);
			});
		var isDiscard = function () {
			switch (lineAction.$) {
				case 29:
					return true;
				case 30:
					return true;
				default:
					return false;
			}
		}();
		return isDiscard && function () {
			switch (topAction.$) {
				case 21:
					var pokemon = topAction.a.an;
					return A2(sameAs, pokemon.f, pokemon.j);
				case 26:
					var player = topAction.a.f;
					var card = topAction.a.j;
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
				A2($elm$core$String$split, ', ', b.bB));
		},
		detail.dp);
};
var $author$project$Enrich$listedInGroup = function (group) {
	return _Utils_ap(
		A2(
			$elm$core$List$concatMap,
			function (d) {
				var _v0 = d.bk;
				switch (_v0.$) {
					case 29:
						var card = _v0.a.j;
						return _List_fromArray(
							[card]);
					case 30:
						return $author$project$Enrich$listedCards(d);
					default:
						return _List_Nil;
				}
			},
			group.eX),
		function () {
			var _v1 = group.bk;
			if (_v1.$ === 29) {
				var card = _v1.a.j;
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
		var _v0 = _Utils_Tuple2(action, info.hr);
		if ((_v0.a.$ === 13) && (!_v0.b)) {
			var _v1 = A2($elm$core$Dict$get, line, soleHolders);
			if (!_v1.$) {
				var holder = _v1.a;
				return _Utils_update(
					info,
					{
						cq: $elm$core$Maybe$Just(holder)
					});
			} else {
				return info;
			}
		} else {
			return info;
		}
	});
var $author$project$Enrich$AfterGroup = 1;
var $author$project$Enrich$AtLine = 0;
var $author$project$Enrich$roleInfos = F5(
	function (defenderOwner, countersAt, groupListed, listed, action) {
		var positional = function (position) {
			switch (position) {
				case 0:
					return 1;
				case 1:
					return 2;
				default:
					return 0;
			}
		};
		var info = F4(
			function (role, ref, kind, where__) {
				return {j: ref.j, cN: $elm$core$Maybe$Nothing, cP: $elm$core$Maybe$Nothing, cq: $elm$core$Maybe$Nothing, dP: kind, b0: 0, b1: _List_Nil, cy: false, f: ref.f, hr: role, eu: where__};
			});
		var holding = F2(
			function (cards, i) {
				return _Utils_update(
					i,
					{b1: cards});
			});
		switch (action.$) {
			case 13:
				var a = action.a;
				return _List_fromArray(
					[
						A4(
						info,
						0,
						a.cE,
						1,
						positional(a.bz))
					]);
			case 14:
				var e = action.a;
				return _List_fromArray(
					[
						A4(
						info,
						0,
						{j: e.cr, aR: $elm$core$Maybe$Nothing, f: e.f},
						0,
						positional(e.bz))
					]);
			case 18:
				var t = action.a;
				return _List_fromArray(
					[
						A4(
						info,
						0,
						{j: t.cr, aR: $elm$core$Maybe$Nothing, f: t.f},
						0,
						positional(t.bz))
					]);
			case 15:
				var d = action.a;
				return _List_fromArray(
					[
						function (i) {
						return _Utils_update(
							i,
							{
								cP: $elm$core$Maybe$Just(d.cG)
							});
					}(
						A4(
							info,
							0,
							{j: d.cr, aR: $elm$core$Maybe$Nothing, f: d.fF},
							0,
							positional(d.bz)))
					]);
			case 20:
				var u = action.a;
				var _v1 = u.cE;
				if (!_v1.$) {
					var t = _v1.a;
					return _List_fromArray(
						[
							A4(info, 1, t.gN, 1, 1)
						]);
				} else {
					return _List_Nil;
				}
			case 21:
				var k = action.a;
				return _List_fromArray(
					[
						function (i) {
						return _Utils_update(
							i,
							{
								cN: $elm$core$Maybe$Just(groupListed)
							});
					}(
						A4(info, 0, k.an, 0, 0))
					]);
			case 22:
				var d = action.a;
				return _List_fromArray(
					[
						A4(
						info,
						0,
						d.an,
						1,
						_Utils_eq(
							defenderOwner,
							$elm$core$Maybe$Just(d.an.f)) ? 2 : 0)
					]);
			case 42:
				var d = action.a;
				return _List_fromArray(
					[
						A4(info, 0, d.an, 1, 1)
					]);
			case 45:
				var d = action.a;
				return _List_fromArray(
					[
						function (i) {
						return _Utils_update(
							i,
							{b0: d.ez});
					}(
						A4(info, 0, d.an, 1, 0))
					]);
			case 43:
				var d = action.a;
				return _List_fromArray(
					[
						A4(info, 0, d.an, 1, countersAt)
					]);
			case 44:
				var d = action.a;
				return _List_fromArray(
					[
						function (i) {
						return _Utils_update(
							i,
							{b0: d.E * 10});
					}(
						A4(info, 0, d.cr, 1, 0)),
						function (i) {
						return _Utils_update(
							i,
							{cq: d.cr.aR});
					}(
						A4(info, 1, d.cG, 1, 0))
					]);
			case 25:
				var m = action.a;
				return _List_fromArray(
					[
						function (i) {
						return _Utils_update(
							i,
							{cy: true});
					}(
						A4(info, 0, m.an, 0, 2))
					]);
			case 27:
				var sw = action.a;
				return _List_fromArray(
					[
						function (i) {
						return _Utils_update(
							i,
							{cy: true});
					}(
						A4(
							info,
							0,
							{j: sw.cr, aR: $elm$core$Maybe$Nothing, f: sw.f},
							0,
							2))
					]);
			case 29:
				var d = action.a;
				return _List_fromArray(
					[
						A2(
						holding,
						_List_fromArray(
							[d.j]),
						A4(info, 0, d.an, 0, 0))
					]);
			case 30:
				var d = action.a;
				return _List_fromArray(
					[
						A2(
						holding,
						listed,
						A4(info, 0, d.an, 0, 0))
					]);
			default:
				return _List_Nil;
		}
	});
var $author$project$Enrich$soleHoldersOf = F2(
	function (ctx, group) {
		var withoutTargets = function (action) {
			if (action.$ === 13) {
				var a = action.a;
				var target = a.cE;
				return $author$project$Action$Attached(
					_Utils_update(
						a,
						{
							cE: _Utils_update(
								target,
								{aR: $elm$core$Maybe$Nothing})
						}));
			} else {
				return action;
			}
		};
		var blind = _Utils_update(
			group,
			{
				eX: A2(
					$elm$core$List$map,
					function (d) {
						return _Utils_update(
							d,
							{
								bk: withoutTargets(d.bk)
							});
					},
					group.eX)
			});
		return $elm$core$Dict$fromList(
			A2(
				$elm$core$List$filterMap,
				function (st) {
					return A2(
						$elm$core$Maybe$map,
						function (iid) {
							return _Utils_Tuple2(st.dU, iid);
						},
						st.b9);
				},
				A3($author$project$Enrich$attachSourceRun, ctx, ctx.az, blind)));
	});
var $author$project$Enrich$choicePointsOf = F5(
	function (ctx, guessed, group, post, lineStates) {
		var listedOf = function (g) {
			return A2(
				$elm$core$List$cons,
				_List_Nil,
				A2($elm$core$List$map, $author$project$Enrich$listedCards, g.eX));
		};
		var actionsOf = function (g) {
			return A2(
				$elm$core$List$cons,
				g.bk,
				A2(
					$elm$core$List$map,
					function ($) {
						return $.bk;
					},
					g.eX));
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
		var onePokemon = A2($author$project$Enrich$hasTarget, 1, group);
		var newestCopy = A2($author$project$Enrich$hasTarget, 0, group);
		var laterAttachToSame = F2(
			function (line, action) {
				if (action.$ === 13) {
					var target = action.a.cE;
					return A2(
						$elm$core$List$any,
						function (_v14) {
							var earlier = _v14.b;
							if (earlier.$ === 13) {
								var e = earlier.a;
								return _Utils_eq(e.cE.f, target.f) && _Utils_eq(e.cE.j.bt, target.j.bt);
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
			if (action.$ === 13) {
				return true;
			} else {
				return false;
			}
		};
		var hittableCopies = F2(
			function (line, info) {
				var state = A2(
					$elm$core$Maybe$withDefault,
					ctx.r,
					$elm$core$List$head(
						A2($elm$core$List$drop, line, lineStates)));
				var _v10 = $author$project$Enrich$countersWhereOf(group);
				switch (_v10) {
					case 2:
						return $elm$core$List$length(
							A3($author$project$Instances$benchOf, state, info.f, info.j.bt));
					case 1:
						return A2(
							$elm$core$Maybe$withDefault,
							0,
							A2(
								$elm$core$Maybe$map,
								function (_v11) {
									return 1;
								},
								A3($author$project$Instances$activeOf, state, info.f, info.j.bt)));
					default:
						return A3($author$project$Enrich$copiesInPlay, ctx, info.f, info.j.bt);
				}
			});
		var identicalHitsOnAllCopies = F3(
			function (line, info, action) {
				switch (action.$) {
					case 22:
						var pokemon = action.a.an;
						var amount = action.a.ez;
						var sameHit = function (a) {
							if (a.$ === 22) {
								var h = a.a;
								return _Utils_eq(h.an.f, pokemon.f) && (_Utils_eq(h.an.j.bt, pokemon.j.bt) && _Utils_eq(h.ez, amount));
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
							_Utils_Tuple2(line, info.hr),
							ctx.az)) && ((A3($author$project$Enrich$copiesInPlay, ctx, pokemon.f, pokemon.j.bt) >= 2) && (_Utils_cmp(
							hits,
							A3($author$project$Enrich$copiesInPlay, ctx, pokemon.f, pokemon.j.bt)) > -1));
					case 43:
						var pokemon = action.a.an;
						var count = action.a.E;
						var sameHit = function (a) {
							if (a.$ === 43) {
								var h = a.a;
								return _Utils_eq(h.an.f, pokemon.f) && (_Utils_eq(h.an.j.bt, pokemon.j.bt) && _Utils_eq(h.E, count));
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
							_Utils_Tuple2(line, info.hr),
							ctx.az)) && ((A2(hittableCopies, line, info) >= 2) && (_Utils_cmp(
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
						if (finalAction.$ === 13) {
							var item = finalAction.a.g0;
							var target = finalAction.a.cE;
							return _Utils_eq(
								target.aR,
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
					_: function (iid) {
						return _Utils_ap(
							ctx._(iid),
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
							ctx.r,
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
												return !((line > 0) && A3($author$project$Enrich$isOwnDiscard, group.bk, finalAction, info));
											},
											A2(
												$elm$core$List$map,
												A3($author$project$Enrich$notOnItsHolder, soleHolders, line, finalAction),
												A5(
													$author$project$Enrich$roleInfos,
													$author$project$Enrich$defenderOwnerOf(group.bk),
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
			var _v0 = detail.bk;
			switch (_v0.$) {
				case 15:
					var d = _v0.a;
					return _Utils_Tuple2(
						A3($elm$core$Dict$insert, d.cr.bt, d.fF, owners),
						_Utils_ap(
							acc,
							_List_fromArray(
								[detail])));
				case 32:
					var info = _v0.a;
					var card = info.j;
					var _v1 = A2(
						$elm$core$Maybe$andThen,
						function (c) {
							return A2($elm$core$Dict$get, c.bt, owners);
						},
						card);
					if (!_v1.$) {
						var owner = _v1.a;
						return (!_Utils_eq(owner, info.f)) ? _Utils_Tuple2(
							owners,
							_Utils_ap(
								acc,
								_List_fromArray(
									[
										_Utils_update(
										detail,
										{
											bk: $author$project$Action$MovedToHand(
												_Utils_update(
													info,
													{f: owner})),
											bB: A3($elm$core$String$replace, info.f, owner, detail.bB)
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
			eX: A3(
				$elm$core$List$foldl,
				step,
				_Utils_Tuple2($elm$core$Dict$empty, _List_Nil),
				group.eX).b
		});
};
var $author$project$Enrich$isActive = F3(
	function (ctx, player, cardId) {
		return !_Utils_eq(
			A3($author$project$Instances$activeOf, ctx.r, player, cardId),
			$elm$core$Maybe$Nothing);
	});
var $author$project$Enrich$onBench = F3(
	function (ctx, player, cardId) {
		return !$elm$core$List$isEmpty(
			A3($author$project$Instances$benchOf, ctx.r, player, cardId));
	});
var $author$project$Enrich$correctDiscardOwners = F2(
	function (ctx, group) {
		var retarget = F3(
			function (oldPlayer, newPlayer, raw) {
				return A3($elm$core$String$replace, ' from ' + (oldPlayer + '\'s'), ' from ' + (newPlayer + '\'s'), raw);
			});
		var otherPlayerOf = function (player) {
			return _Utils_eq(player, ctx.y.fS) ? ctx.y.eG : ctx.y.fS;
		};
		var onField = F2(
			function (player, cardId) {
				return A3($author$project$Enrich$onBench, ctx, player, cardId) || A3($author$project$Enrich$isActive, ctx, player, cardId);
			});
		var fixedOwner = function (pokemon) {
			return A2(onField, pokemon.f, pokemon.j.bt) ? $elm$core$Maybe$Nothing : (A2(
				onField,
				otherPlayerOf(pokemon.f),
				pokemon.j.bt) ? $elm$core$Maybe$Just(
				otherPlayerOf(pokemon.f)) : $elm$core$Maybe$Nothing);
		};
		var fixAction = F2(
			function (raw, action) {
				switch (action.$) {
					case 29:
						var card = action.a.j;
						var pokemon = action.a.an;
						var _v3 = fixedOwner(pokemon);
						if (!_v3.$) {
							var owner = _v3.a;
							return _Utils_Tuple2(
								$author$project$Action$CardDiscardedFrom(
									{
										j: card,
										an: _Utils_update(
											pokemon,
											{f: owner})
									}),
								A3(retarget, pokemon.f, owner, raw));
						} else {
							return _Utils_Tuple2(action, raw);
						}
					case 30:
						var pokemon = action.a.an;
						var count = action.a.E;
						var _v4 = fixedOwner(pokemon);
						if (!_v4.$) {
							var owner = _v4.a;
							return _Utils_Tuple2(
								$author$project$Action$NCardsDiscardedFrom(
									{
										E: count,
										an: _Utils_update(
											pokemon,
											{f: owner})
									}),
								A3(retarget, pokemon.f, owner, raw));
						} else {
							return _Utils_Tuple2(action, raw);
						}
					default:
						return _Utils_Tuple2(action, raw);
				}
			});
		var fixDetail = function (detail) {
			var _v1 = A2(fixAction, detail.bB, detail.bk);
			var action = _v1.a;
			var raw = _v1.b;
			return _Utils_update(
				detail,
				{bk: action, bB: raw});
		};
		var _v0 = A2(fixAction, group.bB, group.bk);
		var topAction = _v0.a;
		var topRaw = _v0.b;
		return _Utils_update(
			group,
			{
				bk: topAction,
				eX: A2($elm$core$List$map, fixDetail, group.eX),
				bB: topRaw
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
				var _v3 = b.bk;
				if (_v3.$ === 53) {
					return true;
				} else {
					return false;
				}
			},
			detail.dp);
		var correctPlayer = hasRevealedCards ? players.fS : players.eG;
		var _v0 = detail.bk;
		switch (_v0.$) {
			case 10:
				var player = _v0.a.f;
				var count = _v0.a.E;
				return (!_Utils_eq(player, correctPlayer)) ? _Utils_update(
					detail,
					{
						bk: $author$project$Action$DrewCount(
							{E: count, f: correctPlayer}),
						bB: A3(replacePlayer, player, correctPlayer, detail.bB)
					}) : detail;
			case 36:
				var player = _v0.a.f;
				var card = _v0.a.j;
				var count = _v0.a.E;
				if (card.$ === 1) {
					return (!_Utils_eq(player, correctPlayer)) ? _Utils_update(
						detail,
						{
							bk: $author$project$Action$ShuffledInto(
								{j: $elm$core$Maybe$Nothing, E: count, f: correctPlayer}),
							bB: A3(replacePlayer, player, correctPlayer, detail.bB)
						}) : detail;
				} else {
					return detail;
				}
			case 35:
				var player = _v0.a.f;
				var card = _v0.a.j;
				var count = _v0.a.E;
				if (card.$ === 1) {
					return (!_Utils_eq(player, correctPlayer)) ? _Utils_update(
						detail,
						{
							bk: $author$project$Action$PutOnBottom(
								{j: $elm$core$Maybe$Nothing, E: count, f: correctPlayer}),
							bB: A3(
								$elm$core$String$replace,
								player + '\'s',
								correctPlayer + '\'s',
								A3(replacePlayer, player, correctPlayer, detail.bB))
						}) : detail;
				} else {
					return detail;
				}
			default:
				return detail;
		}
	});
var $author$project$Enrich$correctGroupPlayers = F2(
	function (ctx, group) {
		var singleShuffledIntoPlayer = function () {
			var shufflePlayers = A2(
				$elm$core$List$filterMap,
				function (d) {
					var _v11 = d.bk;
					if (_v11.$ === 36) {
						var player = _v11.a.f;
						return $elm$core$Maybe$Just(player);
					} else {
						return $elm$core$Maybe$Nothing;
					}
				},
				group.eX);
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
					var _v9 = d.bk;
					if (_v9.$ === 10) {
						var player = _v9.a.f;
						return $elm$core$Maybe$Just(player);
					} else {
						return $elm$core$Maybe$Nothing;
					}
				},
				group.eX);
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
					var _v7 = d.bk;
					if (_v7.$ === 37) {
						var player = _v7.a.f;
						return $elm$core$Maybe$Just(player);
					} else {
						return $elm$core$Maybe$Nothing;
					}
				},
				group.eX));
		var players = ctx.y;
		var playerHasPokemonOnBench = F2(
			function (p, cardId) {
				return A3($author$project$Enrich$onBench, ctx, p, cardId);
			});
		var playerHasPokemonActive = F2(
			function (p, cardId) {
				return A3($author$project$Enrich$isActive, ctx, p, cardId);
			});
		var otherPlayer = function (p) {
			return _Utils_eq(p, players.fS) ? players.eG : players.fS;
		};
		var hasRevealedShuffleFor = function (player) {
			return A2(
				$elm$core$List$any,
				function (d) {
					var _v5 = d.bk;
					if (_v5.$ === 36) {
						var info = _v5.a;
						return _Utils_eq(info.f, player) && A2(
							$elm$core$List$any,
							function (b) {
								var _v6 = b.bk;
								if (_v6.$ === 53) {
									return true;
								} else {
									return false;
								}
							},
							d.dp);
					} else {
						return false;
					}
				},
				group.eX);
		};
		var groupAttachPlayer = $elm$core$List$head(
			A2(
				$elm$core$List$filterMap,
				function (d) {
					var _v4 = d.bk;
					if (_v4.$ === 13) {
						var player = _v4.a.f;
						return $elm$core$Maybe$Just(player);
					} else {
						return $elm$core$Maybe$Nothing;
					}
				},
				group.eX));
		var correctDetail = function (detail) {
			var _v0 = detail.bk;
			switch (_v0.$) {
				case 10:
					var player = _v0.a.f;
					var count = _v0.a.E;
					if (!shuffleDeckPlayer.$) {
						var sp = shuffleDeckPlayer.a;
						if (!_Utils_eq(player, sp)) {
							var raw = A3($elm$core$String$replace, player + ' drew', sp + ' drew', detail.bB);
							return _Utils_update(
								detail,
								{
									bk: $author$project$Action$DrewCount(
										{E: count, f: sp}),
									bB: raw
								});
						} else {
							return detail;
						}
					} else {
						return (_Utils_eq(
							singleDrewPlayer,
							$elm$core$Maybe$Just(player)) && hasRevealedShuffleFor(player)) ? detail : A2($author$project$Enrich$correctDetailPlayer, players, detail);
					}
				case 36:
					var player = _v0.a.f;
					var card = _v0.a.j;
					return _Utils_eq(card, $elm$core$Maybe$Nothing) ? ((_Utils_eq(
						singleDrewPlayer,
						$elm$core$Maybe$Just(player)) && hasRevealedShuffleFor(player)) ? detail : (_Utils_eq(
						singleShuffledIntoPlayer,
						$elm$core$Maybe$Just(player)) ? detail : A2($author$project$Enrich$correctDetailPlayer, players, detail))) : detail;
				case 35:
					var card = _v0.a.j;
					return _Utils_eq(card, $elm$core$Maybe$Nothing) ? A2($author$project$Enrich$correctDetailPlayer, players, detail) : detail;
				case 37:
					var player = _v0.a.f;
					if (!groupAttachPlayer.$) {
						var ap = groupAttachPlayer.a;
						return (!_Utils_eq(ap, player)) ? _Utils_update(
							detail,
							{
								bk: $author$project$Action$ShuffledDeck(
									{f: ap}),
								bB: A3($elm$core$String$replace, player + ' shuffled', ap + ' shuffled', detail.bB)
							}) : detail;
					} else {
						return detail;
					}
				case 38:
					var player = _v0.a.f;
					var correctPlayer = groupAttachPlayer;
					if (!correctPlayer.$) {
						var ap = correctPlayer.a;
						return (!_Utils_eq(ap, player)) ? _Utils_update(
							detail,
							{
								bk: $author$project$Action$ShuffledCards(
									{f: ap}),
								bB: A3($elm$core$String$replace, player + ' shuffled', ap + ' shuffled', detail.bB)
							}) : detail;
					} else {
						return detail;
					}
				case 44:
					var player = _v0.a.f;
					var count = _v0.a.E;
					var from = _v0.a.cr;
					var to = _v0.a.cG;
					var correctPokemon = function (pokemon) {
						var other = otherPlayer(pokemon.f);
						return A2(playerHasPokemonOnBench, pokemon.f, pokemon.j.bt) ? pokemon : (A2(playerHasPokemonActive, pokemon.f, pokemon.j.bt) ? pokemon : (A2(playerHasPokemonOnBench, other, pokemon.j.bt) ? _Utils_update(
							pokemon,
							{f: other}) : (A2(playerHasPokemonActive, other, pokemon.j.bt) ? _Utils_update(
							pokemon,
							{f: other}) : pokemon)));
					};
					var correctedFrom = correctPokemon(from);
					var correctedTo = correctPokemon(to);
					var correctedRaw = ((!_Utils_eq(correctedTo.f, to.f)) ? A2($elm$core$String$replace, ' to ' + (to.f + '\'s'), ' to ' + (correctedTo.f + '\'s')) : $elm$core$Basics$identity)(
						((!_Utils_eq(correctedFrom.f, from.f)) ? A2($elm$core$String$replace, ' from ' + (from.f + '\'s'), ' from ' + (correctedFrom.f + '\'s')) : $elm$core$Basics$identity)(detail.bB));
					return (_Utils_eq(correctedFrom, from) && _Utils_eq(correctedTo, to)) ? detail : _Utils_update(
						detail,
						{
							bk: $author$project$Action$MovedDamageCounters(
								{E: count, cr: correctedFrom, f: player, cG: correctedTo}),
							bB: correctedRaw
						});
				case 43:
					var player = _v0.a.f;
					var pokemon = _v0.a.an;
					var count = _v0.a.E;
					var other = otherPlayer(pokemon.f);
					var correctedPlayer = A2(playerHasPokemonOnBench, pokemon.f, pokemon.j.bt) ? pokemon.f : (A2(playerHasPokemonActive, pokemon.f, pokemon.j.bt) ? pokemon.f : (A2(playerHasPokemonOnBench, other, pokemon.j.bt) ? other : (A2(playerHasPokemonActive, other, pokemon.j.bt) ? other : pokemon.f)));
					return _Utils_eq(correctedPlayer, pokemon.f) ? detail : _Utils_update(
						detail,
						{
							bk: $author$project$Action$PlacedDamageCounters(
								{
									E: count,
									f: player,
									an: _Utils_update(
										pokemon,
										{f: correctedPlayer})
								}),
							bB: A3($elm$core$String$replace, ' on ' + (pokemon.f + '\'s'), ' on ' + (correctedPlayer + '\'s'), detail.bB)
						});
				default:
					return detail;
			}
		};
		return _Utils_update(
			group,
			{
				eX: A2($elm$core$List$map, correctDetail, group.eX)
			});
	});
var $author$project$Enrich$reattribute = F2(
	function (user, detail) {
		var swap = function (from) {
			return (!_Utils_eq(from, user)) ? A3($elm$core$String$replace, from + ' ', user + ' ', detail.bB) : detail.bB;
		};
		var _v0 = detail.bk;
		switch (_v0.$) {
			case 12:
				var info = _v0.a;
				return _Utils_update(
					detail,
					{
						bk: $author$project$Action$DrewAndPlayed(
							_Utils_update(
								info,
								{f: user})),
						bB: swap(info.f)
					});
			case 11:
				var info = _v0.a;
				return _Utils_update(
					detail,
					{
						bk: $author$project$Action$DrewCard(
							_Utils_update(
								info,
								{f: user})),
						bB: swap(info.f)
					});
			case 10:
				var info = _v0.a;
				return _Utils_update(
					detail,
					{
						bk: $author$project$Action$DrewCount(
							_Utils_update(
								info,
								{f: user})),
						bB: swap(info.f)
					});
			case 9:
				var info = _v0.a;
				return _Utils_update(
					detail,
					{
						bk: $author$project$Action$Drew(
							_Utils_update(
								info,
								{f: user})),
						bB: swap(info.f)
					});
			default:
				return detail;
		}
	});
var $author$project$Enrich$correctStadiumActivation = F2(
	function (ctx, group) {
		var _v0 = group.bk;
		if (_v0.$ === 8) {
			var player = _v0.a.f;
			var card = _v0.a.j;
			return (_Utils_eq(card.bt, card.bx) && _Utils_eq(
				ctx.c9,
				$elm$core$Maybe$Just(card.bx))) ? _Utils_update(
				group,
				{
					eX: A2(
						$elm$core$List$map,
						$author$project$Enrich$reattribute(player),
						group.eX)
				}) : group;
		} else {
			return group;
		}
	});
var $author$project$Action$CardDetached = F2(
	function (a, b) {
		return {$: 1, a: a, b: b};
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
						A3($author$project$Instances$benchOf, ctx.r, owner, card.bt));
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
				var _v0 = d.bk;
				if (_v0.$ === 36) {
					var player = _v0.a.f;
					return A2(
						$elm$core$List$concatMap,
						function (_v1) {
							var iid = _v1.a;
							return A2(
								$elm$core$List$map,
								$author$project$Action$CardDetached(iid),
								ctx._(iid));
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
			group.eX) : _List_Nil;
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
							return _Utils_Tuple2(st.dU, iid);
						},
						st.b9);
				},
				A3($author$project$Enrich$attachSourceRun, ctx, ctx.az, group)));
	});
var $author$project$Enrich$boardAttachDetachments = F2(
	function (ctx, group) {
		var sources = A2($author$project$Enrich$attachSourcesOf, ctx, group);
		return A2(
			$elm$core$List$filterMap,
			function (_v0) {
				var i = _v0.a;
				var d = _v0.b;
				var _v1 = d.bk;
				if (_v1.$ === 13) {
					var item = _v1.a.g0;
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
			A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, group.eX));
	});
var $author$project$Enrich$detachCards = F4(
	function (ctx, pokemon, cards, state) {
		var _v0 = pokemon.aR;
		if (_v0.$ === 1) {
			return state;
		} else {
			var preferred = _v0.a;
			var sameCopies = _Utils_ap(
				A2(
					$elm$core$List$filterMap,
					$elm$core$Basics$identity,
					_List_fromArray(
						[
							A3($author$project$Instances$activeOf, ctx.r, pokemon.f, pokemon.j.bt)
						])),
				A3($author$project$Instances$benchOf, ctx.r, pokemon.f, pokemon.j.bt));
			var playerInstances = _Utils_ap(
				sameCopies,
				A2(
					$elm$core$List$filter,
					function (iid) {
						return !A2($elm$core$List$member, iid, sameCopies);
					},
					A2($author$project$Enrich$instancesOf, ctx.r, pokemon.f)));
			var available = F3(
				function (taken, iid, cardId) {
					return A2(ctx.bL, iid, cardId) - A2(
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
					var holder = (A3(available, taken, preferred, card.bx) > 0) ? $elm$core$Maybe$Just(preferred) : $elm$core$List$head(
						A2(
							$elm$core$List$filter,
							function (iid) {
								return A3(available, taken, iid, card.bx) > 0;
							},
							playerInstances));
					if (!holder.$) {
						var iid = holder.a;
						return _Utils_Tuple2(
							A3(
								$elm$core$Dict$insert,
								_Utils_Tuple2(iid, card.bx),
								A2(
									$elm$core$Maybe$withDefault,
									0,
									A2(
										$elm$core$Dict$get,
										_Utils_Tuple2(iid, card.bx),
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
					case 29:
						var card = action.a.j;
						var pokemon = action.a.an;
						return A4(
							$author$project$Enrich$detachCards,
							ctx,
							pokemon,
							_List_fromArray(
								[card]),
							_Utils_Tuple2(taken, effects));
					case 30:
						var pokemon = action.a.an;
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
			_Utils_Tuple2(group.bk, _List_Nil),
			A2(
				$elm$core$List$map,
				function (d) {
					return _Utils_Tuple2(
						d.bk,
						$author$project$Enrich$listedCards(d));
				},
				group.eX));
		return $elm$core$List$reverse(
			A3(
				$elm$core$List$foldl,
				step,
				_Utils_Tuple2($elm$core$Dict$empty, _List_Nil),
				discards).b);
	});
var $author$project$Action$LeftActiveSpot = function (a) {
	return {$: 0, a: a};
};
var $author$project$Enrich$effectsOf = function (action) {
	switch (action.$) {
		case 26:
			var player = action.a.f;
			var card = action.a.j;
			var instance = action.a.aR;
			return _List_fromArray(
				[
					$author$project$Action$LeftActiveSpot(
					{j: card, aR: instance, f: player})
				]);
		case 27:
			var player = action.a.f;
			var to = action.a.cG;
			var toInstance = action.a.hA;
			return $elm$core$String$isEmpty(to.bt) ? _List_Nil : _List_fromArray(
				[
					$author$project$Action$LeftActiveSpot(
					{j: to, aR: toInstance, f: player})
				]);
		case 21:
			var pokemon = action.a.an;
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
		return {$: 2, a: a, b: b};
	});
var $author$project$Enrich$ReturnedBuried = function (a) {
	return {$: 0, a: a};
};
var $author$project$Enrich$ReturnedPokemon = F2(
	function (a, b) {
		return {$: 1, a: a, b: b};
	});
var $author$project$Enrich$ReturnedUnknown = function (a) {
	return {$: 3, a: a};
};
var $author$project$Enrich$classifyReturned = F3(
	function (ctx, player, cards) {
		var inPlay = function (card) {
			return A2(
				$author$project$Enrich$orElse,
				$elm$core$List$head(
					A3($author$project$Instances$benchOf, ctx.r, player, card.bt)),
				A3($author$project$Instances$activeOf, ctx.r, player, card.bt));
		};
		var holder = function (card) {
			return $elm$core$List$head(
				A2(
					$elm$core$List$filter,
					function (iid) {
						return A2(ctx.bL, iid, card.bx) > 0;
					},
					A2($author$project$Enrich$instancesOf, ctx.r, player)));
		};
		var one = function (card) {
			if (ctx.cu(card.bt)) {
				return $author$project$Enrich$ReturnedBuried(card);
			} else {
				var _v0 = inPlay(card);
				if (!_v0.$) {
					var iid = _v0.a;
					return A2($author$project$Enrich$ReturnedPokemon, iid, card);
				} else {
					var _v1 = holder(card);
					if (!_v1.$) {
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
	if (!m.$) {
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
				var _v0 = d.bk;
				if (_v0.$ === 32) {
					var player = _v0.a.f;
					var card = _v0.a.j;
					return A2(
						$elm$core$List$filterMap,
						function (r) {
							switch (r.$) {
								case 1:
									var iid = r.a;
									return $elm$core$Maybe$Just(
										A2($author$project$Action$LeftPlay, player, iid));
								case 2:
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
			group.eX) : _List_Nil;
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
							return (A2(ctx.bL, iid, card.bx) - A2(
								$elm$core$Maybe$withDefault,
								0,
								A2(
									$elm$core$Dict$get,
									_Utils_Tuple2(iid, card.bx),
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
								A2($author$project$Enrich$instancesOf, ctx.r, player)))));
				if (!holder.$) {
					var iid = holder.a;
					return _Utils_Tuple2(
						A3(
							$elm$core$Dict$insert,
							_Utils_Tuple2(iid, card.bx),
							A2(
								$elm$core$Maybe$withDefault,
								0,
								A2(
									$elm$core$Dict$get,
									_Utils_Tuple2(iid, card.bx),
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
				return A2(ctx.dH, player, c.bt);
			},
			cards)))) ? result : _List_Nil;
	});
var $author$project$Enrich$attackerInstance = function (group) {
	var _v0 = group.bk;
	if (_v0.$ === 20) {
		var attacker = _v0.a.dk;
		return attacker.aR;
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Enrich$isDiscardShuffleGroup = $author$project$Enrich$has($author$project$CardKnowledge$ShufflesFromDiscard);
var $author$project$Enrich$pokemonAbilityPlayedCardId = function (group) {
	var _v0 = group.bk;
	switch (_v0.$) {
		case 8:
			var card = _v0.a.j;
			return $elm$core$Maybe$Just(card.bt);
		case 20:
			var attacker = _v0.a.dk;
			return $elm$core$Maybe$Just(attacker.j.bt);
		default:
			return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Enrich$isPokemonAbilityGroup = function (group) {
	var _v0 = $author$project$Enrich$pokemonAbilityPlayedCardId(group);
	if (_v0.$ === 1) {
		return false;
	} else {
		var cardId = _v0.a;
		var orderIsAbility = function () {
			var _v3 = group.bk;
			if (_v3.$ === 8) {
				var indexed = A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, group.eX);
				var firstIndexWhere = function (pred) {
					return $elm$core$List$head(
						A2(
							$elm$core$List$filterMap,
							function (_v7) {
								var i = _v7.a;
								var d = _v7.b;
								return pred(d.bk) ? $elm$core$Maybe$Just(i) : $elm$core$Maybe$Nothing;
							},
							indexed));
				};
				var firstShuffleIndex = firstIndexWhere(
					function (a) {
						if (a.$ === 36) {
							return true;
						} else {
							return false;
						}
					});
				var firstDrewIndex = firstIndexWhere(
					function (a) {
						if (a.$ === 10) {
							return true;
						} else {
							return false;
						}
					});
				var _v4 = _Utils_Tuple2(firstDrewIndex, firstShuffleIndex);
				if ((!_v4.a.$) && (!_v4.b.$)) {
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
				var _v1 = d.bk;
				if (_v1.$ === 36) {
					var info = _v1.a;
					return A2(
						$elm$core$Maybe$withDefault,
						false,
						A2(
							$elm$core$Maybe$map,
							function (c) {
								return _Utils_eq(c.bt, cardId);
							},
							info.j)) || (_Utils_eq(info.j, $elm$core$Maybe$Nothing) && A2(
						$elm$core$List$any,
						function (b) {
							var _v2 = b.bk;
							if (_v2.$ === 53) {
								var cards = _v2.a;
								return A2(
									$elm$core$List$any,
									function (c) {
										return _Utils_eq(c.bt, cardId);
									},
									cards);
							} else {
								return false;
							}
						},
						d.dp));
				} else {
					return false;
				}
			},
			group.eX);
		return hasMatchingShuffleBack && orderIsAbility;
	}
};
var $author$project$Enrich$shuffleDetachments = F2(
	function (ctx, group) {
		return ($author$project$Enrich$isPokemonAbilityGroup(group) || $author$project$Enrich$isDiscardShuffleGroup(group)) ? _List_Nil : A2(
			$elm$core$List$concatMap,
			function (d) {
				var _v0 = d.bk;
				if (_v0.$ === 36) {
					var player = _v0.a.f;
					var card = _v0.a.j;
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
			group.eX);
	});
var $author$project$Enrich$effectsForGroup = F2(
	function (ctx, group) {
		return _Utils_ap(
			A2(
				$elm$core$List$concatMap,
				$author$project$Enrich$effectsOf,
				A2(
					$elm$core$List$cons,
					group.bk,
					A2(
						$elm$core$List$map,
						function ($) {
							return $.bk;
						},
						group.eX))),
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
var $author$project$CardKnowledge$DiscardsFromHand = {$: 5};
var $author$project$Action$ZUnknown = 8;
var $author$project$Enrich$instanceZone = F3(
	function (ctx, player, iid) {
		return _Utils_eq(
			$elm$core$Maybe$Just(iid),
			A2(
				$elm$core$Maybe$map,
				function ($) {
					return $.aR;
				},
				A2($author$project$Instances$activeSlot, ctx.r, player))) ? 4 : 5;
	});
var $author$project$Enrich$attachSourceZone = F3(
	function (ctx, flags, player) {
		return A2(
			$elm$core$Maybe$withDefault,
			8,
			A2(
				$elm$core$Maybe$map,
				A2($author$project$Enrich$instanceZone, ctx, player),
				A2($elm$core$Dict$get, flags.dU, flags.dj)));
	});
var $author$project$Enrich$mkMove = F6(
	function (player, cards, count, from, to, inferred) {
		return {gC: cards, E: count, cr: from, g_: inferred, f: player, cE: $elm$core$Maybe$Nothing, cG: to};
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
					5,
					1,
					true);
				return A2(
					$elm$core$List$cons,
					_Utils_update(
						pokemon,
						{
							cE: $elm$core$Maybe$Just(
								{
									j: card,
									gH: A3($author$project$Enrich$copiesInPlay, ctx, owner, card.bt),
									aR: iid,
									fr: '',
									dU: 0,
									f: owner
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
									5,
									1,
									true);
							},
							ctx._(iid)),
						A2(
							$elm$core$List$map,
							function (c) {
								return A6(
									$author$project$Enrich$mkMove,
									owner,
									_List_fromArray(
										[c]),
									1,
									6,
									1,
									true);
							},
							A2($author$project$Instances$preEvolutions, ctx.r, iid))));
			},
			A3($author$project$Enrich$benchShuffleTargets, ctx, owner, listed));
	});
var $author$project$Enrich$refZone = F2(
	function (ctx, ref) {
		var activeInstance = A3($author$project$Instances$activeOf, ctx.r, ref.f, ref.j.bt);
		var _v0 = _Utils_Tuple2(ref.aR, activeInstance);
		if (!_v0.a.$) {
			if (!_v0.b.$) {
				var i = _v0.a.a;
				var a = _v0.b.a;
				return _Utils_eq(i, a) ? 4 : 5;
			} else {
				var _v1 = _v0.b;
				return 5;
			}
		} else {
			if (!_v0.b.$) {
				var _v2 = _v0.a;
				return 4;
			} else {
				var _v3 = _v0.a;
				var _v4 = _v0.b;
				return 5;
			}
		}
	});
var $author$project$Enrich$boardOrBuried = F3(
	function (ctx, pokemon, card) {
		return ctx.cu(card.bt) ? 6 : A2($author$project$Enrich$refZone, ctx, pokemon);
	});
var $author$project$Enrich$drawnFrom = function (flags) {
	return flags.ea ? 2 : 1;
};
var $author$project$Enrich$leavePlay = F4(
	function (ctx, player, card, to) {
		var user = A2(
			$author$project$Enrich$orElse,
			$elm$core$List$head(
				A3($author$project$Instances$benchOf, ctx.r, player, card.bt)),
			A3($author$project$Instances$activeOf, ctx.r, player, card.bt));
		var move = A6(
			$author$project$Enrich$mkMove,
			player,
			_List_fromArray(
				[card]),
			1,
			A2(
				$elm$core$Maybe$withDefault,
				5,
				A2(
					$elm$core$Maybe$map,
					A2($author$project$Enrich$instanceZone, ctx, player),
					user)),
			to,
			true);
		return _Utils_update(
			move,
			{
				cE: A2(
					$elm$core$Maybe$map,
					function (i) {
						return {
							j: card,
							gH: A3($author$project$Enrich$copiesInPlay, ctx, player, card.bt),
							aR: i,
							fr: '',
							dU: 0,
							f: player
						};
					},
					user)
			});
	});
var $author$project$Enrich$movedToHandMoves = F5(
	function (ctx, player, card, count, bullets) {
		if (!card.$) {
			var c = card.a;
			return A2(ctx.eZ, player, c.bt) ? _List_fromArray(
				[
					A6(
					$author$project$Enrich$mkMove,
					player,
					_List_fromArray(
						[c]),
					1,
					2,
					0,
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
						{j: c, aR: $elm$core$Maybe$Nothing, f: player}),
					0,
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
					2,
					0,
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
	switch (position) {
		case 0:
			return 4;
		case 1:
			return 5;
		default:
			return 7;
	}
};
var $author$project$Enrich$returnedMoves = F3(
	function (ctx, player, cards) {
		return A2(
			$elm$core$List$map,
			function (r) {
				switch (r.$) {
					case 0:
						var c = r.a;
						return A6(
							$author$project$Enrich$mkMove,
							player,
							_List_fromArray(
								[c]),
							1,
							6,
							0,
							true);
					case 1:
						var iid = r.a;
						var c = r.b;
						return A6(
							$author$project$Enrich$mkMove,
							player,
							_List_fromArray(
								[c]),
							1,
							A3($author$project$Enrich$instanceZone, ctx, player, iid),
							0,
							true);
					case 2:
						var iid = r.a;
						var c = r.b;
						return A6(
							$author$project$Enrich$mkMove,
							player,
							_List_fromArray(
								[c]),
							1,
							A3($author$project$Enrich$instanceZone, ctx, player, iid),
							0,
							true);
					default:
						var c = r.a;
						return A6(
							$author$project$Enrich$mkMove,
							player,
							_List_fromArray(
								[c]),
							1,
							8,
							0,
							true);
				}
			},
			A3($author$project$Enrich$classifyReturned, ctx, player, cards));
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
			case 3:
				var player = action.a.f;
				var count = action.a.E;
				return _List_fromArray(
					[
						A6($author$project$Enrich$mkMove, player, bullets, count, 1, 0, false)
					]);
			case 4:
				var player = action.a.f;
				return _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_Nil,
						ctx.fe(player),
						0,
						8,
						false),
						A6($author$project$Enrich$mkMove, player, _List_Nil, 7, 8, 0, false)
					]);
			case 9:
				var player = action.a.f;
				var card = action.a.j;
				return _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						$author$project$Enrich$maybeToList(card),
						1,
						1,
						0,
						false)
					]);
			case 10:
				var player = action.a.f;
				var count = action.a.E;
				return _List_fromArray(
					[
						A6($author$project$Enrich$mkMove, player, bullets, count, 1, 0, false)
					]);
			case 11:
				var player = action.a.f;
				var card = action.a.j;
				var andPlayed = action.a.gs;
				if (andPlayed.$ === 1) {
					return _List_fromArray(
						[
							A6(
							$author$project$Enrich$mkMove,
							player,
							_List_fromArray(
								[card]),
							1,
							1,
							0,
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
							$author$project$Enrich$drawnFrom(flags),
							$author$project$Enrich$positionZone(position),
							false)
						]);
				}
			case 12:
				var player = action.a.f;
				var count = action.a.E;
				var position = action.a.bz;
				return _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_Utils_eq(
							$elm$core$List$length(bullets),
							count) ? bullets : _List_Nil,
						count,
						$author$project$Enrich$drawnFrom(flags),
						$author$project$Enrich$positionZone(position),
						false)
					]);
			case 31:
				var card = action.a.j;
				var player = action.a.f;
				return (flags.dD && (!isTop)) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						$author$project$Enrich$maybeToList(card),
						1,
						3,
						0,
						false)
					]) : _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						$author$project$Enrich$maybeToList(card),
						1,
						8,
						0,
						true)
					]);
			case 32:
				var player = action.a.f;
				var card = action.a.j;
				var count = action.a.E;
				return ((!isTop) && flags.dn) ? A3(
					$author$project$Enrich$returnedMoves,
					ctx,
					player,
					_Utils_ap(
						$author$project$Enrich$maybeToList(card),
						bullets)) : A5($author$project$Enrich$movedToHandMoves, ctx, player, card, count, bullets);
			case 6:
				var player = action.a.f;
				var card = action.a.j;
				var position = action.a.bz;
				return A2(
					$elm$core$List$cons,
					A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						0,
						$author$project$Enrich$positionZone(position),
						false),
					(ctx.dN && (!position)) ? _List_fromArray(
						[
							A6($author$project$Enrich$mkMove, player, _List_Nil, 6, 1, 3, false)
						]) : _List_Nil);
			case 7:
				var player = action.a.f;
				var card = action.a.j;
				return (isTop || $author$project$CardKnowledge$isPairedStadium(card.bx)) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						0,
						7,
						false)
					]) : _List_Nil;
			case 8:
				var player = action.a.f;
				var card = action.a.j;
				return (isTop && (_Utils_eq(card.bt, card.bx) && _Utils_eq(
					ctx.c9,
					$elm$core$Maybe$Just(card.bx)))) ? _List_Nil : ((isTop && _Utils_eq(
					flags.bn,
					$elm$core$Maybe$Just(card.bt))) ? _List_Nil : ((isTop && flags.eb) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card, card]),
						2,
						0,
						2,
						false)
					]) : _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						0,
						2,
						false)
					])));
			case 13:
				var player = action.a.f;
				var item = action.a.g0;
				var position = action.a.bz;
				var target = action.a.cE;
				return ((!isTop) && flags.dm) ? _List_fromArray(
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
					]) : (((!isTop) && flags.dx) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[item]),
						1,
						2,
						$author$project$Enrich$positionZone(position),
						true)
					]) : (((!isTop) && A2($elm$core$List$member, player, flags.cO)) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[item]),
						1,
						1,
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
						0,
						$author$project$Enrich$positionZone(position),
						false)
					])));
			case 14:
				var player = action.a.f;
				var from = action.a.cr;
				var to = action.a.cG;
				var position = action.a.bz;
				return _List_fromArray(
					[
						((!isTop) && A2($elm$core$List$member, player, flags.cO)) ? A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[to]),
						1,
						1,
						$author$project$Enrich$positionZone(position),
						true) : A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[to]),
						1,
						0,
						$author$project$Enrich$positionZone(position),
						false),
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[from]),
						1,
						$author$project$Enrich$positionZone(position),
						6,
						false)
					]);
			case 15:
				var owner = action.a.fF;
				var to = action.a.cG;
				return _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						owner,
						_List_fromArray(
							[to]),
						1,
						6,
						8,
						false)
					]);
			case 18:
				var player = action.a.f;
				var from = action.a.cr;
				var to = action.a.cG;
				var position = action.a.bz;
				var toDeck = action.a.gf;
				var pile = toDeck ? 1 : 2;
				return _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[to]),
						1,
						pile,
						$author$project$Enrich$positionZone(position),
						false),
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[from]),
						1,
						$author$project$Enrich$positionZone(position),
						pile,
						false)
					]);
			case 39:
				var player = action.a.f;
				var count = action.a.E;
				return _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						A2($elm$core$Maybe$withDefault, player, flags.b3),
						bullets,
						count,
						flags.bo ? 1 : 0,
						2,
						flags.bo)
					]);
			case 40:
				var player = action.a.f;
				var card = action.a.j;
				return (_Utils_eq(
					flags.bn,
					$elm$core$Maybe$Just(card.bt)) && (!isTop)) ? _List_fromArray(
					[
						A4($author$project$Enrich$leavePlay, ctx, player, card, 2)
					]) : (isTop ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						0,
						2,
						false)
					]) : (flags.bT ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						0,
						2,
						false)
					]) : (flags.bo ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						1,
						2,
						false)
					]) : ((flags.dO || _Utils_eq(
					ctx.c9,
					$elm$core$Maybe$Just(card.bx))) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						7,
						2,
						false)
					]) : (_Utils_eq(
					ctx.eU(player),
					$elm$core$Maybe$Just(card.bt)) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						1,
						2,
						false)
					]) : (A2(ctx.dH, player, card.bt) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						0,
						2,
						false)
					]) : (ctx.fc(player) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						0,
						2,
						false)
					]) : _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						1,
						2,
						true)
					]))))))));
			case 36:
				var player = action.a.f;
				var card = action.a.j;
				var count = action.a.E;
				var n = function () {
					if (!card.$) {
						return 1;
					} else {
						return A2($elm$core$Maybe$withDefault, 1, count);
					}
				}();
				var cards = function () {
					if (!card.$) {
						var c = card.a;
						return _List_fromArray(
							[c]);
					} else {
						return bullets;
					}
				}();
				if (flags.dl && (!isTop)) {
					return A3($author$project$Enrich$benchShuffleMoves, ctx, player, cards);
				} else {
					if (flags.df) {
						var _v2 = flags.dg;
						if (!_v2.$) {
							var abilityId = _v2.a;
							var _v3 = A2(
								$author$project$Enrich$splitFirst,
								function (c) {
									return _Utils_eq(c.bt, abilityId);
								},
								cards);
							var self = _v3.a;
							var rest = _v3.b;
							var remaining = n - $elm$core$List$length(
								$author$project$Enrich$maybeToList(self));
							var _v4 = A2(
								$elm$core$List$partition,
								function (c) {
									return ctx.cu(c.bt);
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
											return A4($author$project$Enrich$leavePlay, ctx, player, c, 1);
										},
										self),
										$elm$core$List$isEmpty(buried) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
										A6(
											$author$project$Enrich$mkMove,
											player,
											buried,
											$elm$core$List$length(buried),
											6,
											1,
											true)),
										((remaining - $elm$core$List$length(buried)) > 0) ? $elm$core$Maybe$Just(
										A6(
											$author$project$Enrich$mkMove,
											player,
											other,
											remaining - $elm$core$List$length(buried),
											5,
											1,
											true)) : $elm$core$Maybe$Nothing
									]));
						} else {
							return _List_fromArray(
								[
									A6($author$project$Enrich$mkMove, player, cards, n, 8, 1, true)
								]);
						}
					} else {
						if (flags.dy) {
							return _List_fromArray(
								[
									A6($author$project$Enrich$mkMove, player, cards, n, 2, 1, true)
								]);
						} else {
							if (_Utils_eq(card, $elm$core$Maybe$Nothing) && (!$elm$core$List$isEmpty(
								A4($author$project$Enrich$attachedShuffle, ctx, flags.dk, player, cards)))) {
								var zone = A2(
									$elm$core$Maybe$withDefault,
									4,
									A2(
										$elm$core$Maybe$map,
										function (_v5) {
											var iid = _v5.a;
											return A3($author$project$Enrich$instanceZone, ctx, player, iid);
										},
										$elm$core$List$head(
											A4($author$project$Enrich$attachedShuffle, ctx, flags.dk, player, cards))));
								return _List_fromArray(
									[
										A6($author$project$Enrich$mkMove, player, cards, n, zone, 1, true)
									]);
							} else {
								return _List_fromArray(
									[
										A6($author$project$Enrich$mkMove, player, cards, n, 0, 1, false)
									]);
							}
						}
					}
				}
			case 34:
				var player = action.a.f;
				var card = action.a.j;
				return (flags.du && (!isTop)) ? _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						2,
						1,
						true)
					]) : _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						player,
						_List_fromArray(
							[card]),
						1,
						0,
						1,
						false)
					]);
			case 35:
				var player = action.a.f;
				var card = action.a.j;
				var count = action.a.E;
				if (!card.$) {
					var c = card.a;
					return _List_fromArray(
						[
							A6(
							$author$project$Enrich$mkMove,
							player,
							_List_fromArray(
								[c]),
							1,
							0,
							1,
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
							0,
							1,
							false)
						]);
				}
			case 33:
				var owner = action.a.fF;
				var count = action.a.E;
				return isTop ? _List_fromArray(
					[
						A6($author$project$Enrich$mkMove, owner, _List_Nil, count, 8, 2, true)
					]) : _List_fromArray(
					[
						A6($author$project$Enrich$mkMove, owner, bullets, count, 0, 2, false)
					]);
			case 29:
				var card = action.a.j;
				var pokemon = action.a.an;
				return _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						pokemon.f,
						_List_fromArray(
							[card]),
						1,
						A3($author$project$Enrich$boardOrBuried, ctx, pokemon, card),
						2,
						false)
					]);
			case 30:
				var pokemon = action.a.an;
				var count = action.a.E;
				var _v9 = A2(
					$elm$core$List$partition,
					function (c) {
						return ctx.cu(c.bt);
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
								pokemon.f,
								buried,
								$elm$core$List$length(buried),
								6,
								2,
								false)),
							(((count - $elm$core$List$length(buried)) > 0) || $elm$core$List$isEmpty(bullets)) ? $elm$core$Maybe$Just(
							A6(
								$author$project$Enrich$mkMove,
								pokemon.f,
								other,
								count - $elm$core$List$length(buried),
								A2($author$project$Enrich$refZone, ctx, pokemon),
								2,
								false)) : $elm$core$Maybe$Nothing
						]));
			case 21:
				var pokemon = action.a.an;
				return _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						pokemon.f,
						_List_fromArray(
							[pokemon.j]),
						1,
						A2($author$project$Enrich$refZone, ctx, pokemon),
						2,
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
					j: ref.j,
					gH: A3($author$project$Enrich$copiesInPlay, ctx, ref.f, ref.j.bt),
					aR: i,
					fr: '',
					dU: 0,
					f: ref.f
				};
			},
			ref.aR);
	});
var $author$project$Enrich$moveTargetOf = F2(
	function (ctx, action) {
		switch (action.$) {
			case 13:
				var a = action.a;
				return A2($author$project$Enrich$pokemonTarget, ctx, a.cE);
			case 14:
				var player = action.a.f;
				var from = action.a.cr;
				var to = action.a.cG;
				var instance = action.a.aR;
				return A2(
					$elm$core$Maybe$map,
					function (i) {
						return {
							j: to,
							gH: A3($author$project$Enrich$copiesInPlay, ctx, player, from.bt),
							aR: i,
							fr: '',
							dU: 0,
							f: player
						};
					},
					instance);
			case 29:
				var pokemon = action.a.an;
				return A2($author$project$Enrich$pokemonTarget, ctx, pokemon);
			case 30:
				var pokemon = action.a.an;
				return A2($author$project$Enrich$pokemonTarget, ctx, pokemon);
			case 21:
				var pokemon = action.a.an;
				return A2($author$project$Enrich$pokemonTarget, ctx, pokemon);
			case 6:
				var player = action.a.f;
				var card = action.a.j;
				return $elm$core$Maybe$Just(
					{
						j: card,
						gH: A3($author$project$Enrich$copiesInPlay, ctx, player, card.bt) + 1,
						aR: ctx.r.fz,
						fr: '',
						dU: 0,
						f: player
					});
			case 11:
				var player = action.a.f;
				var card = action.a.j;
				var andPlayed = action.a.gs;
				return A2(
					$elm$core$Maybe$map,
					function (_v1) {
						return {
							j: card,
							gH: A3($author$project$Enrich$copiesInPlay, ctx, player, card.bt) + 1,
							aR: ctx.r.fz,
							fr: '',
							dU: 0,
							f: player
						};
					},
					andPlayed);
			default:
				return $elm$core$Maybe$Nothing;
		}
	});
var $author$project$Enrich$nameToHandCards = F2(
	function (ctx, move) {
		return (!(!move.cr)) ? move : _Utils_update(
			move,
			{
				gC: A2(
					$elm$core$List$map,
					function (c) {
						return _Utils_eq(c.bt, c.bx) ? A2(
							$elm$core$Maybe$withDefault,
							c,
							A2(
								$elm$core$Maybe$map,
								function (i) {
									return _Utils_update(
										c,
										{bt: i});
								},
								A2(ctx.fd, move.f, c.bx))) : c;
					},
					move.gC)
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
							cE: A2(
								$author$project$Enrich$orElse,
								A2($author$project$Enrich$moveTargetOf, ctx, action),
								m.cE)
						});
				},
				A5($author$project$Enrich$actionMovesBase, ctx, flags, isTop, bullets, action)));
	});
var $author$project$Enrich$bulletCardsOf = function (bullets) {
	return A2(
		$elm$core$List$concatMap,
		function (b) {
			var _v0 = b.bk;
			if (_v0.$ === 53) {
				var cards = _v0.a;
				return cards;
			} else {
				return _List_Nil;
			}
		},
		bullets);
};
var $author$project$Enrich$detailCards = function (detail) {
	var _v0 = $author$project$Enrich$bulletCardsOf(detail.dp);
	if (!_v0.b) {
		return $author$project$Enrich$listedCards(detail);
	} else {
		var cards = _v0;
		return cards;
	}
};
var $author$project$Enrich$allBulletCards = function (group) {
	return A2($elm$core$List$concatMap, $author$project$Enrich$detailCards, group.eX);
};
var $author$project$Enrich$isDiscardLine = function (detail) {
	var _v0 = detail.bk;
	switch (_v0.$) {
		case 40:
			return true;
		case 39:
			return true;
		default:
			return false;
	}
};
var $author$project$Enrich$comboLineFlags = F4(
	function (parts, details, i, flags) {
		var thisIsDiscard = A2(
			$elm$core$Maybe$withDefault,
			false,
			A2(
				$elm$core$Maybe$map,
				$author$project$Enrich$isDiscardLine,
				$elm$core$List$head(
					A2($elm$core$List$drop, i, details))));
		var nth = $elm$core$List$length(
			A2(
				$elm$core$List$filter,
				$author$project$Enrich$isDiscardLine,
				A2($elm$core$List$take, i, details)));
		var discarding = A2(
			$elm$core$List$filter,
			function (r) {
				return A2(
					$elm$core$List$member,
					r,
					_List_fromArray(
						[$author$project$CardKnowledge$DiscardsFromHand, $author$project$CardKnowledge$DiscardsFromOpponentHand, $author$project$CardKnowledge$DiscardsFromDeck, $author$project$CardKnowledge$DiscardsFromBoard]));
			},
			parts);
		var rule = function () {
			var _v4 = A2($elm$core$List$drop, nth, discarding);
			if (_v4.b) {
				var r = _v4.a;
				return $elm$core$Maybe$Just(r);
			} else {
				return $elm$core$List$head(
					$elm$core$List$reverse(discarding));
			}
		}();
		var cleared = _Utils_update(
			flags,
			{bn: $elm$core$Maybe$Nothing, bo: false, bT: false, b3: $elm$core$Maybe$Nothing});
		if ($elm$core$List$isEmpty(discarding) || (!thisIsDiscard)) {
			return flags;
		} else {
			_v0$3:
			while (true) {
				if (!rule.$) {
					switch (rule.a.$) {
						case 4:
							var _v1 = rule.a;
							return _Utils_update(
								cleared,
								{bo: true});
						case 8:
							var _v2 = rule.a;
							return _Utils_update(
								cleared,
								{bn: flags.bn});
						case 7:
							var _v3 = rule.a;
							return _Utils_update(
								cleared,
								{bT: true, b3: flags.b3});
						default:
							break _v0$3;
					}
				} else {
					break _v0$3;
				}
			}
			return _Utils_update(
				cleared,
				{bT: true});
		}
	});
var $author$project$CardKnowledge$comboPartsOf = function (group) {
	return A2(
		$elm$core$List$concatMap,
		function (entry) {
			var _v0 = entry.c;
			if (_v0.$ === 12) {
				var parts = _v0.a;
				return A2($elm$core$List$concatMap, $author$project$CardKnowledge$expand, parts);
			} else {
				return _List_Nil;
			}
		},
		A2(
			$elm$core$List$filter,
			function (entry) {
				return A2($author$project$CardKnowledge$matches, entry.a, group.bk);
			},
			$author$project$CardKnowledge$entries));
};
var $author$project$Enrich$isDeckDiscardGroup = $author$project$Enrich$has($author$project$CardKnowledge$DiscardsFromDeck);
var $author$project$Enrich$isDiscardAttachGroup = $author$project$Enrich$has($author$project$CardKnowledge$AttachesFromDiscard);
var $author$project$Enrich$isOpponentHandDiscardGroup = $author$project$Enrich$has($author$project$CardKnowledge$DiscardsFromOpponentHand);
var $author$project$Enrich$otherPlayerName = F2(
	function (ctx, player) {
		return _Utils_eq(player, ctx.y.fS) ? ctx.y.eG : ctx.y.fS;
	});
var $author$project$Enrich$topPlayer = function (group) {
	var _v0 = group.bk;
	switch (_v0.$) {
		case 8:
			var player = _v0.a.f;
			return $elm$core$Maybe$Just(player);
		case 20:
			var attacker = _v0.a.dk;
			return $elm$core$Maybe$Just(attacker.f);
		default:
			return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Enrich$removeFirstWhere = F2(
	function (pred, list) {
		if (!list.b) {
			return _List_Nil;
		} else {
			var x = list.a;
			var xs = list.b;
			return pred(x) ? xs : A2(
				$elm$core$List$cons,
				x,
				A2($author$project$Enrich$removeFirstWhere, pred, xs));
		}
	});
var $author$project$Enrich$keptAfterKnockOut = F2(
	function (ctx, group) {
		var _v0 = _Utils_Tuple2(group.bk, ctx.fy);
		if ((_v0.a.$ === 21) && (!_v0.b.$)) {
			var pokemon = _v0.a.a.an;
			var next = _v0.b.a;
			var _v1 = pokemon.aR;
			if (!_v1.$) {
				var iid = _v1.a;
				var takeListed = F2(
					function (listed, attached) {
						takeListed:
						while (true) {
							if (!listed.b) {
								return attached;
							} else {
								var c = listed.a;
								var rest = listed.b;
								var $temp$listed = rest,
									$temp$attached = A2(
									$author$project$Enrich$removeFirstWhere,
									function (a) {
										return _Utils_eq(a.bt, c.bt);
									},
									attached);
								listed = $temp$listed;
								attached = $temp$attached;
								continue takeListed;
							}
						}
					});
				var unlisted = A2(
					takeListed,
					$author$project$Enrich$listedInGroup(group),
					ctx._(iid));
				var movedToHandNext = A2(
					$elm$core$List$concatMap,
					function (d) {
						var _v6 = d.bk;
						if (_v6.$ === 32) {
							var player = _v6.a.f;
							var card = _v6.a.j;
							return _Utils_eq(player, pokemon.f) ? _Utils_ap(
								$author$project$Enrich$maybeToList(card),
								$author$project$Enrich$listedCards(d)) : _List_Nil;
						} else {
							return _List_Nil;
						}
					},
					next.eX);
				return A3(
					$elm$core$List$foldl,
					F2(
						function (c, _v3) {
							var pool = _v3.a;
							var acc = _v3.b;
							var _v4 = A2(
								$author$project$Enrich$splitFirst,
								function (p) {
									return _Utils_eq(p.bt, c.bt);
								},
								pool);
							if (!_v4.a.$) {
								var rest = _v4.b;
								return _Utils_Tuple2(
									rest,
									_Utils_ap(
										acc,
										_List_fromArray(
											[c])));
							} else {
								var _v5 = _v4.a;
								return _Utils_Tuple2(pool, acc);
							}
						}),
					_Utils_Tuple2(movedToHandNext, _List_Nil),
					unlisted).b;
			} else {
				return _List_Nil;
			}
		} else {
			return _List_Nil;
		}
	});
var $author$project$Enrich$unlistedKnockOutCards = F2(
	function (ctx, group) {
		var _v0 = group.bk;
		if (_v0.$ === 21) {
			var pokemon = _v0.a.an;
			var _v1 = A2($author$project$Enrich$keptAfterKnockOut, ctx, group);
			if (!_v1.b) {
				return _List_Nil;
			} else {
				var kept = _v1;
				return _List_fromArray(
					[
						A6(
						$author$project$Enrich$mkMove,
						pokemon.f,
						kept,
						$elm$core$List$length(kept),
						A2($author$project$Enrich$refZone, ctx, pokemon),
						2,
						true)
					]);
			}
		} else {
			return _List_Nil;
		}
	});
var $author$project$Enrich$movesForGroup = F2(
	function (ctx, group) {
		var deckShufflePlayers = A2(
			$elm$core$List$filterMap,
			function (d) {
				var _v4 = d.bk;
				switch (_v4.$) {
					case 37:
						var player = _v4.a.f;
						return $elm$core$Maybe$Just(player);
					case 38:
						var player = _v4.a.f;
						return $elm$core$Maybe$Just(player);
					default:
						return $elm$core$Maybe$Nothing;
				}
			},
			group.eX);
		var comboParts = $author$project$CardKnowledge$comboPartsOf(group);
		var ability = $author$project$Enrich$isPokemonAbilityGroup(group) && (!$author$project$Enrich$isDiscardShuffleGroup(group));
		var flags = {
			df: ability,
			dg: ability ? $author$project$Enrich$pokemonAbilityPlayedCardId(group) : $elm$core$Maybe$Nothing,
			ew: $author$project$Enrich$isActiveAttachGroup(group),
			dj: A2($author$project$Enrich$attachSourcesOf, ctx, group),
			dk: $author$project$Enrich$attackerInstance(group),
			dl: A2($author$project$Enrich$has, $author$project$CardKnowledge$ShufflesOpponentBench, group),
			dm: $author$project$Enrich$isBoardAttachGroup(group),
			bn: A2($author$project$Enrich$has, $author$project$CardKnowledge$DiscardsFromBoard, group) ? $author$project$Enrich$pokemonAbilityPlayedCardId(group) : $elm$core$Maybe$Nothing,
			dn: $author$project$Enrich$isBoardReturnGroup(group),
			bo: $author$project$Enrich$isDeckDiscardGroup(group),
			du: A2($author$project$Enrich$has, $author$project$CardKnowledge$PutsOnDeckFromDiscard, group),
			cO: deckShufflePlayers,
			dx: $author$project$Enrich$isDiscardAttachGroup(group),
			dy: $author$project$Enrich$isDiscardShuffleGroup(group),
			dD: function () {
				var _v2 = group.bk;
				if (_v2.$ === 41) {
					return true;
				} else {
					return false;
				}
			}(),
			bT: A2($author$project$Enrich$has, $author$project$CardKnowledge$DiscardsFromHand, group),
			dO: function () {
				var _v3 = group.bk;
				if (_v3.$ === 7) {
					return true;
				} else {
					return false;
				}
			}(),
			dU: 0,
			b3: $author$project$Enrich$isOpponentHandDiscardGroup(group) ? A2(
				$elm$core$Maybe$map,
				$author$project$Enrich$otherPlayerName(ctx),
				$author$project$Enrich$topPlayer(group)) : $elm$core$Maybe$Nothing,
			ea: A2($author$project$Enrich$has, $author$project$CardKnowledge$PlaysFromDiscard, group),
			eb: A2($author$project$Enrich$has, $author$project$CardKnowledge$PlaysTwoCopies, group)
		};
		var detailMoves = F2(
			function (i, detail) {
				return A5(
					$author$project$Enrich$actionMoves,
					ctx,
					A4(
						$author$project$Enrich$comboLineFlags,
						comboParts,
						group.eX,
						i,
						_Utils_update(
							flags,
							{dU: i + 1})),
					false,
					$author$project$Enrich$detailCards(detail),
					detail.bk);
			});
		var topMoves = function () {
			if (ability) {
				return _List_Nil;
			} else {
				var _v0 = group.bk;
				switch (_v0.$) {
					case 3:
						return A5(
							$author$project$Enrich$actionMoves,
							ctx,
							flags,
							true,
							$author$project$Enrich$allBulletCards(group),
							group.bk);
					case 41:
						var player = _v0.a.f;
						var count = _v0.a.E;
						var listed = $elm$core$List$length(
							A2(
								$elm$core$List$filter,
								function (d) {
									var _v1 = d.bk;
									if (_v1.$ === 31) {
										return true;
									} else {
										return false;
									}
								},
								group.eX));
						return (_Utils_cmp(count, listed) > 0) ? _List_fromArray(
							[
								A6($author$project$Enrich$mkMove, player, _List_Nil, count - listed, 3, 8, false)
							]) : _List_Nil;
					default:
						return A5($author$project$Enrich$actionMoves, ctx, flags, true, _List_Nil, group.bk);
				}
			}
		}();
		return _Utils_ap(
			topMoves,
			_Utils_ap(
				$elm$core$List$concat(
					A2($elm$core$List$indexedMap, detailMoves, group.eX)),
				A2($author$project$Enrich$unlistedKnockOutCards, ctx, group)));
	});
var $author$project$Enrich$isBothHandsShuffleGroup = function (group) {
	var shufflers = A2(
		$elm$core$List$map,
		function (d) {
			return A3($elm$core$String$replace, ' shuffled their hand.', '', d.bB);
		},
		A2(
			$elm$core$List$filter,
			function (d) {
				return A2($elm$core$String$endsWith, ' shuffled their hand.', d.bB);
			},
			group.eX));
	return $elm$core$List$length(
		A3(
			$elm$core$List$foldl,
			F2(
				function (p, acc) {
					return A2($elm$core$List$member, p, acc) ? acc : A2($elm$core$List$cons, p, acc);
				}),
			_List_Nil,
			shufflers)) >= 2;
};
var $author$project$Enrich$normalizeBothHandsShuffle = F2(
	function (ctx, group) {
		if (!$author$project$Enrich$isBothHandsShuffleGroup(group)) {
			return group;
		} else {
			var fix = function (detail) {
				var _v0 = detail.bk;
				switch (_v0.$) {
					case 10:
						return A2(
							$author$project$Enrich$reattribute,
							$elm$core$List$isEmpty(detail.dp) ? ctx.y.eG : ctx.y.fS,
							detail);
					case 9:
						var card = _v0.a.j;
						return A2(
							$author$project$Enrich$reattribute,
							(_Utils_eq(card, $elm$core$Maybe$Nothing) && $elm$core$List$isEmpty(detail.dp)) ? ctx.y.eG : ctx.y.fS,
							detail);
					default:
						return detail;
				}
			};
			return _Utils_update(
				group,
				{
					eX: A2($elm$core$List$map, fix, group.eX)
				});
		}
	});
var $author$project$Enrich$normalizeOpponentShuffle = F2(
	function (ctx, group) {
		var _v0 = _Utils_Tuple2(
			A2($author$project$Enrich$has, $author$project$CardKnowledge$ShufflesOpponentBench, group),
			group.bk);
		if (_v0.a && (_v0.b.$ === 20)) {
			var attacker = _v0.b.a.dk;
			var owner = _Utils_eq(attacker.f, ctx.y.fS) ? ctx.y.eG : ctx.y.fS;
			var fix = function (detail) {
				var _v1 = detail.bk;
				if (_v1.$ === 36) {
					var info = _v1.a;
					return _Utils_update(
						detail,
						{
							bk: $author$project$Action$ShuffledInto(
								_Utils_update(
									info,
									{f: owner})),
							bB: A3($elm$core$String$replace, info.f + ' ', owner + ' ', detail.bB)
						});
				} else {
					return detail;
				}
			};
			return _Utils_update(
				group,
				{
					eX: A2($elm$core$List$map, fix, group.eX)
				});
		} else {
			return group;
		}
	});
var $author$project$Enrich$normalizePairedStadiums = function (group) {
	var fix = function (action) {
		if (action.$ === 29) {
			var card = action.a.j;
			var pokemon = action.a.an;
			return ($author$project$CardKnowledge$isPairedStadium(card.bx) && _Utils_eq(card.bx, pokemon.j.bx)) ? $author$project$Action$DiscardedCard(
				{j: card, f: pokemon.f}) : action;
		} else {
			return action;
		}
	};
	return _Utils_update(
		group,
		{
			bk: fix(group.bk),
			eX: A2(
				$elm$core$List$map,
				function (d) {
					return _Utils_update(
						d,
						{
							bk: fix(d.bk)
						});
				},
				group.eX)
		});
};
var $author$project$Action$TransformedAway = function (a) {
	return {$: 19, a: a};
};
var $author$project$Enrich$pairSwaps = function (group) {
	var go = function (details) {
		if (details.b && details.b.b) {
			var first = details.a;
			var _v1 = details.b;
			var second = _v1.a;
			var rest = _v1.b;
			var _v2 = _Utils_Tuple2(first.bk, second.bk);
			_v2$2:
			while (true) {
				if (_v2.a.$ === 16) {
					switch (_v2.b.$) {
						case 17:
							var s = _v2.a.a;
							var old = _v2.b.a;
							return _Utils_eq(s.f, old.f) ? A6(swapped, s, old, true, first, second, rest) : A2(
								$elm$core$List$cons,
								first,
								go(
									A2($elm$core$List$cons, second, rest)));
						case 40:
							var s = _v2.a.a;
							var old = _v2.b.a;
							return _Utils_eq(s.f, old.f) ? A6(swapped, s, old, false, first, second, rest) : A2(
								$elm$core$List$cons,
								first,
								go(
									A2($elm$core$List$cons, second, rest)));
						default:
							break _v2$2;
					}
				} else {
					break _v2$2;
				}
			}
			return A2(
				$elm$core$List$cons,
				first,
				go(
					A2($elm$core$List$cons, second, rest)));
		} else {
			return details;
		}
	};
	var swapped = F6(
		function (s, old, toDeck, first, second, rest) {
			return A2(
				$elm$core$List$cons,
				_Utils_update(
					first,
					{
						bk: $author$project$Action$Transformed(
							{cr: old.j, aR: $elm$core$Maybe$Nothing, f: s.f, bz: s.bz, cG: s.j, gf: toDeck})
					}),
				A2(
					$elm$core$List$cons,
					_Utils_update(
						second,
						{
							bk: $author$project$Action$TransformedAway(
								{j: old.j, f: old.f})
						}),
					go(rest)));
		});
	return _Utils_update(
		group,
		{
			eX: go(group.eX)
		});
};
var $author$project$Enrich$actionTargets = F2(
	function (ctx, action) {
		var entry = F4(
			function (player, card, label, i) {
				return {
					j: card,
					gH: A3($author$project$Enrich$copiesInPlay, ctx, player, card.bt),
					aR: i,
					fr: label,
					dU: 0,
					f: player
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
									A4(entry, ref.f, ref.j, label, i)
								]);
						},
						ref.aR));
			});
		switch (action.$) {
			case 20:
				var info = action.a;
				var _v1 = info.cE;
				if (!_v1.$) {
					var t = _v1.a;
					return A2(
						at,
						'attack target (' + ($elm$core$String$fromInt(t.gJ) + ')'),
						t.gN);
				} else {
					return _List_Nil;
				}
			case 22:
				var pokemon = action.a.an;
				var amount = action.a.ez;
				return A2(
					at,
					'took ' + ($elm$core$String$fromInt(amount) + ' damage'),
					pokemon);
			case 42:
				var pokemon = action.a.an;
				var counters = action.a.gI;
				return A2(
					at,
					'poison, ' + ($elm$core$String$fromInt(counters) + ' counters'),
					pokemon);
			case 45:
				var pokemon = action.a.an;
				var amount = action.a.ez;
				return A2(
					at,
					'healed ' + $elm$core$String$fromInt(amount),
					pokemon);
			case 43:
				var pokemon = action.a.an;
				var count = action.a.E;
				return A2(
					at,
					'placed ' + ($elm$core$String$fromInt(count) + ' damage counters'),
					pokemon);
			case 44:
				var count = action.a.E;
				var from = action.a.cr;
				var to = action.a.cG;
				return _Utils_ap(
					A2(
						at,
						'counters moved from (' + ($elm$core$String$fromInt(count) + ')'),
						from),
					A2(
						at,
						'counters moved to (' + ($elm$core$String$fromInt(count) + ')'),
						to));
			case 23:
				var pokemon = action.a.an;
				var condition = action.a.eN;
				return A2(at, 'now ' + condition, pokemon);
			case 24:
				var pokemon = action.a.an;
				var condition = action.a.eN;
				return A2(at, 'no longer ' + condition, pokemon);
			case 25:
				var pokemon = action.a.an;
				return A2(at, 'moved to active', pokemon);
			case 26:
				var player = action.a.f;
				var card = action.a.j;
				var instance = action.a.aR;
				return A4(byInstance, player, card, 'retreated', instance);
			case 15:
				var owner = action.a.fF;
				var from = action.a.cr;
				var instance = action.a.aR;
				return A4(byInstance, owner, from, 'devolved', instance);
			case 27:
				var player = action.a.f;
				var from = action.a.cr;
				var to = action.a.cG;
				var fromInstance = action.a.gV;
				var toInstance = action.a.hA;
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
									{dU: line});
							},
							_Utils_ap(
								$author$project$Enrich$maybeToList(
									A2($author$project$Enrich$moveTargetOf, ctx, action)),
								A2($author$project$Enrich$actionTargets, ctx, action)));
					}),
				A2(
					$elm$core$List$cons,
					group.bk,
					A2(
						$elm$core$List$map,
						function ($) {
							return $.bk;
						},
						group.eX))));
	});
var $author$project$Enrich$problemsOf = F3(
	function (ctx, group, lineStates) {
		var problem = F2(
			function (line, message) {
				return {dU: line, g5: message};
			});
		var names = function (cards) {
			return $elm$core$List$isEmpty(cards) ? 'nothing' : A2(
				$elm$core$String$join,
				', ',
				A2(
					$elm$core$List$map,
					function (c) {
						return c.bx + (' (' + (c.bt + ')'));
					},
					cards));
		};
		var missing = F3(
			function (line, card, ref) {
				return _Utils_eq(ref.aR, $elm$core$Maybe$Nothing) ? _List_fromArray(
					[
						A2(problem, line, 'No ' + (card.bx + (' of ' + (ref.f + '\'s is in play to apply this to.'))))
					]) : _List_Nil;
			});
		var lines = A2(
			$elm$core$List$cons,
			_Utils_Tuple3(0, group.bk, _List_Nil),
			A2(
				$elm$core$List$indexedMap,
				F2(
					function (i, d) {
						return _Utils_Tuple3(
							i + 1,
							d.bk,
							$author$project$Enrich$listedCards(d));
					}),
				group.eX));
		var holdings = F2(
			function (state, iid) {
				return _Utils_Tuple2(
					ctx._(iid),
					A2($author$project$Instances$preEvolutions, state, iid));
			});
		var koMismatch = F3(
			function (line, state, pokemon) {
				var _v5 = pokemon.aR;
				if (!_v5.$) {
					var iid = _v5.a;
					var listed = $author$project$Enrich$listedInGroup(group);
					var kept = A2($author$project$Enrich$keptAfterKnockOut, ctx, group);
					var _v6 = A2(holdings, state, iid);
					var allAttached = _v6.a;
					var under = _v6.b;
					var attached = A3(
						$elm$core$List$foldl,
						F2(
							function (c, rest) {
								return A2(
									$author$project$Enrich$removeFirstWhere,
									function (a) {
										return _Utils_eq(a.bt, c.bt);
									},
									rest);
							}),
						allAttached,
						kept);
					return (A2(
						$elm$core$Dict$member,
						_Utils_Tuple2(line, 0),
						ctx.az) || (A2($author$project$Enrich$subsetOf, attached, listed) && A2(
						$author$project$Enrich$subsetOf,
						listed,
						_Utils_ap(attached, under)))) ? _List_Nil : _List_fromArray(
						[
							A2(
							problem,
							line,
							'The discards listed with this knock out don\'t match what we think this ' + (pokemon.j.bx + (' holds. Listed: ' + (names(listed) + ('. Attached: ' + (names(attached) + ('. Underneath: ' + (names(under) + '.'))))))))
						]);
				} else {
					return _List_Nil;
				}
			});
		var discardMismatch = F4(
			function (line, state, pokemon, listed) {
				var _v3 = _Utils_Tuple2(pokemon.aR, group.bk);
				switch (_v3.b.$) {
					case 21:
						return _List_Nil;
					case 26:
						return _List_Nil;
					default:
						if (!_v3.a.$) {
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
									names(listed) + (' ' + ((($elm$core$List$length(listed) === 1) ? 'isn\'t' : 'aren\'t') + (' recorded as attached to or under this ' + (pokemon.j.bx + ('. Attached: ' + (names(attached) + ('. Underneath: ' + (names(under) + '.')))))))))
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
				ctx.r,
				$elm$core$List$head(
					A2($elm$core$List$drop, line, lineStates)));
			switch (action.$) {
				case 13:
					var a = action.a;
					return A3(missing, line, a.cE.j, a.cE);
				case 21:
					var pokemon = action.a.an;
					return _Utils_ap(
						A3(missing, line, pokemon.j, pokemon),
						A3(koMismatch, line, state, pokemon));
				case 22:
					var pokemon = action.a.an;
					return A3(missing, line, pokemon.j, pokemon);
				case 42:
					var pokemon = action.a.an;
					return A3(missing, line, pokemon.j, pokemon);
				case 45:
					var pokemon = action.a.an;
					return A3(missing, line, pokemon.j, pokemon);
				case 43:
					var pokemon = action.a.an;
					return A3(missing, line, pokemon.j, pokemon);
				case 44:
					var from = action.a.cr;
					var to = action.a.cG;
					return _Utils_ap(
						A3(missing, line, from.j, from),
						A3(missing, line, to.j, to));
				case 20:
					var target = action.a.cE;
					if (!target.$) {
						var t = target.a;
						return A3(missing, line, t.gN.j, t.gN);
					} else {
						return _List_Nil;
					}
				case 14:
					var e = action.a;
					return _Utils_eq(e.aR, $elm$core$Maybe$Nothing) ? _List_fromArray(
						[
							A2(problem, line, 'No ' + (e.cr.bx + (' of ' + (e.f + '\'s is in play to evolve.'))))
						]) : _List_Nil;
				case 15:
					var d = action.a;
					return _Utils_eq(d.aR, $elm$core$Maybe$Nothing) ? _List_fromArray(
						[
							A2(problem, line, 'No ' + (d.cr.bx + (' of ' + (d.fF + '\'s is in play to devolve.'))))
						]) : _List_Nil;
				case 18:
					var t = action.a;
					return _Utils_eq(t.aR, $elm$core$Maybe$Nothing) ? _List_fromArray(
						[
							A2(problem, line, 'No ' + (t.cr.bx + (' of ' + (t.f + ('\'s is in play to swap with ' + (t.cG.bx + '.'))))))
						]) : _List_Nil;
				case 26:
					var r = action.a;
					return _Utils_eq(r.aR, $elm$core$Maybe$Nothing) ? _List_fromArray(
						[
							A2(problem, line, 'No ' + (r.j.bx + (' of ' + (r.f + '\'s is Active to retreat.'))))
						]) : _List_Nil;
				case 27:
					var sw = action.a;
					return _Utils_eq(sw.gV, $elm$core$Maybe$Nothing) ? _List_fromArray(
						[
							A2(problem, line, 'No ' + (sw.cr.bx + (' of ' + (sw.f + '\'s is on the Bench to switch in.'))))
						]) : _List_Nil;
				case 23:
					var pokemon = action.a.an;
					return A3(missing, line, pokemon.j, pokemon);
				case 24:
					var pokemon = action.a.an;
					return A3(missing, line, pokemon.j, pokemon);
				case 29:
					var d = action.a;
					return A4(
						discardMismatch,
						line,
						state,
						d.an,
						_List_fromArray(
							[d.j]));
				case 30:
					var d = action.a;
					return A4(discardMismatch, line, state, d.an, listed);
				default:
					return _List_Nil;
			}
		};
		return A2($elm$core$List$concatMap, forLine, lines);
	});
var $author$project$Enrich$ordinalKey = function (action) {
	switch (action.$) {
		case 22:
			var pokemon = action.a.an;
			return $elm$core$Maybe$Just(
				_Utils_Tuple2(pokemon.f, pokemon.j.bt));
		case 43:
			var pokemon = action.a.an;
			return $elm$core$Maybe$Just(
				_Utils_Tuple2(pokemon.f, pokemon.j.bt));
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
			state.g1);
		if (!_v0.$) {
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
						A3($author$project$Instances$activeOf, env.w, pokemon.f, pokemon.j.bt)
					])),
			A3($author$project$Instances$benchOf, env.w, pokemon.f, pokemon.j.bt));
		var _v0 = A4(
			$author$project$Enrich$fittingKnockOut,
			env.gu,
			$author$project$Instances$preEvolutions(env.w),
			env.dV,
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
		var _v0 = env.cU;
		if (!_v0.$) {
			var _v1 = _v0.a;
			var player = _v1.a;
			var cardId = _v1.b;
			var iid = _v1.c;
			return (_Utils_eq(player, pokemon.f) && _Utils_eq(cardId, pokemon.j.bt)) ? $elm$core$Maybe$Just(iid) : $elm$core$Maybe$Nothing;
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
			var _v0 = A4(pick, ref.f, ref.j.bt, n, state);
			if (!_v0.$) {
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
				A3($author$project$Instances$firstInstance, player, ref.j.bt, env.t),
				$elm$core$Maybe$Nothing);
		};
		var other = _Utils_eq(ref.f, env.y.fS) ? env.y.eG : env.y.fS;
		return (playerHas(ref.f) || (!playerHas(other))) ? ref : _Utils_update(
			ref,
			{f: other});
	});
var $author$project$Enrich$retreatedFor = F2(
	function (env, pokemon) {
		var _v0 = env.c3;
		if (!_v0.$) {
			var _v1 = _v0.a;
			var player = _v1.a;
			var cardId = _v1.b;
			var iid = _v1.c;
			return (_Utils_eq(player, pokemon.f) && _Utils_eq(cardId, pokemon.j.bt)) ? $elm$core$Maybe$Just(iid) : $elm$core$Maybe$Nothing;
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
						aR: A2($author$project$Enrich$fill, resolved, ref.aR)
					});
			});
		var first = F2(
			function (state, ref) {
				return A3($author$project$Instances$firstInstance, ref.f, ref.j.bt, state);
			});
		switch (action.$) {
			case 20:
				var info0 = action.a;
				var info = _Utils_update(
					info0,
					{
						dk: A2(
							set,
							A2(
								$author$project$Enrich$orElse,
								A2(first, env.w, info0.dk),
								A3($author$project$Instances$activeOf, env.w, info0.dk.f, info0.dk.j.bt)),
							info0.dk)
					});
				var _v1 = info.cE;
				if (!_v1.$) {
					var t = _v1.a;
					return $author$project$Action$UsedAttack(
						_Utils_update(
							info,
							{
								cE: $elm$core$Maybe$Just(
									_Utils_update(
										t,
										{
											gN: A2(
												set,
												A2(first, env.t, t.gN),
												t.gN)
										}))
							}));
				} else {
					return $author$project$Action$UsedAttack(info);
				}
			case 22:
				var pokemon = action.a.an;
				var amount = action.a.ez;
				var target = isTop ? A2(first, env.t, pokemon) : ((_Utils_eq(
					env.dv,
					$elm$core$Maybe$Just(pokemon.f)) && (!$elm$core$List$isEmpty(
					A3($author$project$Instances$benchOf, env.t, pokemon.f, pokemon.j.bt)))) ? A4($author$project$Enrich$nthOrLast, $author$project$Instances$nthBenchInstance, env.t, pokemon, n) : A4($author$project$Enrich$nthOrLast, $author$project$Instances$nthInstance, env.t, pokemon, n));
				return $author$project$Action$TookDamage(
					{
						ez: amount,
						an: A2(set, target, pokemon)
					});
			case 42:
				var pokemon = action.a.an;
				var counters = action.a.gI;
				return $author$project$Action$PoisonCheckupDamage(
					{
						gI: counters,
						an: A2(
							set,
							A2(first, env.t, pokemon),
							pokemon)
					});
			case 45:
				var pokemon = action.a.an;
				var amount = action.a.ez;
				var copies = _Utils_ap(
					A2(
						$elm$core$List$filterMap,
						$elm$core$Basics$identity,
						_List_fromArray(
							[
								A3($author$project$Instances$activeOf, env.t, pokemon.f, pokemon.j.bt)
							])),
					A3($author$project$Instances$benchOf, env.t, pokemon.f, pokemon.j.bt));
				var damaged = A2(
					$elm$core$List$filter,
					function (iid) {
						return _Utils_cmp(
							env.aN(iid),
							amount) > -1;
					},
					copies);
				return $author$project$Action$HealedDamage(
					{
						ez: amount,
						an: A2(
							set,
							A2(
								$author$project$Enrich$orElse,
								A2(first, env.t, pokemon),
								$elm$core$List$head(damaged)),
							pokemon)
					});
			case 43:
				var info = action.a;
				var pokemon = A2($author$project$Enrich$ownerOf, env, info.an);
				var player = info.f;
				var count = info.E;
				var target = function () {
					var _v2 = env.ds;
					switch (_v2) {
						case 1:
							return A2(
								$author$project$Enrich$orElse,
								A4($author$project$Enrich$nthOrLast, $author$project$Instances$nthInstance, env.t, pokemon, n),
								A3($author$project$Instances$activeOf, env.t, pokemon.f, pokemon.j.bt));
						case 2:
							return $elm$core$List$isEmpty(
								A3($author$project$Instances$benchOf, env.t, pokemon.f, pokemon.j.bt)) ? A4($author$project$Enrich$nthOrLast, $author$project$Instances$nthBenchInstance, env.t, pokemon, n) : A2(
								$author$project$Enrich$orElse,
								$elm$core$List$head(
									$elm$core$List$reverse(
										A3($author$project$Instances$benchOf, env.t, pokemon.f, pokemon.j.bt))),
								$elm$core$List$head(
									A2(
										$elm$core$List$drop,
										n,
										A3($author$project$Instances$benchOf, env.t, pokemon.f, pokemon.j.bt))));
						default:
							return A4($author$project$Enrich$nthOrLast, $author$project$Instances$nthBenchInstance, env.t, pokemon, n);
					}
				}();
				return $author$project$Action$PlacedDamageCounters(
					{
						E: count,
						f: player,
						an: A2(set, target, pokemon)
					});
			case 44:
				var info = action.a;
				var to = A2($author$project$Enrich$ownerOf, env, info.cG);
				var player = info.f;
				var from = A2($author$project$Enrich$ownerOf, env, info.cr);
				var count = info.E;
				var copiesOf = function (ref) {
					return _Utils_ap(
						A2(
							$elm$core$List$filterMap,
							$elm$core$Basics$identity,
							_List_fromArray(
								[
									A3($author$project$Instances$activeOf, env.t, ref.f, ref.j.bt)
								])),
						A3($author$project$Instances$benchOf, env.t, ref.f, ref.j.bt));
				};
				var ref_fromPick = $elm$core$List$head(
					A2(
						$elm$core$List$filter,
						function (iid) {
							return _Utils_cmp(
								env.aN(iid),
								count * 10) > -1;
						},
						copiesOf(from)));
				var fromInstance = function () {
					if (!ref_fromPick.$) {
						var iid = ref_fromPick.a;
						return $elm$core$Maybe$Just(iid);
					} else {
						return A2(first, env.t, from);
					}
				}();
				var toInstance = A2(
					$author$project$Enrich$orElse,
					A2(first, env.t, to),
					$elm$core$List$head(
						A2(
							$elm$core$List$filter,
							function (iid) {
								return !_Utils_eq(
									$elm$core$Maybe$Just(iid),
									A2($author$project$Enrich$orElse, fromInstance, info.cr.aR));
							},
							copiesOf(to))));
				return $author$project$Action$MovedDamageCounters(
					{
						E: count,
						cr: A2(set, fromInstance, from),
						f: player,
						cG: A2(set, toInstance, to)
					});
			case 21:
				var pokemon = action.a.an;
				return $author$project$Action$KnockedOut(
					{
						an: A2(
							set,
							A2($author$project$Enrich$knockedOutCopy, env, pokemon),
							pokemon)
					});
			case 23:
				var pokemon = action.a.an;
				var condition = action.a.eN;
				return $author$project$Action$ConditionApplied(
					{
						eN: condition,
						an: A2(
							set,
							A3($author$project$Instances$activeOf, env.t, pokemon.f, pokemon.j.bt),
							pokemon)
					});
			case 24:
				var pokemon = action.a.an;
				var condition = action.a.eN;
				return $author$project$Action$ConditionRemoved(
					{
						eN: condition,
						an: A2(
							set,
							A3($author$project$Instances$activeOf, env.t, pokemon.f, pokemon.j.bt),
							pokemon)
					});
			case 25:
				var pokemon = action.a.an;
				return (!_Utils_eq(
					A3($author$project$Instances$activeOf, env.w, pokemon.f, pokemon.j.bt),
					$elm$core$Maybe$Nothing)) ? action : $author$project$Action$MovedToActive(
					{
						an: A2(
							set,
							A3($author$project$Instances$benchPromotion, env.w, pokemon.f, pokemon.j.bt),
							pokemon)
					});
			case 13:
				var info = action.a;
				var benchCopies = A3($author$project$Instances$benchOf, env.t, info.cE.f, info.cE.j.bt);
				var activeCopy = A2(
					$elm$core$List$filterMap,
					$elm$core$Basics$identity,
					_List_fromArray(
						[
							A3($author$project$Instances$activeOf, env.t, info.cE.f, info.cE.j.bt)
						]));
				var ordered = function () {
					var _v6 = info.bz;
					if (_v6 === 1) {
						return _Utils_ap(benchCopies, activeCopy);
					} else {
						return _Utils_ap(activeCopy, benchCopies);
					}
				}();
				var allowed = function () {
					var _v4 = A2($elm$core$Dict$get, env.dU, env.em);
					if (!_v4.$) {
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
							cE: A2(
								set,
								env.d$ ? $elm$core$List$maximum(allowed) : $elm$core$List$head(allowed),
								info.cE)
						}));
			case 29:
				var card = action.a.j;
				var pokemon = action.a.an;
				var candidates = _Utils_ap(
					A2(
						$elm$core$List$filterMap,
						$elm$core$Basics$identity,
						_List_fromArray(
							[
								A3($author$project$Instances$activeOf, env.w, pokemon.f, pokemon.j.bt)
							])),
					A3($author$project$Instances$benchOf, env.w, pokemon.f, pokemon.j.bt));
				var holder = A2(
					$author$project$Enrich$orElse,
					$elm$core$List$head(candidates),
					$elm$core$List$head(
						A2(
							$elm$core$List$filter,
							function (iid) {
								return A2(env.dI, iid, card.bx);
							},
							candidates)));
				return $author$project$Action$CardDiscardedFrom(
					{
						j: card,
						an: A2(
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
			case 30:
				var pokemon = action.a.an;
				var count = action.a.E;
				var holdsAll = function (iid) {
					return (!$elm$core$List$isEmpty(env.cv)) && A2(
						$author$project$Enrich$subsetOf,
						env.cv,
						_Utils_ap(
							env.gu(iid),
							A2($author$project$Instances$preEvolutions, env.bA, iid)));
				};
				var copies = _Utils_ap(
					A2(
						$elm$core$List$filterMap,
						$elm$core$Basics$identity,
						_List_fromArray(
							[
								A3($author$project$Instances$activeOf, env.bA, pokemon.f, pokemon.j.bt)
							])),
					A3($author$project$Instances$benchOf, env.bA, pokemon.f, pokemon.j.bt));
				return $author$project$Action$NCardsDiscardedFrom(
					{
						E: count,
						an: A2(
							set,
							A2(
								$author$project$Enrich$orElse,
								A2(
									$author$project$Enrich$orElse,
									A2(first, env.bA, pokemon),
									A3($author$project$Instances$activeOf, env.bA, pokemon.f, pokemon.j.bt)),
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
			case 15:
				var info = action.a;
				var devolvesTo = function (iid) {
					return _Utils_eq(
						A2(
							$elm$core$Maybe$map,
							function ($) {
								return $.bt;
							},
							$elm$core$List$head(
								A2($author$project$Instances$preEvolutions, env.w, iid))),
						$elm$core$Maybe$Just(info.cG.bt));
				};
				var copies = function () {
					var _v7 = info.bz;
					if (_v7 === 1) {
						return A3($author$project$Instances$benchOf, env.w, info.fF, info.cr.bt);
					} else {
						return A2(
							$elm$core$List$filterMap,
							$elm$core$Basics$identity,
							_List_fromArray(
								[
									A3($author$project$Instances$activeOf, env.w, info.fF, info.cr.bt)
								]));
					}
				}();
				return $author$project$Action$Devolved(
					_Utils_update(
						info,
						{
							aR: A2(
								$author$project$Enrich$fill,
								A2(
									$author$project$Enrich$orElse,
									$elm$core$List$head(copies),
									$elm$core$List$head(
										A2($elm$core$List$filter, devolvesTo, copies))),
								info.aR)
						}));
			case 18:
				var info = action.a;
				return $author$project$Action$Transformed(
					_Utils_update(
						info,
						{
							aR: A2(
								$author$project$Enrich$fill,
								function () {
									var _v8 = info.bz;
									if (_v8 === 1) {
										return $elm$core$List$head(
											A3($author$project$Instances$benchOf, env.w, info.f, info.cr.bt));
									} else {
										return A3($author$project$Instances$activeOf, env.w, info.f, info.cr.bt);
									}
								}(),
								info.aR)
						}));
			case 14:
				var info = action.a;
				return $author$project$Action$Evolved(
					_Utils_update(
						info,
						{
							aR: A2(
								$author$project$Enrich$fill,
								function () {
									var _v9 = info.bz;
									if (_v9 === 1) {
										return $elm$core$List$head(
											A3($author$project$Instances$benchOf, env.w, info.f, info.cr.bt));
									} else {
										return A3($author$project$Instances$activeOf, env.w, info.f, info.cr.bt);
									}
								}(),
								info.aR)
						}));
			case 26:
				var info = action.a;
				return $author$project$Action$Retreated(
					_Utils_update(
						info,
						{
							aR: A2(
								$author$project$Enrich$fill,
								A3($author$project$Instances$activeOf, env.w, info.f, info.j.bt),
								info.aR)
						}));
			case 27:
				var info = action.a;
				return $author$project$Action$Switched(
					_Utils_update(
						info,
						{
							gV: A2(
								$author$project$Enrich$fill,
								A3($author$project$Instances$benchPromotion, env.w, info.f, info.cr.bt),
								info.gV),
							hA: A2(
								$author$project$Enrich$fill,
								$elm$core$String$isEmpty(info.cG.bt) ? $elm$core$Maybe$Nothing : A3($author$project$Instances$activeOf, env.w, info.f, info.cG.bt),
								info.hA)
						}));
			default:
				return action;
		}
	});
var $author$project$Enrich$resolveWith = F3(
	function (ctx, post, group) {
		var pre = ctx.r;
		var topEnv = {
			gu: ctx._,
			ds: $author$project$Enrich$countersWhereOf(group),
			aN: ctx.aN,
			dv: $author$project$Enrich$defenderOwnerOf(group.bk),
			dI: F2(
				function (iid, cardId) {
					return A2(ctx.bL, iid, cardId) > 0;
				}),
			cU: $elm$core$Maybe$Nothing,
			dU: 0,
			cv: _List_Nil,
			dV: $author$project$Enrich$listedInGroup(group),
			d$: A2($author$project$Enrich$hasTarget, 0, group),
			w: pre,
			d5: A2($author$project$Enrich$hasTarget, 1, group),
			y: ctx.y,
			t: post,
			bA: pre,
			c3: $elm$core$Maybe$Nothing,
			em: A2($author$project$Enrich$soleHoldersOf, ctx, group)
		};
		var topAction = A4($author$project$Enrich$resolveAction, topEnv, true, 0, group.bk);
		var retreated = function () {
			if (topAction.$ === 26) {
				var player = topAction.a.f;
				var card = topAction.a.j;
				var instance = topAction.a.aR;
				return A2(
					$elm$core$Maybe$map,
					function (iid) {
						return _Utils_Tuple3(player, card.bt, iid);
					},
					instance);
			} else {
				return $elm$core$Maybe$Nothing;
			}
		}();
		var knockedOut = function () {
			if (topAction.$ === 21) {
				var pokemon = topAction.a.an;
				return A2(
					$elm$core$Maybe$map,
					function (iid) {
						return _Utils_Tuple3(pokemon.f, pokemon.j.bt, iid);
					},
					pokemon.aR);
			} else {
				return $elm$core$Maybe$Nothing;
			}
		}();
		var afterTop = A2($author$project$Instances$applyActionToInstances, topAction, pre);
		var folded = A3(
			$elm$core$List$foldl,
			F2(
				function (detail, _v0) {
					var acc = _v0.bK;
					var now = _v0.w;
					var counts = _v0.d;
					var states = _v0.aX;
					var linked = function () {
						var _v2 = _Utils_Tuple2(topEnv.d5, detail.bk);
						if (_v2.a && (_v2.b.$ === 13)) {
							var info = _v2.b.a;
							return _Utils_eq(info.cE.aR, $elm$core$Maybe$Nothing) ? A2(
								$elm$core$Maybe$withDefault,
								detail,
								A2(
									$elm$core$Maybe$map,
									function (iid) {
										return _Utils_update(
											detail,
											{
												bk: $author$project$Action$Attached(
													_Utils_update(
														info,
														{
															cE: function (t) {
																return _Utils_update(
																	t,
																	{
																		aR: $elm$core$Maybe$Just(iid)
																	});
															}(info.cE)
														}))
											});
									},
									$elm$core$List$head(
										A2(
											$elm$core$List$filterMap,
											function (d) {
												var _v3 = d.bk;
												if (_v3.$ === 13) {
													var earlier = _v3.a;
													return (_Utils_eq(earlier.cE.f, info.cE.f) && _Utils_eq(earlier.cE.j.bt, info.cE.j.bt)) ? earlier.cE.aR : $elm$core$Maybe$Nothing;
												} else {
													return $elm$core$Maybe$Nothing;
												}
											},
											acc)))) : detail;
						} else {
							return detail;
						}
					}();
					var key = $author$project$Enrich$ordinalKey(detail.bk);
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
							bk: A4(
								$author$project$Enrich$resolveAction,
								_Utils_update(
									topEnv,
									{
										cU: knockedOut,
										dU: $elm$core$List$length(acc) + 1,
										cv: $author$project$Enrich$listedCards(detail),
										w: now,
										c3: retreated
									}),
								false,
								n,
								linked.bk)
						});
					var nextNow = A3(
						$elm$core$List$foldl,
						F2(
							function (bullet, st) {
								return A2($author$project$Instances$applyActionToInstances, bullet.bk, st);
							}),
						A2($author$project$Instances$applyDetailToInstances, resolved, now),
						resolved.dp);
					var nextCounts = function () {
						if (!key.$) {
							var k = key.a;
							return A3($elm$core$Dict$insert, k, n + 1, counts);
						} else {
							return counts;
						}
					}();
					return {
						bK: _Utils_ap(
							acc,
							_List_fromArray(
								[resolved])),
						d: nextCounts,
						w: nextNow,
						aX: _Utils_ap(
							states,
							_List_fromArray(
								[now]))
					};
				}),
			{
				bK: _List_Nil,
				d: $elm$core$Dict$empty,
				w: afterTop,
				aX: _List_fromArray(
					[pre])
			},
			group.eX);
		return _Utils_Tuple3(
			_Utils_update(
				group,
				{bk: topAction, eX: folded.bK}),
			folded.w,
			folded.aX);
	});
var $author$project$Enrich$resolveTargets = F2(
	function (ctx, group) {
		var _v0 = A3($author$project$Enrich$resolveWith, ctx, ctx.r, group);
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
					return $.E;
				},
				A2(
					$elm$core$List$filter,
					function (m) {
						return (!m.cG) && (_Utils_eq(m.f, ctx.y.fS) && $elm$core$List$isEmpty(m.gC));
					},
					moves)));
		return ((unknownCount > 0) && (!ctx.dN)) ? _List_fromArray(
			[
				{
				dU: 0,
				g5: $elm$core$String$fromInt(unknownCount) + (' unknown card(s) went into ' + (ctx.y.fS + '\'s hand, but their own cards are always shown: a line is probably credited to the wrong player.'))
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
					$author$project$Enrich$pairSwaps(
						A2(
							$author$project$Enrich$correctStadiumActivation,
							ctx,
							A2(
								$author$project$Enrich$normalizeOpponentShuffle,
								ctx,
								A2(
									$author$project$Enrich$normalizeBothHandsShuffle,
									ctx,
									$author$project$Enrich$normalizePairedStadiums(raw))))))));
		var guessed = A2($author$project$Enrich$resolveTargets, ctx, corrected);
		var _v0 = function () {
			if ($elm$core$Dict$isEmpty(ctx.az)) {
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
					$elm$core$Maybe$andThen,
					function (t) {
						return ((m.cG === 1) || ((m.cG === 2) && A2(
							$elm$core$List$any,
							function (c) {
								return _Utils_eq(c.bt, t.j.bt);
							},
							m.gC))) ? $elm$core$Maybe$Just(
							A2($author$project$Action$LeftPlay, m.f, t.aR)) : $elm$core$Maybe$Nothing;
					},
					m.cE);
			},
			A2(
				$elm$core$List$filter,
				function (m) {
					return (m.cr === 5) || (m.cr === 4);
				},
				moves));
		return _Utils_update(
			group,
			{
				eM: _Utils_ap(
					A2($author$project$Enrich$attachSourceChoices, ctx, group),
					A5($author$project$Enrich$choicePointsOf, ctx, guessed.a, group, postState, lineStates)),
				e1: _Utils_ap(
					A2($author$project$Enrich$effectsForGroup, ctx, group),
					leftPlay),
				fu: moves,
				fO: _Utils_ap(
					A3($author$project$Enrich$problemsOf, ctx, group, lineStates),
					A2($author$project$Enrich$unknownCardsInHand, ctx, moves)),
				gc: A2($author$project$Enrich$pokemonTargets, ctx, group)
			});
	});
var $elm$core$Set$insert = F2(
	function (key, _v0) {
		var dict = _v0;
		return A3($elm$core$Dict$insert, key, 0, dict);
	});
var $author$project$Enrich$preEvolutionsIn = function (group) {
	return A2(
		$elm$core$List$filterMap,
		function (action) {
			if (action.$ === 14) {
				var from = action.a.cr;
				return $elm$core$Maybe$Just(from.bt);
			} else {
				return $elm$core$Maybe$Nothing;
			}
		},
		A2(
			$elm$core$List$cons,
			group.bk,
			A2(
				$elm$core$List$map,
				function ($) {
					return $.bk;
				},
				group.eX)));
};
var $author$project$Enrich$stadiumAfter = F2(
	function (before, group) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (m, current) {
					return (m.cG === 7) ? A2(
						$author$project$Enrich$orElse,
						current,
						A2(
							$elm$core$Maybe$map,
							function ($) {
								return $.bx;
							},
							$elm$core$List$head(m.gC))) : (((m.cr === 7) && _Utils_eq(
						A2(
							$elm$core$Maybe$map,
							function ($) {
								return $.bx;
							},
							$elm$core$List$head(m.gC)),
						current)) ? $elm$core$Maybe$Nothing : current);
				}),
			before,
			group.fu);
	});
var $author$project$Main$withNextGroup = F2(
	function (next, context) {
		return _Utils_update(
			context,
			{fy: next});
	});
var $author$project$Main$enrichStepAhead = F6(
	function (next, players, isSetup, groupChoices, known, raw) {
		var mismatch = F4(
			function (name, before, now, breakdown) {
				return ((now !== 60) && (!_Utils_eq(now, before))) ? _List_fromArray(
					[
						{
						dU: 0,
						g5: 'Card count: ' + (name + (' has ' + ($elm$core$String$fromInt(now) + (' cards instead of 60 (' + ($author$project$Main$breakdownText(breakdown) + ').')))))
					}
					]) : _List_Nil;
			});
		var enriched = A2(
			$author$project$Enrich$enrichGroup,
			A2(
				$author$project$Main$withNextGroup,
				next,
				A4($author$project$Main$enrichContext, players, isSetup, groupChoices, known)),
			raw);
		var instances = A2($author$project$Instances$applyGroupToInstances, enriched, known.r);
		var learned = {
			aw: A2($author$project$Main$applyGroupToAttachments, enriched, known.aw),
			gJ: A2($author$project$Main$applyGroupToDamage, enriched, known.gJ),
			eU: A2($author$project$Enrich$deckTopAfter, known.eU, enriched),
			ay: A3($author$project$Main$applyGroupToDiscard, players.fS, known.ay, enriched),
			O: A3($author$project$Main$applyGroupToHand, players.fS, known.O, enriched),
			r: instances,
			F: A3($author$project$Main$applyGroupToPiles, players.fS, known.F, enriched),
			cB: A3(
				$elm$core$List$foldl,
				$elm$core$Set$insert,
				known.cB,
				$author$project$Enrich$preEvolutionsIn(enriched)),
			en: A2($author$project$Enrich$stadiumAfter, known.en, enriched),
			ca: A2($author$project$Main$applyGroupToStadium, known.ca, enriched),
			bG: known.bG
		};
		var counts = A2($author$project$Main$cardCounts, players, learned);
		var countProblems = _Utils_ap(
			A4(mismatch, players.fS, known.bG.fS, counts.fS.bF, counts.fS),
			A4(mismatch, players.eG, known.bG.eG, counts.eG.bF, counts.eG));
		return _Utils_Tuple2(
			_Utils_update(
				enriched,
				{
					fO: _Utils_ap(enriched.fO, countProblems)
				}),
			_Utils_update(
				learned,
				{
					bG: {eG: counts.eG.bF, fS: counts.fS.bF}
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
							if ((!_v2.a.$) && (!_v2.b.$)) {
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
var $author$project$Main$withNext = function (items) {
	return A3(
		$elm$core$List$map2,
		$elm$core$Tuple$pair,
		items,
		_Utils_ap(
			A2(
				$elm$core$List$map,
				$elm$core$Maybe$Just,
				A2($elm$core$List$drop, 1, items)),
			_List_fromArray(
				[$elm$core$Maybe$Nothing])));
};
var $author$project$Main$collectAndCorrectGroups = F5(
	function (players, choices, replay, sectionIndex, groupIndex) {
		return $elm$core$List$reverse(
			A3(
				$elm$core$List$foldl,
				F2(
					function (_v0, _v1) {
						var entry = _v0.a;
						var following = _v0.b;
						var known = _v1.a;
						var acc = _v1.b;
						var _v2 = A6(
							$author$project$Main$enrichStepAhead,
							A2(
								$elm$core$Maybe$map,
								function ($) {
									return $.bB;
								},
								following),
							players,
							entry.dN,
							A3($author$project$Main$groupChoicesFor, choices, entry.bd, entry.a7),
							known,
							entry.bB);
						var enriched = _v2.a;
						var nextKnown = _v2.b;
						return _Utils_Tuple2(
							nextKnown,
							A2($elm$core$List$cons, enriched, acc));
					}),
				_Utils_Tuple2($author$project$Main$emptyKnown, _List_Nil),
				$author$project$Main$withNext(
					A3($author$project$Main$collectAllGroups, replay, sectionIndex, groupIndex))).b);
	});
var $author$project$Main$computeAttachments = F2(
	function (players, groups) {
		return A3($elm$core$List$foldl, $author$project$Main$applyGroupToAttachments, $author$project$Main$emptyAttachments, groups);
	});
var $author$project$Main$applyActionToConditions = F2(
	function (action, state) {
		switch (action.$) {
			case 23:
				var pokemon = action.a.an;
				var condition = action.a.eN;
				var _v1 = pokemon.aR;
				if (!_v1.$) {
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
			case 24:
				var pokemon = action.a.an;
				var condition = action.a.eN;
				var _v2 = pokemon.aR;
				if (!_v2.$) {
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
					if (!effect.$) {
						var pokemon = effect.a;
						var _v1 = pokemon.aR;
						if (!_v1.$) {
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
			group.e1);
		var state1 = A2($author$project$Main$applyActionToConditions, group.bk, cleared);
		return A3(
			$elm$core$List$foldl,
			F2(
				function (detail, s) {
					var s1 = A2($author$project$Main$applyActionToConditions, detail.bk, s);
					return A3(
						$elm$core$List$foldl,
						F2(
							function (bullet, bs) {
								return A2($author$project$Main$applyActionToConditions, bullet.bk, bs);
							}),
						s1,
						detail.dp);
				}),
			state1,
			group.eX);
	});
var $author$project$Main$emptyConditions = $elm$core$Dict$empty;
var $author$project$Main$computeConditions = F2(
	function (players, groups) {
		return A3($elm$core$List$foldl, $author$project$Main$applyGroupToConditions, $author$project$Main$emptyConditions, groups);
	});
var $author$project$Main$emptyDamage = $elm$core$Dict$empty;
var $author$project$Main$computeDamage = F2(
	function (players, groups) {
		return A3($elm$core$List$foldl, $author$project$Main$applyGroupToDamage, $author$project$Main$emptyDamage, groups);
	});
var $author$project$Main$computeDiscard = F2(
	function (players, groups) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (group, d) {
					return A3($author$project$Main$applyGroupToDiscard, players.fS, d, group);
				}),
			$author$project$Main$emptyDiscard,
			groups);
	});
var $author$project$Main$computeHand = F2(
	function (players, groups) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (group, h) {
					return A3($author$project$Main$applyGroupToHand, players.fS, h, group);
				}),
			$author$project$Main$emptyHand,
			groups);
	});
var $author$project$Main$computeInstances = F2(
	function (players, groups) {
		return A3($elm$core$List$foldl, $author$project$Instances$applyGroupToInstances, $author$project$Instances$emptyInstances, groups);
	});
var $author$project$Main$computePiles = F2(
	function (players, groups) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (group, p) {
					return A3($author$project$Main$applyGroupToPiles, players.fS, p, group);
				}),
			$author$project$Main$emptyPiles,
			groups);
	});
var $author$project$Main$applyGroupToPrizeCards = F3(
	function (red, state, group) {
		var _v0 = group.bk;
		if (_v0.$ === 41) {
			var player = _v0.a.f;
			var taken = A2(
				$elm$core$List$filterMap,
				function (d) {
					var _v1 = d.bk;
					if (_v1.$ === 31) {
						var info = _v1.a;
						return _Utils_eq(info.f, player) ? $elm$core$Maybe$Just(info.j) : $elm$core$Maybe$Nothing;
					} else {
						return $elm$core$Maybe$Nothing;
					}
				},
				group.eX);
			return _Utils_eq(player, red) ? _Utils_update(
				state,
				{
					fS: _Utils_ap(state.fS, taken)
				}) : _Utils_update(
				state,
				{
					eG: _Utils_ap(state.eG, taken)
				});
		} else {
			return state;
		}
	});
var $author$project$Main$emptyPrizeCards = {eG: _List_Nil, fS: _List_Nil};
var $author$project$Main$computePrizeCards = F2(
	function (players, groups) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (group, st) {
					return A3($author$project$Main$applyGroupToPrizeCards, players.fS, st, group);
				}),
			$author$project$Main$emptyPrizeCards,
			groups);
	});
var $author$project$Main$computeStadium = F2(
	function (players, groups) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (group, st) {
					return A2($author$project$Main$applyGroupToStadium, st, group);
				}),
			$elm$core$Maybe$Nothing,
			groups);
	});
var $author$project$Main$currentGroupFrom = F4(
	function (replay, si, gi, groups) {
		var groupsInSection = A2(
			$elm$core$Maybe$withDefault,
			0,
			A2(
				$elm$core$Maybe$map,
				A2(
					$elm$core$Basics$composeR,
					$author$project$Main$sectionLines,
					A2($elm$core$Basics$composeR, $author$project$Enrich$groupSection, $elm$core$List$length)),
				$elm$core$List$head(
					A2($elm$core$List$drop, si, replay.Z))));
		return (_Utils_cmp(gi, groupsInSection) < 0) ? $elm$core$List$head(
			$elm$core$List$reverse(groups)) : $elm$core$Maybe$Nothing;
	});
var $author$project$Main$detailCardList = function (detail) {
	return $elm$core$List$concat(
		A2(
			$elm$core$List$filterMap,
			function (b) {
				var _v0 = b.bk;
				if (_v0.$ === 53) {
					var cards = _v0.a;
					return $elm$core$Maybe$Just(cards);
				} else {
					return $elm$core$Maybe$Nothing;
				}
			},
			detail.dp));
};
var $author$project$Main$drawnIn = function (ds) {
	return A2(
		$elm$core$List$concatMap,
		function (d) {
			var _v0 = d.bk;
			switch (_v0.$) {
				case 10:
					var drewData = _v0.a;
					var known = $author$project$Main$detailCardList(d);
					return $elm$core$List$isEmpty(known) ? A2($elm$core$List$repeat, drewData.E, $elm$core$Maybe$Nothing) : A2($elm$core$List$map, $elm$core$Maybe$Just, known);
				case 9:
					var drewData = _v0.a;
					return _List_fromArray(
						[drewData.j]);
				case 11:
					var drewCardData = _v0.a;
					var _v1 = drewCardData.gs;
					if (_v1.$ === 1) {
						return _List_fromArray(
							[
								$elm$core$Maybe$Just(drewCardData.j)
							]);
					} else {
						return _List_Nil;
					}
				case 32:
					var movedData = _v0.a;
					var _v2 = movedData.j;
					if (!_v2.$) {
						var c = _v2.a;
						return _List_fromArray(
							[
								$elm$core$Maybe$Just(c)
							]);
					} else {
						return A2(
							$elm$core$List$repeat,
							A2($elm$core$Maybe$withDefault, 1, movedData.E),
							$elm$core$Maybe$Nothing);
					}
				default:
					return _List_Nil;
			}
		},
		ds);
};
var $author$project$Main$emptyPlayerCards = {bl: _List_Nil, aP: _List_Nil, ar: _List_Nil, bD: _List_Nil};
var $author$project$Main$currentPlayFromGroup = F2(
	function (players, group) {
		var _v0 = group.bk;
		switch (_v0.$) {
			case 28:
				var card = _v0.a.j;
				var byPokemon = A2(
					$elm$core$List$filterMap,
					function (d) {
						var _v3 = d.bk;
						switch (_v3.$) {
							case 13:
								var r = _v3.a;
								return $elm$core$Maybe$Just(r.cE.f);
							case 29:
								var r = _v3.a;
								return $elm$core$Maybe$Just(r.an.f);
							case 30:
								var r = _v3.a;
								return $elm$core$Maybe$Just(r.an.f);
							default:
								return $elm$core$Maybe$Nothing;
						}
					},
					group.eX);
				var byPlayerLines = A2(
					$elm$core$List$filterMap,
					function (d) {
						var _v2 = d.bk;
						switch (_v2.$) {
							case 12:
								var r = _v2.a;
								return $elm$core$Maybe$Just(r.f);
							case 10:
								var r = _v2.a;
								return $elm$core$Maybe$Just(r.f);
							case 9:
								var r = _v2.a;
								return $elm$core$Maybe$Just(r.f);
							case 11:
								var r = _v2.a;
								return $elm$core$Maybe$Just(r.f);
							case 40:
								var r = _v2.a;
								return $elm$core$Maybe$Just(r.f);
							case 39:
								var r = _v2.a;
								return $elm$core$Maybe$Just(r.f);
							case 36:
								var r = _v2.a;
								return $elm$core$Maybe$Just(r.f);
							case 32:
								var r = _v2.a;
								return $elm$core$Maybe$Just(r.f);
							default:
								return $elm$core$Maybe$Nothing;
						}
					},
					group.eX);
				var actor = $elm$core$List$head(
					_Utils_ap(byPokemon, byPlayerLines));
				if (!actor.$) {
					var player = actor.a;
					return A2(
						$elm$core$Maybe$map,
						function (p) {
							return _Utils_update(
								p,
								{a$: true});
						},
						A2(
							$author$project$Main$currentPlayFromGroup,
							players,
							_Utils_update(
								group,
								{
									bk: $author$project$Action$PlayedTrainer(
										{j: card, f: player})
								})));
				} else {
					return $elm$core$Maybe$Nothing;
				}
			case 8:
				var player = _v0.a.f;
				var card = _v0.a.j;
				var extractShuffled = function (ds) {
					return A2(
						$elm$core$List$concatMap,
						function (d) {
							var _v11 = d.bk;
							if (_v11.$ === 36) {
								var shuffleData = _v11.a;
								var _v12 = shuffleData.j;
								if (!_v12.$) {
									var c = _v12.a;
									return _List_fromArray(
										[
											$elm$core$Maybe$Just(c)
										]);
								} else {
									var known = $author$project$Main$detailCardList(d);
									return $elm$core$List$isEmpty(known) ? A2(
										$elm$core$List$repeat,
										A2($elm$core$Maybe$withDefault, 1, shuffleData.E),
										$elm$core$Maybe$Nothing) : A2($elm$core$List$map, $elm$core$Maybe$Just, known);
								}
							} else {
								return _List_Nil;
							}
						},
						ds);
				};
				var extractDrawn = $author$project$Main$drawnIn;
				var extractBenched = function (ds) {
					return A2(
						$elm$core$List$concatMap,
						function (d) {
							var _v7 = d.bk;
							switch (_v7.$) {
								case 11:
									var drewCardBench = _v7.a;
									var _v8 = drewCardBench.gs;
									if ((!_v8.$) && (_v8.a === 1)) {
										var _v9 = _v8.a;
										return _List_fromArray(
											[
												$elm$core$Maybe$Just(drewCardBench.j)
											]);
									} else {
										return _List_Nil;
									}
								case 12:
									var count = _v7.a.E;
									var position = _v7.a.bz;
									if (position === 1) {
										var known = $author$project$Main$detailCardList(d);
										return $elm$core$List$isEmpty(known) ? A2($elm$core$List$repeat, count, $elm$core$Maybe$Nothing) : A2($elm$core$List$map, $elm$core$Maybe$Just, known);
									} else {
										return _List_Nil;
									}
								default:
									return _List_Nil;
							}
						},
						ds);
				};
				var detailOwner = function (d) {
					var _v6 = d.bk;
					switch (_v6.$) {
						case 40:
							var rec = _v6.a;
							return $elm$core$Maybe$Just(rec.f);
						case 39:
							var rec = _v6.a;
							return $elm$core$Maybe$Just(rec.f);
						case 36:
							var rec = _v6.a;
							return $elm$core$Maybe$Just(rec.f);
						case 10:
							var rec = _v6.a;
							return $elm$core$Maybe$Just(rec.f);
						case 9:
							var rec = _v6.a;
							return $elm$core$Maybe$Just(rec.f);
						case 11:
							var rec = _v6.a;
							return $elm$core$Maybe$Just(rec.f);
						case 32:
							var rec = _v6.a;
							return $elm$core$Maybe$Just(rec.f);
						case 12:
							var rec = _v6.a;
							return $elm$core$Maybe$Just(rec.f);
						default:
							return $elm$core$Maybe$Nothing;
					}
				};
				var correctedDetails = group.eX;
				var detailsFor = function (p) {
					return A2(
						$elm$core$List$filter,
						function (d) {
							return _Utils_eq(
								detailOwner(d),
								$elm$core$Maybe$Just(p));
						},
						correctedDetails);
				};
				var putOnTopIds = A2(
					$elm$core$List$filterMap,
					function (d) {
						var _v5 = d.bk;
						if (_v5.$ === 34) {
							var rec = _v5.a;
							return $elm$core$Maybe$Just(rec.j.bt);
						} else {
							return $elm$core$Maybe$Nothing;
						}
					},
					correctedDetails);
				var extractDiscards = function (ds) {
					return A2(
						$elm$core$List$concatMap,
						function (d) {
							var _v4 = d.bk;
							switch (_v4.$) {
								case 40:
									var discardData = _v4.a;
									return A2($elm$core$List$member, discardData.j.bt, putOnTopIds) ? _List_Nil : _List_fromArray(
										[
											$elm$core$Maybe$Just(discardData.j)
										]);
								case 39:
									var discardData = _v4.a;
									var known = $author$project$Main$detailCardList(d);
									return $elm$core$List$isEmpty(known) ? A2($elm$core$List$repeat, discardData.E, $elm$core$Maybe$Nothing) : A2($elm$core$List$map, $elm$core$Maybe$Just, known);
								default:
									return _List_Nil;
							}
						},
						ds);
				};
				var makePlayerCards = function (p) {
					var ds = detailsFor(p);
					return {
						bl: extractBenched(ds),
						aP: extractDiscards(ds),
						ar: extractDrawn(ds),
						bD: extractShuffled(ds)
					};
				};
				return $elm$core$Maybe$Just(
					{
						a$: false,
						eG: makePlayerCards(players.eG),
						j: A2(
							$elm$core$List$member,
							$author$project$CardKnowledge$DiscardsFromBoard,
							$author$project$CardKnowledge$rulesOf(group)) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(card),
						f: player,
						fS: makePlayerCards(players.fS),
						cc: false
					});
			case 41:
				var player = _v0.a.f;
				var drawnCards = A2(
					$elm$core$List$concatMap,
					function (d) {
						var _v13 = d.bk;
						if (_v13.$ === 31) {
							var card = _v13.a.j;
							return _List_fromArray(
								[card]);
						} else {
							return _List_Nil;
						}
					},
					group.eX);
				var playerCards = {bl: _List_Nil, aP: _List_Nil, ar: drawnCards, bD: _List_Nil};
				return $elm$core$List$isEmpty(drawnCards) ? $elm$core$Maybe$Nothing : (_Utils_eq(player, players.fS) ? $elm$core$Maybe$Just(
					{a$: false, eG: $author$project$Main$emptyPlayerCards, j: $elm$core$Maybe$Nothing, f: player, fS: playerCards, cc: true}) : $elm$core$Maybe$Just(
					{a$: false, eG: playerCards, j: $elm$core$Maybe$Nothing, f: player, fS: $author$project$Main$emptyPlayerCards, cc: true}));
			case 20:
				var attacker = _v0.a.dk;
				var correctedDetails = group.eX;
				var drawnFor = function (p) {
					return $author$project$Main$drawnIn(
						A2(
							$elm$core$List$filter,
							function (d) {
								var _v17 = d.bk;
								switch (_v17.$) {
									case 10:
										var rec = _v17.a;
										return _Utils_eq(rec.f, p);
									case 9:
										var rec = _v17.a;
										return _Utils_eq(rec.f, p);
									case 11:
										var rec = _v17.a;
										return _Utils_eq(rec.f, p);
									case 32:
										var rec = _v17.a;
										return _Utils_eq(rec.f, p);
									default:
										return false;
								}
							},
							correctedDetails));
				};
				var putOnTopIds = A2(
					$elm$core$List$filterMap,
					function (d) {
						var _v16 = d.bk;
						if (_v16.$ === 34) {
							var rec = _v16.a;
							return $elm$core$Maybe$Just(rec.j.bt);
						} else {
							return $elm$core$Maybe$Nothing;
						}
					},
					correctedDetails);
				var extractDiscards = function (ds) {
					return A2(
						$elm$core$List$concatMap,
						function (d) {
							var _v15 = d.bk;
							switch (_v15.$) {
								case 40:
									var discardData = _v15.a;
									return A2($elm$core$List$member, discardData.j.bt, putOnTopIds) ? _List_Nil : _List_fromArray(
										[
											$elm$core$Maybe$Just(discardData.j)
										]);
								case 39:
									var discardData = _v15.a;
									var known = $author$project$Main$detailCardList(d);
									return $elm$core$List$isEmpty(known) ? A2($elm$core$List$repeat, discardData.E, $elm$core$Maybe$Nothing) : A2($elm$core$List$map, $elm$core$Maybe$Just, known);
								default:
									return _List_Nil;
							}
						},
						ds);
				};
				var discardedFor = function (p) {
					return extractDiscards(
						A2(
							$elm$core$List$filter,
							function (d) {
								var _v14 = d.bk;
								switch (_v14.$) {
									case 40:
										var rec = _v14.a;
										return _Utils_eq(rec.f, p) && (!A2($elm$core$List$member, rec.j.bt, putOnTopIds));
									case 39:
										var rec = _v14.a;
										return _Utils_eq(rec.f, p);
									default:
										return false;
								}
							},
							correctedDetails));
				};
				var redCards = {
					bl: _List_Nil,
					aP: discardedFor(players.fS),
					ar: drawnFor(players.fS),
					bD: _List_Nil
				};
				var blueCards = {
					bl: _List_Nil,
					aP: discardedFor(players.eG),
					ar: drawnFor(players.eG),
					bD: _List_Nil
				};
				return A2(
					$elm$core$List$all,
					$elm$core$List$isEmpty,
					_List_fromArray(
						[redCards.aP, blueCards.aP, redCards.ar, blueCards.ar])) ? $elm$core$Maybe$Nothing : $elm$core$Maybe$Just(
					{a$: false, eG: blueCards, j: $elm$core$Maybe$Nothing, f: attacker.f, fS: redCards, cc: false});
			default:
				return $elm$core$Maybe$Nothing;
		}
	});
var $author$project$Main$currentPlayFor = F4(
	function (players, instances, attachments, group) {
		var _v0 = group.bk;
		if (_v0.$ === 28) {
			var card = _v0.a.j;
			var other = function (player) {
				return _Utils_eq(player, players.fS) ? players.eG : players.fS;
			};
			var movesEnergyAway = A2(
				$elm$core$List$member,
				2,
				$author$project$CardKnowledge$targetsOf(group));
			var holds = function (player) {
				return A2(
					$elm$core$List$any,
					function (iid) {
						return A2(
							$elm$core$List$any,
							function (a) {
								return _Utils_eq(a.bx, card.bx);
							},
							A2($author$project$Main$lookupAttachments, attachments, iid));
					},
					A2($author$project$Instances$instancesOf, instances, player));
			};
			var holder = $elm$core$List$head(
				A2(
					$elm$core$List$filter,
					holds,
					_List_fromArray(
						[players.fS, players.eG])));
			var discardedFrom = $elm$core$List$head(
				A2(
					$elm$core$List$filterMap,
					function (d) {
						var _v3 = d.bk;
						switch (_v3.$) {
							case 29:
								var r = _v3.a;
								return $elm$core$Maybe$Just(r.an.f);
							case 30:
								var r = _v3.a;
								return $elm$core$Maybe$Just(r.an.f);
							default:
								return $elm$core$Maybe$Nothing;
						}
					},
					group.eX));
			var attachedTo = $elm$core$List$head(
				A2(
					$elm$core$List$filterMap,
					function (d) {
						var _v2 = d.bk;
						if (_v2.$ === 13) {
							var r = _v2.a;
							return $elm$core$Maybe$Just(r.cE.f);
						} else {
							return $elm$core$Maybe$Nothing;
						}
					},
					group.eX));
			var owner = movesEnergyAway ? A2(
				$author$project$Main$orElseMaybe,
				discardedFrom,
				A2($elm$core$Maybe$map, other, attachedTo)) : A2(
				$author$project$Main$orElseMaybe,
				holder,
				A2($author$project$Main$orElseMaybe, attachedTo, discardedFrom));
			if (!owner.$) {
				var ownerPlayer = owner.a;
				return A2(
					$elm$core$Maybe$map,
					function (p) {
						return _Utils_update(
							p,
							{a$: true});
					},
					A2(
						$author$project$Main$currentPlayFromGroup,
						players,
						_Utils_update(
							group,
							{
								bk: $author$project$Action$PlayedTrainer(
									{j: card, f: ownerPlayer})
							})));
			} else {
				return A2($author$project$Main$currentPlayFromGroup, players, group);
			}
		} else {
			return A2($author$project$Main$currentPlayFromGroup, players, group);
		}
	});
var $elm$core$Dict$map = F2(
	function (func, dict) {
		if (dict.$ === -2) {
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
var $elm$core$Char$toLower = _Char_toLower;
var $elm$core$Char$toUpper = _Char_toUpper;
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
var $author$project$Main$prizesRemaining = F3(
	function (players, piles, player) {
		return _Utils_eq(player, players.fS) ? piles.bb : piles.ba;
	});
var $author$project$Main$visibleCards = F3(
	function (players, known, player) {
		var stadium = function () {
			var _v0 = known.ca;
			if (!_v0.$) {
				var st = _v0.a;
				return _Utils_eq(st.f, player) ? A2($elm$core$List$cons, st.j, st.aW) : _List_Nil;
			} else {
				return _List_Nil;
			}
		}();
		var pokemon = function (slot) {
			return A2(
				$elm$core$List$cons,
				slot.j,
				_Utils_ap(
					A2($author$project$Instances$preEvolutions, known.r, slot.aR),
					A2($author$project$Main$lookupAttachments, known.aw, slot.aR)));
		};
		var isRed = _Utils_eq(player, players.fS);
		var inPlay = _Utils_ap(
			A2(
				$elm$core$Maybe$withDefault,
				_List_Nil,
				A2(
					$elm$core$Maybe$map,
					$elm$core$List$singleton,
					A2($author$project$Instances$activeSlot, known.r, player))),
			A2($author$project$Instances$benchSlots, known.r, player));
		var hand = isRed ? known.O.fS : known.O.eG;
		var discard = isRed ? known.ay.fS : known.ay.eG;
		return _Utils_ap(
			A2($elm$core$List$concatMap, pokemon, inPlay),
			_Utils_ap(
				A2($elm$core$List$filterMap, $elm$core$Basics$identity, hand),
				_Utils_ap(discard, stadium)));
	});
var $author$project$Main$deckKnowledgeAt = F6(
	function (players, choices, replay, sectionIndex, groupIndex, player) {
		var isRed = _Utils_eq(player, players.fS);
		var countsOf = function (cards) {
			return A3(
				$elm$core$List$foldl,
				function (c) {
					return A2(
						$elm$core$Dict$update,
						$author$project$Odds$nameKey(c.bx),
						function (m) {
							return $elm$core$Maybe$Just(
								_Utils_Tuple2(
									c,
									1 + A2(
										$elm$core$Maybe$withDefault,
										0,
										A2($elm$core$Maybe$map, $elm$core$Tuple$second, m))));
						});
				},
				$elm$core$Dict$empty,
				cards);
		};
		var _v0 = A3(
			$elm$core$List$foldl,
			F2(
				function (_v1, _v2) {
					var entry = _v1.a;
					var following = _v1.b;
					var before = _v2.a;
					var best = _v2.b;
					var _v3 = A6(
						$author$project$Main$enrichStepAhead,
						A2(
							$elm$core$Maybe$map,
							function ($) {
								return $.bB;
							},
							following),
						players,
						entry.dN,
						A3($author$project$Main$groupChoicesFor, choices, entry.bd, entry.a7),
						before,
						entry.bB);
					var nextKnown = _v3.b;
					var seen = countsOf(
						A3($author$project$Main$visibleCards, players, nextKnown, player));
					return _Utils_Tuple2(
						nextKnown,
						A6(
							$elm$core$Dict$merge,
							$elm$core$Dict$insert,
							F3(
								function (_v4, a, b) {
									return A2(
										$elm$core$Dict$insert,
										$author$project$Odds$nameKey(a.a.bx),
										(_Utils_cmp(a.b, b.b) > -1) ? a : b);
								}),
							$elm$core$Dict$insert,
							seen,
							best,
							$elm$core$Dict$empty));
				}),
			_Utils_Tuple2($author$project$Main$emptyKnown, $elm$core$Dict$empty),
			$author$project$Main$withNext(
				A3($author$project$Main$collectAllGroups, replay, sectionIndex, groupIndex)));
		var finalKnown = _v0.a;
		var ever = _v0.b;
		var now = countsOf(
			A3($author$project$Main$visibleCards, players, finalKnown, player));
		var visibleNow = A2(
			$elm$core$Dict$map,
			F2(
				function (_v9, _v10) {
					var n = _v10.b;
					return n;
				}),
			now);
		var known = A2(
			$elm$core$List$filterMap,
			function (_v7) {
				var key = _v7.a;
				var _v8 = _v7.b;
				var card = _v8.a;
				var most = _v8.b;
				var back = most - A2(
					$elm$core$Maybe$withDefault,
					0,
					A2($elm$core$Dict$get, key, visibleNow));
				return (back > 0) ? $elm$core$Maybe$Just(
					_Utils_Tuple2(card, back)) : $elm$core$Maybe$Nothing;
			},
			$elm$core$Dict$toList(ever));
		return {
			cp: isRed ? finalKnown.F.a3 : finalKnown.F.a2,
			bY: known,
			fM: A3($author$project$Main$prizesRemaining, players, finalKnown.F, player),
			ef: A2(
				$elm$core$Dict$map,
				F2(
					function (_v5, _v6) {
						var card = _v6.a;
						return card;
					}),
				ever),
			et: visibleNow
		};
	});
var $elm$html$Html$div = _VirtualDom_node('div');
var $author$project$Main$enrichEverything = F3(
	function (players, choices, replay) {
		return $elm$core$List$reverse(
			A3(
				$elm$core$List$foldl,
				F2(
					function (_v0, _v1) {
						var entry = _v0.a;
						var following = _v0.b;
						var known = _v1.a;
						var acc = _v1.b;
						var _v2 = A6(
							$author$project$Main$enrichStepAhead,
							A2(
								$elm$core$Maybe$map,
								function ($) {
									return $.bB;
								},
								following),
							players,
							entry.dN,
							A3($author$project$Main$groupChoicesFor, choices, entry.bd, entry.a7),
							known,
							entry.bB);
						var enriched = _v2.a;
						var nextKnown = _v2.b;
						return _Utils_Tuple2(
							nextKnown,
							A2(
								$elm$core$List$cons,
								{dz: enriched, a7: entry.a7, bd: entry.bd},
								acc));
					}),
				_Utils_Tuple2($author$project$Main$emptyKnown, _List_Nil),
				$author$project$Main$withNext(
					A3(
						$author$project$Main$collectAllGroups,
						replay,
						$elm$core$List$length(replay.Z),
						0))).b);
	});
var $author$project$Main$prizeCardsFor = F3(
	function (player, state, players) {
		return _Utils_eq(player, players.fS) ? state.fS : state.eG;
	});
var $elm$virtual_dom$VirtualDom$style = _VirtualDom_style;
var $elm$html$Html$Attributes$style = $elm$virtual_dom$VirtualDom$style;
var $elm$virtual_dom$VirtualDom$text = _VirtualDom_text;
var $elm$html$Html$text = $elm$virtual_dom$VirtualDom$text;
var $elm$html$Html$a = _VirtualDom_node('a');
var $elm$virtual_dom$VirtualDom$attribute = F2(
	function (key, value) {
		return A2(
			_VirtualDom_attribute,
			_VirtualDom_noOnOrFormAction(key),
			_VirtualDom_noJavaScriptOrHtmlUri(value));
	});
var $elm$html$Html$Attributes$attribute = $elm$virtual_dom$VirtualDom$attribute;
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
var $author$project$Main$lookupConditions = F2(
	function (state, iid) {
		return A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2($elm$core$Dict$get, iid, state));
	});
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
						A2($elm$core$String$split, '_', card.bt)))));
	};
	return A2(
		$elm$core$List$sortBy,
		number,
		$author$project$Main$stadiumCards(st));
};
var $author$project$Main$boardImage = function (pieces) {
	var pokemonOf = function (slot) {
		return {
			gu: A2($author$project$Main$lookupAttachments, pieces.aw, slot.aR),
			j: slot.j,
			eO: A2($author$project$Main$lookupConditions, pieces.eO, slot.aR),
			gJ: A2(
				$elm$core$Maybe$withDefault,
				0,
				A2($elm$core$Dict$get, slot.aR, pieces.gJ)),
			cQ: A2($author$project$Instances$preEvolutions, pieces.r, slot.aR)
		};
	};
	var sideOf = F5(
		function (player, hand, deckCount, discardCount, prizes) {
			return {
				di: A2(
					$elm$core$Maybe$map,
					pokemonOf,
					A2($author$project$Instances$activeSlot, pieces.r, player)),
				cK: A2(
					$elm$core$List$map,
					pokemonOf,
					A2($author$project$Instances$benchSlots, pieces.r, player)),
				eT: deckCount,
				eY: discardCount,
				bs: $elm$core$List$length(
					A2(
						$elm$core$List$filter,
						function (c) {
							return _Utils_eq(c, $elm$core$Maybe$Nothing);
						},
						hand)),
				cT: A2(
					$elm$core$List$sortBy,
					function (card) {
						return _Utils_Tuple2(
							pieces.dP(card),
							$author$project$Main$cardIdOrder(card.bt));
					},
					A2($elm$core$List$filterMap, $elm$core$Basics$identity, hand)),
				f: player,
				fM: prizes
			};
		});
	var players = pieces.y;
	return {
		c_: A5(sideOf, players.eG, pieces.O.eG, pieces.F.a2, pieces.F.bp, pieces.F.ba),
		c1: A5(sideOf, players.fS, pieces.O.fS, pieces.F.a3, pieces.F.bq, pieces.F.bb),
		en: A2(
			$elm$core$Maybe$map,
			function (st) {
				return {
					gC: $author$project$Main$stadiumCardsInOrder(st),
					f: st.f
				};
			},
			pieces.en),
		f7: pieces.f7,
		ge: pieces.ge
	};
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
var $author$project$Main$cachedImageUrlFor = F2(
	function (cache, card) {
		var _v0 = A2(
			$elm$core$Maybe$andThen,
			function ($) {
				return $.ae;
			},
			A2($elm$core$Dict$get, card.bt, cache));
		if (!_v0.$) {
			var url = _v0.a;
			return $elm$core$Maybe$Just(url);
		} else {
			return $elm$core$List$head(
				A2(
					$elm$core$List$filterMap,
					function (data) {
						return _Utils_eq(
							data.bx,
							$elm$core$Maybe$Just(card.bx)) ? data.ae : $elm$core$Maybe$Nothing;
					},
					$elm$core$Dict$values(cache)));
		}
	});
var $author$project$Main$cachedImageUrl = F2(
	function (cache, card) {
		return A2(
			$author$project$Main$orElseMaybe,
			$author$project$Main$basicEnergyImageUrl(card.bx),
			A2($author$project$Main$cachedImageUrlFor, cache, card));
	});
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
var $author$project$Main$thumbnail = function (url) {
	return A2(
		$elm$core$Maybe$withDefault,
		url,
		$author$project$CardSource$smallPictureUrl(url));
};
var $author$project$Main$cachedThumbUrl = F3(
	function (_v0, cache, card) {
		return A2(
			$elm$core$Maybe$map,
			$author$project$Main$thumbnail,
			A2($author$project$Main$cachedImageUrl, cache, card));
	});
var $author$project$BoardImage$cards = function (board) {
	var ofPokemon = function (p) {
		return A2(
			$elm$core$List$cons,
			p.j,
			_Utils_ap(p.cQ, p.gu));
	};
	var ofSide = function (s) {
		return _Utils_ap(
			A2(
				$elm$core$List$concatMap,
				ofPokemon,
				_Utils_ap(
					A2(
						$elm$core$List$filterMap,
						$elm$core$Basics$identity,
						_List_fromArray(
							[s.di])),
					s.cK)),
			s.cT);
	};
	return $elm$core$List$reverse(
		A3(
			$elm$core$List$foldl,
			F2(
				function (card, _v0) {
					var seen = _v0.a;
					var acc = _v0.b;
					return A2($elm$core$Dict$member, card.bt, seen) ? _Utils_Tuple2(seen, acc) : _Utils_Tuple2(
						A3($elm$core$Dict$insert, card.bt, 0, seen),
						A2($elm$core$List$cons, card, acc));
				}),
			_Utils_Tuple2($elm$core$Dict$empty, _List_Nil),
			_Utils_ap(
				ofSide(board.c_),
				_Utils_ap(
					ofSide(board.c1),
					A2(
						$elm$core$Maybe$withDefault,
						_List_Nil,
						A2(
							$elm$core$Maybe$map,
							function ($) {
								return $.gC;
							},
							board.en))))).b);
};
var $author$project$Main$kindOfCategory = F2(
	function (maybeCategory, card) {
		var byName = A2(
			$elm$core$String$contains,
			'energy',
			$elm$core$String$toLower(card.bx)) ? 2 : 0;
		if (!maybeCategory.$) {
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
var $author$project$Main$discardKind = F2(
	function (cache, card) {
		return A2(
			$author$project$Main$kindOfCategory,
			A2(
				$elm$core$Maybe$andThen,
				function ($) {
					return $.eK;
				},
				A2($elm$core$Dict$get, card.bt, cache)),
			card);
	});
var $elm$html$Html$Attributes$stringProperty = F2(
	function (key, string) {
		return A2(
			_VirtualDom_property,
			key,
			$elm$json$Json$Encode$string(string));
	});
var $elm$html$Html$Attributes$download = function (fileName) {
	return A2($elm$html$Html$Attributes$stringProperty, 'download', fileName);
};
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
var $elm$html$Html$Attributes$href = function (url) {
	return A2(
		$elm$html$Html$Attributes$stringProperty,
		'href',
		_VirtualDom_noJavaScriptUri(url));
};
var $elm$virtual_dom$VirtualDom$node = function (tag) {
	return _VirtualDom_node(
		_VirtualDom_noScript(tag));
};
var $elm$html$Html$node = $elm$virtual_dom$VirtualDom$node;
var $elm$virtual_dom$VirtualDom$Normal = function (a) {
	return {$: 0, a: a};
};
var $elm$virtual_dom$VirtualDom$on = _VirtualDom_on;
var $elm$html$Html$Events$on = F2(
	function (event, decoder) {
		return A2(
			$elm$virtual_dom$VirtualDom$on,
			event,
			$elm$virtual_dom$VirtualDom$Normal(decoder));
	});
var $elm$html$Html$Events$onClick = function (msg) {
	return A2(
		$elm$html$Html$Events$on,
		'click',
		$elm$json$Json$Decode$succeed(msg));
};
var $author$project$BoardImage$El = F3(
	function (a, b, c) {
		return {$: 0, a: a, b: b, c: c};
	});
var $author$project$BoardImage$colors = {eE: '#2a4d8f', cJ: '#9bb7e8', eG: '#4a90e2', eH: '#2a5a9a', cM: '#8fa6b5', gB: '#33495a', gJ: '#d64545', eR: '#0e1519', aO: '#9fb3c0', fG: '#243746', fS: '#e5484d', fT: '#8a2f33', f9: '#1d2b36', ga: '#2c4050', gd: '#eef3f6'};
var $author$project$BoardImage$Txt = function (a) {
	return {$: 1, a: a};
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
					$author$project$BoardImage$num(style.H)),
					_Utils_Tuple2(
					'font-weight',
					style.ah ? 'bold' : 'normal'),
					_Utils_Tuple2('fill', style.ak),
					_Utils_Tuple2('text-anchor', style.aD)
				]),
			_List_fromArray(
				[
					$author$project$BoardImage$Txt(content)
				]));
	});
var $author$project$BoardImage$plain = {aD: 'start', ah: false, ak: $author$project$BoardImage$colors.gd, H: 14};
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
var $elm$core$Basics$round = _Basics_round;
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
					_Utils_Tuple2('stroke', $author$project$BoardImage$colors.cM),
					_Utils_Tuple2('stroke-width', '1.5')
				]));
		var _v0 = A2($elm$core$Dict$get, card.bt, ctx.bW);
		if (!_v0.$) {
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
										{aD: 'middle', ah: true, H: size}),
									line);
							}),
						A3(
							$author$project$BoardImage$wrap,
							$elm$core$Basics$floor(w / (size * 0.55)),
							4,
							card.bx)),
					_List_fromArray(
						[edge])));
		}
	});
var $author$project$BoardImage$height = 1100;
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
						_Utils_Tuple2('fill', $author$project$BoardImage$colors.eR),
						_Utils_Tuple2('stroke', $author$project$BoardImage$colors.cM),
						_Utils_Tuple2('stroke-width', '1.5')
					])),
				A4(
				$author$project$BoardImage$label,
				cx,
				cy + 5,
				_Utils_update(
					$author$project$BoardImage$plain,
					{aD: 'middle', ah: true, H: 14}),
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
									_Utils_Tuple2('stroke', $author$project$BoardImage$colors.cM),
									_Utils_Tuple2('stroke-width', '1.5')
								])),
							A4(
							$author$project$BoardImage$label,
							px + (w / 2),
							(y + (h / 2)) + 5,
							_Utils_update(
								$author$project$BoardImage$plain,
								{aD: 'middle', ah: true, H: 13}),
							caption)
						]),
					A3(
						$author$project$BoardImage$countBadge,
						(px + w) - 4,
						y + 4,
						$elm$core$String$fromInt(count)));
			});
		return _Utils_ap(
			A3(pile, 0, 'Prizes', side.fM),
			_Utils_ap(
				A3(pile, 1, 'Deck', side.eT),
				A3(pile, 2, 'Discard', side.eY)));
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
						_Utils_Tuple2('stroke', $author$project$BoardImage$colors.ga),
						_Utils_Tuple2('stroke-width', '1.5'),
						_Utils_Tuple2('stroke-dasharray', '6 5')
					])),
				A4(
				$author$project$BoardImage$label,
				x + (w / 2),
				(y + (h / 2)) + 4,
				_Utils_update(
					$author$project$BoardImage$plain,
					{aD: 'middle', ak: $author$project$BoardImage$colors.aO, H: 12}),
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
						_Utils_Tuple2('fill', $author$project$BoardImage$colors.eE),
						_Utils_Tuple2('stroke', $author$project$BoardImage$colors.cJ),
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
						_Utils_Tuple2('stroke', $author$project$BoardImage$colors.cJ),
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
						_Utils_Tuple2('stroke', $author$project$BoardImage$colors.cJ),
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
		return $.bt;
	});
var $author$project$BoardImage$hand = F4(
	function (ctx, x, y, side) {
		var w = 78;
		var known = $elm$core$List$length(side.cT);
		var title = 'Hand ' + ($elm$core$String$fromInt(known + side.bs) + (((side.bs > 0) && (known > 0)) ? (' (' + ($elm$core$String$fromInt(known) + ' known)')) : ((side.bs > 0) ? ' (hidden)' : '')));
		var h = 109;
		var groups = $author$project$BoardImage$groupCards(side.cT);
		var slots = $elm$core$List$length(groups) + ((side.bs > 0) ? 1 : 0);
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
					{ah: true, H: 13}),
				title),
			_Utils_ap(
				$elm$core$List$concat(
					A2($elm$core$List$indexedMap, group, groups)),
				(side.bs > 0) ? _Utils_ap(
					A4($author$project$BoardImage$cardBack, hiddenX, y, w, h),
					A3(badge, (hiddenX + w) - 6, y + 6, side.bs)) : _List_Nil));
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
								{aD: 'middle', ah: true, H: 11}),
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
var $elm$core$String$fromChar = function (_char) {
	return A2($elm$core$String$cons, _char, '');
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
		var kind = $author$project$BoardImage$energyType(card.bx);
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
			if (!kind.$) {
				var t = kind.a;
				var _v2 = A2($elm$core$Dict$get, 'icon:' + t, ctx.bW);
				if (!_v2.$) {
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
				var _v3 = A2($elm$core$Dict$get, card.bt, ctx.bW);
				if (!_v3.$) {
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
								{aD: 'middle', ah: true, ak: '#4a5568', H: 9}),
							$author$project$BoardImage$initials(card.bx))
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
		var _v0 = A2($elm$core$Dict$get, card.bt, ctx.bW);
		if (!_v0.$) {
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
						{aD: 'middle', ah: true, ak: '#4a5568', H: 11}),
					$author$project$BoardImage$initials(card.bx))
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
				$elm$core$String$toLower(card.bx));
		};
		var tools = A2(
			$elm$core$List$filter,
			A2($elm$core$Basics$composeL, $elm$core$Basics$not, isEnergy),
			p.gu);
		var toolTiles = $elm$core$List$concat(
			A2(
				$elm$core$List$indexedMap,
				F2(
					function (i, card) {
						return A4($author$project$BoardImage$toolTile, ctx, x - 10, (y + (h * 0.25)) + (i * 32), card);
					}),
				tools));
		var from = $elm$core$List$isEmpty(p.cQ) ? _List_Nil : _List_fromArray(
			[
				A4(
				$author$project$BoardImage$label,
				x,
				(y + h) + 44,
				_Utils_update(
					$author$project$BoardImage$plain,
					{ak: $author$project$BoardImage$colors.aO, H: 10}),
				A2(
					$author$project$BoardImage$truncate,
					$elm$core$Basics$floor(w / 5.6),
					'← ' + A2(
						$elm$core$String$join,
						', ',
						A2(
							$elm$core$List$map,
							function ($) {
								return $.bx;
							},
							p.cQ))))
			]);
		var energies = A2(
			$author$project$BoardImage$groupCardsBy,
			function ($) {
				return $.bx;
			},
			A2(
				$elm$core$List$sortBy,
				function (c) {
					return _Utils_Tuple2(
						(!_Utils_eq(
							$author$project$BoardImage$energyType(c.bx),
							$elm$core$Maybe$Nothing)) ? 0 : 1,
						c.bx);
				},
				A2($elm$core$List$filter, isEnergy, p.gu)));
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
		var damage = (p.gJ > 0) ? A5(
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
					$elm$core$String$fromInt(p.gJ))
				])) : _List_Nil;
		var conditions = $elm$core$List$concat(
			A2(
				$elm$core$List$indexedMap,
				F2(
					function (i, c) {
						return A3($author$project$BoardImage$conditionToken, ((x + w) - 18) - (i * 32), counterY + 36, c);
					}),
				p.eO));
		return _Utils_ap(
			A7($author$project$BoardImage$cardFace, ctx, x, y, w, h, p.j, '#3a5a4a'),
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
										{ah: true, H: 12}),
									A2(
										$author$project$BoardImage$truncate,
										$elm$core$Basics$floor(w / 6.4),
										p.j.bx)),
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
				$elm$core$List$length(s.cK)));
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
						_Utils_Tuple2('fill', $author$project$BoardImage$colors.fG),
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
						A2($author$project$BoardImage$truncate, 28, s.f))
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
									{ak: $author$project$BoardImage$colors.aO, H: 12}),
								'Active')
							]),
						_Utils_ap(
							function () {
								var _v0 = s.di;
								if (!_v0.$) {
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
											{ak: $author$project$BoardImage$colors.aO, H: 12}),
										'Bench')
									]),
								$elm$core$List$concat(
									A2($elm$core$List$indexedMap, benchSlot, s.cK)))))))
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
	if (node.$ === 1) {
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
		var ctx = {bW: images};
		var stadium = A2(
			$elm$core$List$cons,
			A4(
				$author$project$BoardImage$label,
				68,
				midY + 14,
				_Utils_update(
					$author$project$BoardImage$plain,
					{ak: $author$project$BoardImage$colors.aO, H: 12}),
				'Stadium'),
			function () {
				var _v0 = board.en;
				if (!_v0.$) {
					var st = _v0.a;
					var textX = (68 + ($elm$core$List$length(st.gC) * 78)) + 6;
					return _Utils_ap(
						$elm$core$List$concat(
							A2(
								$elm$core$List$indexedMap,
								F2(
									function (i, card) {
										return A7($author$project$BoardImage$cardFace, ctx, 68 + (i * 78), midY + 20, 70, 98, card, '#5a4a3a');
									}),
								st.gC)),
						_List_fromArray(
							[
								A4(
								$author$project$BoardImage$label,
								textX,
								midY + 52,
								_Utils_update(
									$author$project$BoardImage$plain,
									{ah: true, H: 16}),
								A2(
									$elm$core$Maybe$withDefault,
									'',
									A2(
										$elm$core$Maybe$map,
										function ($) {
											return $.bx;
										},
										$elm$core$List$head(st.gC)))),
								A4(
								$author$project$BoardImage$label,
								textX,
								midY + 74,
								_Utils_update(
									$author$project$BoardImage$plain,
									{ak: $author$project$BoardImage$colors.aO, H: 12}),
								'played by ' + st.f)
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
								{ak: $author$project$BoardImage$colors.aO, H: 13}),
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
									_Utils_Tuple2('fill', $author$project$BoardImage$colors.f9)
								])),
							A4(
							$author$project$BoardImage$label,
							24,
							32,
							_Utils_update(
								$author$project$BoardImage$plain,
								{ah: true, H: 20}),
							board.ge),
							A4(
							$author$project$BoardImage$label,
							24,
							56,
							_Utils_update(
								$author$project$BoardImage$plain,
								{ak: $author$project$BoardImage$colors.aO, H: 15}),
							A2(
								$author$project$BoardImage$truncate,
								150,
								$author$project$BoardImage$withoutIds(board.f7)))
						]),
					_Utils_ap(
						A5($author$project$BoardImage$sideView, ctx, topY, $author$project$BoardImage$colors.fS, true, board.c_),
						_Utils_ap(
							stadium,
							_Utils_ap(
								A3(pileGroup, midY + 10, $author$project$BoardImage$colors.fT, board.c_),
								_Utils_ap(
									A3(pileGroup, midY + 66, $author$project$BoardImage$colors.eH, board.c1),
									A5($author$project$BoardImage$sideView, ctx, midY + 134, $author$project$BoardImage$colors.eG, false, board.c1))))))));
	});
var $elm$virtual_dom$VirtualDom$MayStopPropagation = function (a) {
	return {$: 1, a: a};
};
var $elm$html$Html$Events$stopPropagationOn = F2(
	function (event, decoder) {
		return A2(
			$elm$virtual_dom$VirtualDom$on,
			event,
			$elm$virtual_dom$VirtualDom$MayStopPropagation(decoder));
	});
var $author$project$Main$viewBoardImage = F5(
	function (replay, si, gi, cache, ctx) {
		var _v0 = replay.y;
		if (_v0.$ === 1) {
			return $elm$html$Html$text('');
		} else {
			var players = _v0.a;
			var groups = A5($author$project$Main$collectAndCorrectGroups, players, ctx.h, replay, si, gi);
			var board = $author$project$Main$boardImage(
				{
					aw: A2($author$project$Main$computeAttachments, players, groups),
					eO: A2($author$project$Main$computeConditions, players, groups),
					gJ: A2($author$project$Main$computeDamage, players, groups),
					O: A2($author$project$Main$computeHand, players, groups),
					r: A2($author$project$Main$computeInstances, players, groups),
					dP: $author$project$Main$discardKind(cache),
					F: A2($author$project$Main$computePiles, players, groups),
					y: players,
					en: A2($author$project$Main$computeStadium, players, groups),
					f7: A2(
						$elm$core$Maybe$withDefault,
						'',
						A2(
							$elm$core$Maybe$map,
							function ($) {
								return $.bB;
							},
							A4($author$project$Main$currentGroupFrom, replay, si, gi, groups))),
					ge: 'Debug board  ·  step ' + ($elm$core$String$fromInt(si) + ('.' + $elm$core$String$fromInt(gi)))
				});
			var images = $elm$core$Dict$fromList(
				_Utils_ap(
					A2(
						$elm$core$List$filterMap,
						function (kind) {
							return A2(
								$elm$core$Maybe$map,
								$elm$core$Tuple$pair('icon:' + kind),
								$author$project$CardSource$energyIconUrl(
									_Utils_ap(
										$elm$core$String$toUpper(
											A2($elm$core$String$left, 1, kind)),
										A2($elm$core$String$dropLeft, 1, kind))));
						},
						$author$project$BoardImage$energyTypes),
					A2(
						$elm$core$List$filterMap,
						function (card) {
							return A2(
								$elm$core$Maybe$map,
								$elm$core$Tuple$pair(card.bt),
								A3($author$project$Main$cachedThumbUrl, 0, cache, card));
						},
						$author$project$BoardImage$cards(board))));
			var svg = A2($author$project$BoardImage$render, images, board);
			return A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						$elm$html$Html$Events$onClick($author$project$Main$CloseCard),
						A2($elm$html$Html$Attributes$style, 'position', 'fixed'),
						A2($elm$html$Html$Attributes$style, 'inset', '0'),
						A2($elm$html$Html$Attributes$style, 'background', 'rgba(0,0,0,0.7)'),
						A2($elm$html$Html$Attributes$style, 'display', 'flex'),
						A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
						A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
						A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
						A2($elm$html$Html$Attributes$style, 'gap', '0.5rem'),
						A2($elm$html$Html$Attributes$style, 'z-index', '1000'),
						A2($elm$html$Html$Attributes$style, 'cursor', 'pointer')
					]),
				_List_fromArray(
					[
						A2(
						$elm$html$Html$a,
						_List_fromArray(
							[
								$elm$html$Html$Attributes$href(
								'data:image/svg+xml;charset=utf-8,' + $elm$url$Url$percentEncode(svg)),
								$elm$html$Html$Attributes$download(
								'board-' + ($elm$core$String$fromInt(si) + ('-' + ($elm$core$String$fromInt(gi) + '.svg')))),
								A2(
								$elm$html$Html$Events$stopPropagationOn,
								'click',
								$elm$json$Json$Decode$succeed(
									_Utils_Tuple2($author$project$Main$NoOp, true))),
								A2($elm$html$Html$Attributes$style, 'color', 'white'),
								A2($elm$html$Html$Attributes$style, 'font-size', '0.85rem')
							]),
						_List_fromArray(
							[
								$elm$html$Html$text('Download SVG')
							])),
						A3(
						$elm$html$Html$node,
						'svg-markup',
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$attribute, 'markup', svg),
								A2(
								$elm$html$Html$Events$stopPropagationOn,
								'click',
								$elm$json$Json$Decode$succeed(
									_Utils_Tuple2($author$project$Main$NoOp, true))),
								A2($elm$html$Html$Attributes$style, 'display', 'block'),
								A2($elm$html$Html$Attributes$style, 'overflow', 'auto'),
								A2($elm$html$Html$Attributes$style, 'max-width', '96vw'),
								A2($elm$html$Html$Attributes$style, 'max-height', '92vh'),
								A2($elm$html$Html$Attributes$style, 'cursor', 'default')
							]),
						_List_Nil)
					]));
		}
	});
var $author$project$Main$cachedCardData = F2(
	function (cache, card) {
		var byName = $elm$core$List$head(
			A2(
				$elm$core$List$filter,
				function (data) {
					return _Utils_eq(
						data.bx,
						$elm$core$Maybe$Just(card.bx));
				},
				$elm$core$Dict$values(cache)));
		return A2(
			$elm$core$Maybe$map,
			function (data) {
				return _Utils_update(
					data,
					{
						ae: A2(
							$author$project$Main$orElseMaybe,
							data.ae,
							A2($author$project$Main$cachedImageUrl, cache, card))
					});
			},
			A2(
				$author$project$Main$orElseMaybe,
				$author$project$Main$basicEnergyCardData(card.bx),
				A2(
					$author$project$Main$orElseMaybe,
					byName,
					A2($elm$core$Dict$get, card.bt, cache))));
	});
var $elm$html$Html$Attributes$class = $elm$html$Html$Attributes$stringProperty('className');
var $elm$html$Html$img = _VirtualDom_node('img');
var $elm$html$Html$Attributes$src = function (url) {
	return A2(
		$elm$html$Html$Attributes$stringProperty,
		'src',
		_VirtualDom_noJavaScriptOrHtmlUri(url));
};
var $elm$html$Html$Attributes$alt = $elm$html$Html$Attributes$stringProperty('alt');
var $author$project$Main$localizedView = function (data) {
	var _v0 = data.b_;
	if (!_v0.$) {
		var text = _v0.a;
		return _Utils_update(
			data,
			{
				ev: text.ev,
				eC: text.eC,
				bx: $elm$core$Maybe$Just(text.bx),
				c: text.c
			});
	} else {
		return data;
	}
};
var $elm$html$Html$p = _VirtualDom_node('p');
var $elm$html$Html$span = _VirtualDom_node('span');
var $elm$html$Html$Attributes$title = $elm$html$Html$Attributes$stringProperty('title');
var $author$project$Main$viewEnergyIcon = F3(
	function (size, title, icon) {
		return A2(
			$elm$html$Html$img,
			_List_fromArray(
				[
					$elm$html$Html$Attributes$src(icon),
					$elm$html$Html$Attributes$alt(title),
					$elm$html$Html$Attributes$title(title),
					A2(
					$elm$html$Html$Attributes$style,
					'width',
					$elm$core$String$fromInt(size) + 'px'),
					A2(
					$elm$html$Html$Attributes$style,
					'height',
					$elm$core$String$fromInt(size) + 'px'),
					A2($elm$html$Html$Attributes$style, 'vertical-align', 'middle'),
					A2($elm$html$Html$Attributes$style, 'flex-shrink', '0')
				]),
			_List_Nil);
	});
var $author$project$Main$viewEnergyCost = function (energyType) {
	var _v0 = $author$project$CardSource$energyIconUrl(energyType);
	if (!_v0.$) {
		var icon = _v0.a;
		return A3($author$project$Main$viewEnergyIcon, 20, energyType, icon);
	} else {
		return A2(
			$elm$html$Html$span,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'font-size', '0.72em'),
					A2($elm$html$Html$Attributes$style, 'font-weight', '600'),
					A2($elm$html$Html$Attributes$style, 'background', '#e2e8f0'),
					A2($elm$html$Html$Attributes$style, 'color', '#4a5568'),
					A2($elm$html$Html$Attributes$style, 'padding', '0.15em 0.4em'),
					A2($elm$html$Html$Attributes$style, 'border-radius', '999px'),
					A2($elm$html$Html$Attributes$style, 'white-space', 'nowrap')
				]),
			_List_fromArray(
				[
					$elm$html$Html$text(energyType)
				]));
	}
};
var $author$project$Main$viewEnergyCostSized = F2(
	function (size, energyType) {
		var _v0 = $author$project$CardSource$energyIconUrl(energyType);
		if (!_v0.$) {
			var icon = _v0.a;
			return A3($author$project$Main$viewEnergyIcon, size, energyType, icon);
		} else {
			return $elm$html$Html$text(energyType);
		}
	});
var $author$project$Main$viewRichText = function (text_) {
	var _v0 = A2($elm$core$String$split, '{', text_);
	if (!_v0.b) {
		return _List_Nil;
	} else {
		var first = _v0.a;
		var rest = _v0.b;
		return A2(
			$elm$core$List$cons,
			$elm$html$Html$text(first),
			A2(
				$elm$core$List$concatMap,
				function (piece) {
					var _v1 = A2($elm$core$String$split, '}', piece);
					if (_v1.b && _v1.b.b) {
						var token = _v1.a;
						var _v2 = _v1.b;
						var after = _v2.a;
						var more = _v2.b;
						var afterText = A2(
							$elm$core$String$join,
							'}',
							A2($elm$core$List$cons, after, more));
						var _v3 = $author$project$CardSource$energyIconUrl(token);
						if (!_v3.$) {
							var icon = _v3.a;
							return _List_fromArray(
								[
									A2(
									$elm$html$Html$img,
									_List_fromArray(
										[
											$elm$html$Html$Attributes$src(icon),
											$elm$html$Html$Attributes$alt(token),
											A2($elm$html$Html$Attributes$style, 'height', '1.15em'),
											A2($elm$html$Html$Attributes$style, 'width', '1.15em'),
											A2($elm$html$Html$Attributes$style, 'vertical-align', '-0.2em'),
											A2($elm$html$Html$Attributes$style, 'margin', '0 0.05em')
										]),
									_List_Nil),
									$elm$html$Html$text(afterText)
								]);
						} else {
							return _List_fromArray(
								[
									$elm$html$Html$text(
									_Utils_ap(token, afterText))
								]);
						}
					} else {
						return _List_fromArray(
							[
								$elm$html$Html$text('{' + piece)
							]);
					}
				},
				rest));
	}
};
var $author$project$Main$viewCardInfo = F2(
	function (maxHeight, shownData) {
		var panel = _List_fromArray(
			[
				A2($elm$html$Html$Attributes$style, 'background', 'white'),
				A2($elm$html$Html$Attributes$style, 'color', '#2d3748'),
				A2($elm$html$Html$Attributes$style, 'border-radius', '10px'),
				A2($elm$html$Html$Attributes$style, 'padding', '1rem 1.1rem'),
				A2($elm$html$Html$Attributes$style, 'width', 'min(90vw, 26rem)'),
				A2($elm$html$Html$Attributes$style, 'max-height', maxHeight),
				A2($elm$html$Html$Attributes$style, 'overflow-y', 'auto'),
				A2($elm$html$Html$Attributes$style, 'box-shadow', '0 8px 32px rgba(0,0,0,0.5)'),
				A2($elm$html$Html$Attributes$style, 'cursor', 'default'),
				A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box'),
				A2(
				$elm$html$Html$Events$stopPropagationOn,
				'click',
				$elm$json$Json$Decode$succeed(
					_Utils_Tuple2($author$project$Main$NoOp, true)))
			]);
		var matchupText = F2(
			function (label, matchup) {
				return A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'flex-wrap', 'wrap'),
							A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
							A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
							A2($elm$html$Html$Attributes$style, 'gap', '0.1rem 0.3rem'),
							A2($elm$html$Html$Attributes$style, 'font-size', '0.8rem')
						]),
					_List_fromArray(
						[
							A2(
							$elm$html$Html$span,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'color', '#718096'),
									A2($elm$html$Html$Attributes$style, 'text-transform', 'uppercase'),
									A2($elm$html$Html$Attributes$style, 'font-size', '0.6rem'),
									A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
									A2($elm$html$Html$Attributes$style, 'letter-spacing', '0.03em')
								]),
							_List_fromArray(
								[
									$elm$html$Html$text(label)
								])),
							function () {
							if (!matchup.$) {
								var m = matchup.a;
								return A2(
									$elm$html$Html$span,
									_List_fromArray(
										[
											A2($elm$html$Html$Attributes$style, 'display', 'inline-flex'),
											A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
											A2($elm$html$Html$Attributes$style, 'gap', '0.2rem'),
											A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
											A2($elm$html$Html$Attributes$style, 'white-space', 'nowrap')
										]),
									_List_fromArray(
										[
											A2($author$project$Main$viewEnergyCostSized, 18, m.gR),
											$elm$html$Html$text(m.hE)
										]));
							} else {
								return $elm$html$Html$text('');
							}
						}()
						]));
			});
		var footer = function (stats) {
			return A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'display', 'grid'),
						A2($elm$html$Html$Attributes$style, 'grid-template-columns', 'repeat(3, minmax(0, 1fr))'),
						A2($elm$html$Html$Attributes$style, 'gap', '0.4rem 0.5rem'),
						A2($elm$html$Html$Attributes$style, 'border-top', '1px solid #e2e8f0'),
						A2($elm$html$Html$Attributes$style, 'padding-top', '0.6rem'),
						A2($elm$html$Html$Attributes$style, 'margin-top', '0.2rem')
					]),
				_List_fromArray(
					[
						A2(matchupText, 'Weakness', stats.gj),
						A2(matchupText, 'Resistance', stats.fZ),
						A2(
						$elm$html$Html$div,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'display', 'flex'),
								A2($elm$html$Html$Attributes$style, 'flex-wrap', 'wrap'),
								A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
								A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
								A2($elm$html$Html$Attributes$style, 'gap', '0.1rem 0.3rem'),
								A2($elm$html$Html$Attributes$style, 'font-size', '0.8rem')
							]),
						_List_fromArray(
							[
								A2(
								$elm$html$Html$span,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'color', '#718096'),
										A2($elm$html$Html$Attributes$style, 'text-transform', 'uppercase'),
										A2($elm$html$Html$Attributes$style, 'font-size', '0.6rem'),
										A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
										A2($elm$html$Html$Attributes$style, 'letter-spacing', '0.03em')
									]),
								_List_fromArray(
									[
										$elm$html$Html$text('Retreat')
									])),
								$elm$core$List$isEmpty(stats.c2) ? $elm$html$Html$text('') : A2(
								$elm$html$Html$span,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'display', 'inline-flex'),
										A2($elm$html$Html$Attributes$style, 'gap', '2px')
									]),
								A2(
									$elm$core$List$map,
									$author$project$Main$viewEnergyCostSized(18),
									stats.c2))
							]))
					]));
		};
		var energyIcons = F2(
			function (size, types) {
				return A2(
					$elm$core$List$map,
					function (t) {
						return A2($author$project$Main$viewEnergyCostSized, size, t);
					},
					types);
			});
		var description = function (effect) {
			return $elm$core$String$isEmpty(effect) ? $elm$html$Html$text('') : A2(
				$elm$html$Html$p,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'margin', '0.4rem 0 0 0'),
						A2($elm$html$Html$Attributes$style, 'font-size', '0.85rem'),
						A2($elm$html$Html$Attributes$style, 'line-height', '1.5'),
						A2($elm$html$Html$Attributes$style, 'color', '#4a5568')
					]),
				$author$project$Main$viewRichText(effect));
		};
		var data = $author$project$Main$localizedView(shownData);
		var block = function (children) {
			return A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'background', '#f7fafc'),
						A2($elm$html$Html$Attributes$style, 'border', '1px solid #e2e8f0'),
						A2($elm$html$Html$Attributes$style, 'border-radius', '8px'),
						A2($elm$html$Html$Attributes$style, 'padding', '0.6rem 0.75rem'),
						A2($elm$html$Html$Attributes$style, 'margin-bottom', '0.55rem')
					]),
				children);
		};
		var badgeLabel = function (subtype) {
			switch (subtype) {
				case 'Basic Stage':
					return 'Basic';
				case 'Tool':
					return 'Pokémon Tool';
				default:
					return subtype;
			}
		};
		var badgeColour = function (label) {
			switch (label) {
				case 'Item':
					return '#1b6ac9';
				case 'Supporter':
					return '#e8651b';
				case 'Stadium':
					return '#2f9e3f';
				case 'Pokémon Tool':
					return '#5b3fb0';
				case 'ACE SPEC':
					return '#d6247f';
				default:
					return '#4a5058';
			}
		};
		var stageBadge = function (label) {
			return A2(
				$elm$html$Html$span,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'font-size', '0.8rem'),
						A2($elm$html$Html$Attributes$style, 'font-weight', '800'),
						A2($elm$html$Html$Attributes$style, 'font-style', 'italic'),
						A2($elm$html$Html$Attributes$style, 'padding', '0.1rem 0.6rem'),
						A2($elm$html$Html$Attributes$style, 'border-radius', '4px'),
						A2($elm$html$Html$Attributes$style, 'background', 'linear-gradient(#f4f6f8, #cdd3da)'),
						A2($elm$html$Html$Attributes$style, 'border', '1px solid #b8c0c9'),
						A2(
						$elm$html$Html$Attributes$style,
						'color',
						badgeColour(label))
					]),
				_List_fromArray(
					[
						$elm$html$Html$text(label)
					]));
		};
		var header = A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'margin-bottom', '0.8rem')
				]),
			_List_fromArray(
				[
					A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
							A2($elm$html$Html$Attributes$style, 'justify-content', 'space-between'),
							A2($elm$html$Html$Attributes$style, 'gap', '0.6rem')
						]),
					_List_fromArray(
						[
							A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'display', 'flex'),
									A2($elm$html$Html$Attributes$style, 'flex-wrap', 'wrap'),
									A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
									A2($elm$html$Html$Attributes$style, 'gap', '0.35rem')
								]),
							A2(
								$elm$core$List$map,
								A2($elm$core$Basics$composeR, badgeLabel, stageBadge),
								A2(
									$elm$core$List$filter,
									function (t) {
										return $elm$core$String$toLower(t) !== 'trainer-owned';
									},
									data.f8))),
							function () {
							var _v2 = A2($elm$core$List$member, 'Basic Energy', data.f8) ? $elm$core$Maybe$Nothing : data.fU;
							if (!_v2.$) {
								var mark = _v2.a;
								return A2(
									$elm$html$Html$span,
									_List_fromArray(
										[
											$elm$html$Html$Attributes$title('Regulation mark ' + mark),
											A2($elm$html$Html$Attributes$style, 'display', 'inline-flex'),
											A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
											A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
											A2($elm$html$Html$Attributes$style, 'min-width', '1.2rem'),
											A2($elm$html$Html$Attributes$style, 'height', '1.2rem'),
											A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box'),
											A2($elm$html$Html$Attributes$style, 'padding', '0 0.2rem'),
											A2($elm$html$Html$Attributes$style, 'border', '1.5px solid #2d3748'),
											A2($elm$html$Html$Attributes$style, 'border-radius', '3px'),
											A2($elm$html$Html$Attributes$style, 'font-size', '0.75rem'),
											A2($elm$html$Html$Attributes$style, 'font-weight', '800'),
											A2($elm$html$Html$Attributes$style, 'color', '#2d3748'),
											A2($elm$html$Html$Attributes$style, 'line-height', '1')
										]),
									_List_fromArray(
										[
											$elm$html$Html$text(mark)
										]));
							} else {
								return $elm$html$Html$text('');
							}
						}()
						])),
					A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
							A2($elm$html$Html$Attributes$style, 'justify-content', 'space-between'),
							A2($elm$html$Html$Attributes$style, 'gap', '0.6rem'),
							A2($elm$html$Html$Attributes$style, 'margin-top', '0.35rem')
						]),
					_List_fromArray(
						[
							A2(
							$elm$html$Html$span,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'font-size', '1.25rem'),
									A2($elm$html$Html$Attributes$style, 'font-weight', '800')
								]),
							_List_fromArray(
								[
									$elm$html$Html$text(
									A2($elm$core$Maybe$withDefault, '', data.bx))
								])),
							function () {
							var _v3 = data.bE;
							if (!_v3.$) {
								var stats = _v3.a;
								return A2(
									$elm$html$Html$span,
									_List_fromArray(
										[
											A2($elm$html$Html$Attributes$style, 'display', 'inline-flex'),
											A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
											A2($elm$html$Html$Attributes$style, 'gap', '0.35rem'),
											A2($elm$html$Html$Attributes$style, 'white-space', 'nowrap')
										]),
									_Utils_ap(
										A2(
											$elm$core$List$filterMap,
											$elm$core$Basics$identity,
											_List_fromArray(
												[
													A2(
													$elm$core$Maybe$map,
													function (hp) {
														return A2(
															$elm$html$Html$span,
															_List_fromArray(
																[
																	A2($elm$html$Html$Attributes$style, 'display', 'inline-flex'),
																	A2($elm$html$Html$Attributes$style, 'align-items', 'baseline'),
																	A2($elm$html$Html$Attributes$style, 'gap', '0.2rem')
																]),
															_List_fromArray(
																[
																	A2(
																	$elm$html$Html$span,
																	_List_fromArray(
																		[
																			A2($elm$html$Html$Attributes$style, 'font-size', '0.65rem'),
																			A2($elm$html$Html$Attributes$style, 'font-weight', '800'),
																			A2($elm$html$Html$Attributes$style, 'color', '#4a5568')
																		]),
																	_List_fromArray(
																		[
																			$elm$html$Html$text('HP')
																		])),
																	A2(
																	$elm$html$Html$span,
																	_List_fromArray(
																		[
																			A2($elm$html$Html$Attributes$style, 'font-size', '1.5rem'),
																			A2($elm$html$Html$Attributes$style, 'font-weight', '800'),
																			A2($elm$html$Html$Attributes$style, 'line-height', '1')
																		]),
																	_List_fromArray(
																		[
																			$elm$html$Html$text(hp)
																		]))
																]));
													},
													stats.fl)
												])),
										A2(energyIcons, 20, stats.gh)));
							} else {
								return $elm$html$Html$text('');
							}
						}()
						])),
					function () {
					var _v4 = A2(
						$elm$core$Maybe$andThen,
						function ($) {
							return $.e4;
						},
						data.bE);
					if (!_v4.$) {
						var from = _v4.a;
						return A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'font-size', '0.8rem'),
									A2($elm$html$Html$Attributes$style, 'color', '#718096'),
									A2($elm$html$Html$Attributes$style, 'margin-top', '0.3rem')
								]),
							_List_fromArray(
								[
									$elm$html$Html$text('Evolves from ' + from)
								]));
					} else {
						return $elm$html$Html$text('');
					}
				}()
				]));
		var attackBlock = function (attack) {
			return block(
				_List_fromArray(
					[
						A2(
						$elm$html$Html$div,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'display', 'flex'),
								A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
								A2($elm$html$Html$Attributes$style, 'gap', '0.5rem')
							]),
						_List_fromArray(
							[
								A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'display', 'flex'),
										A2($elm$html$Html$Attributes$style, 'gap', '2px')
									]),
								A2($elm$core$List$map, $author$project$Main$viewEnergyCost, attack.eQ)),
								A2(
								$elm$html$Html$span,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
										A2($elm$html$Html$Attributes$style, 'flex', '1')
									]),
								_List_fromArray(
									[
										$elm$html$Html$text(attack.bx)
									])),
								A2(
								$elm$html$Html$span,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'font-weight', '800')
									]),
								_List_fromArray(
									[
										$elm$html$Html$text(attack.gJ)
									]))
							])),
						description(attack.aQ)
					]));
		};
		var abilityBlock = function (ability) {
			return block(
				_List_fromArray(
					[
						A2(
						$elm$html$Html$div,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'display', 'flex'),
								A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
								A2($elm$html$Html$Attributes$style, 'gap', '0.5rem')
							]),
						_List_fromArray(
							[
								A2(
								$elm$html$Html$span,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'background', '#c53030'),
										A2($elm$html$Html$Attributes$style, 'color', 'white'),
										A2($elm$html$Html$Attributes$style, 'font-size', '0.65rem'),
										A2($elm$html$Html$Attributes$style, 'font-weight', '800'),
										A2($elm$html$Html$Attributes$style, 'letter-spacing', '0.05em'),
										A2($elm$html$Html$Attributes$style, 'text-transform', 'uppercase'),
										A2($elm$html$Html$Attributes$style, 'padding', '0.12rem 0.5rem'),
										A2($elm$html$Html$Attributes$style, 'border-radius', '999px')
									]),
								_List_fromArray(
									[
										$elm$html$Html$text('Ability')
									])),
								A2(
								$elm$html$Html$span,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
										A2($elm$html$Html$Attributes$style, 'color', '#c53030')
									]),
								_List_fromArray(
									[
										$elm$html$Html$text(ability.bx)
									]))
							])),
						description(ability.aQ)
					]));
		};
		return A2(
			$elm$html$Html$div,
			panel,
			A2(
				$elm$core$List$cons,
				header,
				_Utils_ap(
					A2($elm$core$List$map, abilityBlock, data.ev),
					_Utils_ap(
						A2($elm$core$List$map, attackBlock, data.eC),
						_Utils_ap(
							function () {
								var _v0 = data.c;
								if (!_v0.$) {
									var rule = _v0.a;
									return _List_fromArray(
										[
											block(
											_List_fromArray(
												[
													A2(
													$elm$html$Html$p,
													_List_fromArray(
														[
															A2($elm$html$Html$Attributes$style, 'margin', '0'),
															A2($elm$html$Html$Attributes$style, 'font-size', '0.88rem'),
															A2($elm$html$Html$Attributes$style, 'line-height', '1.5')
														]),
													$author$project$Main$viewRichText(rule))
												]))
										]);
								} else {
									return _List_Nil;
								}
							}(),
							function () {
								var _v1 = data.bE;
								if (!_v1.$) {
									var stats = _v1.a;
									return _List_fromArray(
										[
											footer(stats)
										]);
								} else {
									return _List_Nil;
								}
							}())))));
	});
var $author$project$Main$viewCardDetailSized = F2(
	function (maxHeight, shownData) {
		var pictureHeight = 'min(' + (maxHeight + ', calc(min(90vw, 28rem) * 1024 / 733))');
		var data = $author$project$Main$localizedView(shownData);
		return A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'display', 'flex'),
					A2($elm$html$Html$Attributes$style, 'flex-wrap', 'wrap'),
					A2($elm$html$Html$Attributes$style, 'gap', '1.2rem'),
					A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
					A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
					A2($elm$html$Html$Attributes$style, 'max-width', '95vw')
				]),
			_List_fromArray(
				[
					function () {
					var _v0 = data.ae;
					if (!_v0.$) {
						var imageUrl = _v0.a;
						return A2(
							$elm$html$Html$img,
							_List_fromArray(
								[
									$elm$html$Html$Attributes$src(imageUrl),
									$elm$html$Html$Attributes$alt(
									A2($elm$core$Maybe$withDefault, '', data.bx)),
									$elm$html$Html$Attributes$class('reveal'),
									A2($elm$html$Html$Attributes$style, 'height', pictureHeight),
									A2($elm$html$Html$Attributes$style, 'aspect-ratio', '733 / 1024'),
									A2($elm$html$Html$Attributes$style, 'object-fit', 'contain'),
									A2($elm$html$Html$Attributes$style, 'border-radius', '8px'),
									A2($elm$html$Html$Attributes$style, 'box-shadow', '0 8px 32px rgba(0,0,0,0.5)'),
									A2($elm$html$Html$Attributes$style, 'display', 'block')
								]),
							_List_Nil);
					} else {
						return A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'height', pictureHeight),
									A2($elm$html$Html$Attributes$style, 'aspect-ratio', '733 / 1024')
								]),
							_List_Nil);
					}
				}(),
					A2($author$project$Main$viewCardInfo, maxHeight, data)
				]));
	});
var $author$project$Main$viewCardDetail = function (data) {
	return A2($author$project$Main$viewCardDetailSized, '80vh', data);
};
var $author$project$Main$viewDamageDetail = function (info) {
	return A2(
		$elm$html$Html$div,
		_List_fromArray(
			[
				A2($elm$html$Html$Attributes$style, 'background', 'white'),
				A2($elm$html$Html$Attributes$style, 'border-radius', '12px'),
				A2($elm$html$Html$Attributes$style, 'padding', '1.25rem 1.75rem'),
				A2($elm$html$Html$Attributes$style, 'max-width', '360px'),
				A2($elm$html$Html$Attributes$style, 'width', '90vw'),
				A2($elm$html$Html$Attributes$style, 'cursor', 'default'),
				A2($elm$html$Html$Attributes$style, 'box-shadow', '0 8px 32px rgba(0,0,0,0.4)')
			]),
		_List_fromArray(
			[
				A2(
				$elm$html$Html$div,
				_List_Nil,
				A2(
					$elm$core$List$map,
					function (line) {
						return A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'font-size', '0.875rem'),
									A2($elm$html$Html$Attributes$style, 'color', '#2d3748'),
									A2($elm$html$Html$Attributes$style, 'padding', '0.15rem 0'),
									A2($elm$html$Html$Attributes$style, 'line-height', '1.5')
								]),
							_List_fromArray(
								[
									$elm$html$Html$text(line)
								]));
					},
					info.$7))
			]));
};
var $author$project$Main$viewAbilityDetail = function (ability) {
	return A2(
		$elm$html$Html$div,
		_List_Nil,
		_List_fromArray(
			[
				A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'display', 'flex'),
						A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
						A2($elm$html$Html$Attributes$style, 'gap', '0.5rem'),
						A2($elm$html$Html$Attributes$style, 'margin-bottom', '0.75rem')
					]),
				_List_fromArray(
					[
						A2(
						$elm$html$Html$span,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'background', '#9f7aea'),
								A2($elm$html$Html$Attributes$style, 'color', 'white'),
								A2($elm$html$Html$Attributes$style, 'font-size', '0.7rem'),
								A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
								A2($elm$html$Html$Attributes$style, 'letter-spacing', '0.06em'),
								A2($elm$html$Html$Attributes$style, 'text-transform', 'uppercase'),
								A2($elm$html$Html$Attributes$style, 'padding', '0.2rem 0.5rem'),
								A2($elm$html$Html$Attributes$style, 'border-radius', '4px')
							]),
						_List_fromArray(
							[
								$elm$html$Html$text(ability.dh)
							])),
						A2(
						$elm$html$Html$span,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'font-size', '1rem'),
								A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
								A2($elm$html$Html$Attributes$style, 'color', '#2d3748')
							]),
						_List_fromArray(
							[
								$elm$html$Html$text(ability.bx)
							]))
					])),
				A2(
				$elm$html$Html$p,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'font-size', '0.875rem'),
						A2($elm$html$Html$Attributes$style, 'color', '#4a5568'),
						A2($elm$html$Html$Attributes$style, 'line-height', '1.6'),
						A2($elm$html$Html$Attributes$style, 'margin', '0')
					]),
				$author$project$Main$viewRichText(ability.aQ))
			]));
};
var $author$project$Main$viewAttackDetail = function (attack) {
	return A2(
		$elm$html$Html$div,
		_List_Nil,
		_List_fromArray(
			[
				A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'display', 'flex'),
						A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
						A2($elm$html$Html$Attributes$style, 'justify-content', 'space-between'),
						A2($elm$html$Html$Attributes$style, 'margin-bottom', '0.5rem')
					]),
				_List_fromArray(
					[
						A2(
						$elm$html$Html$span,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'font-size', '1rem'),
								A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
								A2($elm$html$Html$Attributes$style, 'color', '#2d3748')
							]),
						_List_fromArray(
							[
								$elm$html$Html$text(attack.bx)
							])),
						$elm$core$String$isEmpty(attack.gJ) ? $elm$html$Html$text('') : A2(
						$elm$html$Html$span,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'font-size', '1.1rem'),
								A2($elm$html$Html$Attributes$style, 'font-weight', '800'),
								A2($elm$html$Html$Attributes$style, 'color', '#2d3748')
							]),
						_List_fromArray(
							[
								$elm$html$Html$text(attack.gJ + ' dmg')
							]))
					])),
				$elm$core$List$isEmpty(attack.eQ) ? $elm$html$Html$text('') : A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'display', 'flex'),
						A2($elm$html$Html$Attributes$style, 'gap', '0.3rem'),
						A2($elm$html$Html$Attributes$style, 'flex-wrap', 'wrap'),
						A2($elm$html$Html$Attributes$style, 'margin-bottom', '0.6rem')
					]),
				A2($elm$core$List$map, $author$project$Main$viewEnergyCost, attack.eQ)),
				$elm$core$String$isEmpty(attack.aQ) ? $elm$html$Html$text('') : A2(
				$elm$html$Html$p,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'font-size', '0.875rem'),
						A2($elm$html$Html$Attributes$style, 'color', '#4a5568'),
						A2($elm$html$Html$Attributes$style, 'line-height', '1.6'),
						A2($elm$html$Html$Attributes$style, 'margin', '0')
					]),
				$author$project$Main$viewRichText(attack.aQ))
			]));
};
var $author$project$Main$viewMoveDetail = F2(
	function (cardData, moveName) {
		var maybeAttack = $elm$core$List$head(
			A2(
				$elm$core$List$filter,
				function (a) {
					return _Utils_eq(a.bx, moveName);
				},
				cardData.eC));
		var maybeAbility = $elm$core$List$head(
			A2(
				$elm$core$List$filter,
				function (a) {
					return _Utils_eq(a.bx, moveName);
				},
				cardData.ev));
		return A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'background', 'white'),
					A2($elm$html$Html$Attributes$style, 'border-radius', '12px'),
					A2($elm$html$Html$Attributes$style, 'padding', '1.5rem 2rem'),
					A2($elm$html$Html$Attributes$style, 'max-width', '380px'),
					A2($elm$html$Html$Attributes$style, 'width', '90vw'),
					A2($elm$html$Html$Attributes$style, 'cursor', 'default'),
					A2($elm$html$Html$Attributes$style, 'box-shadow', '0 8px 32px rgba(0,0,0,0.4)')
				]),
			_List_fromArray(
				[
					function () {
					if (!maybeAbility.$) {
						var ability = maybeAbility.a;
						return $author$project$Main$viewAbilityDetail(ability);
					} else {
						if (!maybeAttack.$) {
							var attack = maybeAttack.a;
							return $author$project$Main$viewAttackDetail(attack);
						} else {
							return A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'font-size', '1rem'),
										A2($elm$html$Html$Attributes$style, 'color', '#2d3748')
									]),
								_List_fromArray(
									[
										$elm$html$Html$text(moveName)
									]));
						}
					}
				}()
				]));
	});
var $author$project$Main$StackSelected = function (a) {
	return {$: 13, a: a};
};
var $author$project$Main$stopClick = function (msg) {
	return A2(
		$elm$html$Html$Events$stopPropagationOn,
		'click',
		$elm$json$Json$Decode$succeed(
			_Utils_Tuple2(msg, true)));
};
var $author$project$Main$viewBigCard = F3(
	function (cache, maxHeight, card) {
		var _v0 = A2($author$project$Main$cachedCardData, cache, card);
		if (!_v0.$) {
			var data = _v0.a;
			return A2($author$project$Main$viewCardDetailSized, maxHeight, data);
		} else {
			return A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'color', 'white'),
						A2($elm$html$Html$Attributes$style, 'font-style', 'italic'),
						A2($elm$html$Html$Attributes$style, 'padding', '4rem 3rem')
					]),
				_List_fromArray(
					[
						$elm$html$Html$text(card.bx + '…')
					]));
		}
	});
var $author$project$Main$viewStackGallery = F3(
	function (cache, cards, index) {
		var selected = A2(
			$elm$core$Maybe$map,
			$elm$core$Tuple$first,
			$elm$core$List$head(
				A2($elm$core$List$drop, index, cards)));
		var label = F2(
			function (i, card) {
				if (_Utils_eq(
					i,
					$elm$core$List$length(cards) - 1)) {
					return 'Pokémon';
				} else {
					var _v3 = A2($author$project$Main$discardKind, cache, card);
					switch (_v3) {
						case 0:
							return 'Evolves from';
						case 2:
							return 'Energy';
						default:
							return 'Tool';
					}
				}
			});
		var countBadge = function (count) {
			return (count > 1) ? _List_fromArray(
				[
					A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'position', 'absolute'),
							A2($elm$html$Html$Attributes$style, 'top', '-6px'),
							A2($elm$html$Html$Attributes$style, 'right', '-6px'),
							A2($elm$html$Html$Attributes$style, 'min-width', '24px'),
							A2($elm$html$Html$Attributes$style, 'height', '24px'),
							A2($elm$html$Html$Attributes$style, 'padding', '0 4px'),
							A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box'),
							A2($elm$html$Html$Attributes$style, 'border-radius', '12px'),
							A2($elm$html$Html$Attributes$style, 'background', '#1a202c'),
							A2($elm$html$Html$Attributes$style, 'color', 'white'),
							A2($elm$html$Html$Attributes$style, 'border', '1.5px solid rgba(255,255,255,0.85)'),
							A2($elm$html$Html$Attributes$style, 'box-shadow', '0 1px 3px rgba(0,0,0,0.35)'),
							A2($elm$html$Html$Attributes$style, 'font-size', '0.75rem'),
							A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
							A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
							A2($elm$html$Html$Attributes$style, 'pointer-events', 'none')
						]),
					_List_fromArray(
						[
							$elm$html$Html$text(
							$elm$core$String$fromInt(count))
						]))
				]) : _List_Nil;
		};
		var thumb = F2(
			function (i, _v2) {
				var card = _v2.a;
				var count = _v2.b;
				var isSelected = _Utils_eq(i, index);
				return A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							$author$project$Main$stopClick(
							$author$project$Main$StackSelected(i)),
							A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
							A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
							A2($elm$html$Html$Attributes$style, 'gap', '0.2rem'),
							A2($elm$html$Html$Attributes$style, 'cursor', 'pointer')
						]),
					_List_fromArray(
						[
							A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'position', 'relative'),
									A2($elm$html$Html$Attributes$style, 'width', '78px'),
									A2($elm$html$Html$Attributes$style, 'height', '109px'),
									A2($elm$html$Html$Attributes$style, 'border-radius', '5px'),
									A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box'),
									A2($elm$html$Html$Attributes$style, 'background-color', '#2d3748'),
									A2($elm$html$Html$Attributes$style, 'background-size', 'cover'),
									A2($elm$html$Html$Attributes$style, 'background-position', 'center'),
									A2(
									$elm$html$Html$Attributes$style,
									'border',
									isSelected ? '3px solid #f6ad55' : '3px solid transparent'),
									A2(
									$elm$html$Html$Attributes$style,
									'opacity',
									isSelected ? '1' : '0.7'),
									A2(
									$elm$html$Html$Attributes$style,
									'background-image',
									function () {
										var _v1 = A3($author$project$Main$cachedThumbUrl, 240, cache, card);
										if (!_v1.$) {
											var url = _v1.a;
											return 'url(\'' + (url + '\')');
										} else {
											return 'none';
										}
									}())
								]),
							countBadge(count)),
							A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'font-size', '0.65rem'),
									A2(
									$elm$html$Html$Attributes$style,
									'color',
									isSelected ? '#fbd38d' : '#cbd5e0'),
									A2($elm$html$Html$Attributes$style, 'max-width', '80px'),
									A2($elm$html$Html$Attributes$style, 'text-align', 'center'),
									A2($elm$html$Html$Attributes$style, 'line-height', '1.2')
								]),
							_List_fromArray(
								[
									$elm$html$Html$text(
									A2(label, i, card))
								]))
						]));
			});
		var bigImage = function () {
			if (!selected.$) {
				var card = selected.a;
				return A3($author$project$Main$viewBigCard, cache, '62vh', card);
			} else {
				return $elm$html$Html$text('');
			}
		}();
		return A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'display', 'flex'),
					A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
					A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
					A2($elm$html$Html$Attributes$style, 'gap', '0.9rem'),
					A2($elm$html$Html$Attributes$style, 'max-width', '95vw')
				]),
			_List_fromArray(
				[
					bigImage,
					($elm$core$List$length(cards) > 1) ? A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'gap', '0.6rem'),
							A2($elm$html$Html$Attributes$style, 'overflow-x', 'auto'),
							A2($elm$html$Html$Attributes$style, 'max-width', '95vw'),
							A2($elm$html$Html$Attributes$style, 'padding', '0.2rem 0.5rem')
						]),
					A2($elm$core$List$indexedMap, thumb, cards)) : $elm$html$Html$text('')
				]));
	});
var $author$project$Main$viewCardPopup = F2(
	function (cache, popup) {
		return A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					$elm$html$Html$Events$onClick($author$project$Main$CloseCard),
					A2($elm$html$Html$Attributes$style, 'position', 'fixed'),
					A2($elm$html$Html$Attributes$style, 'inset', '0'),
					A2($elm$html$Html$Attributes$style, 'background', 'rgba(0,0,0,0.6)'),
					A2($elm$html$Html$Attributes$style, 'display', 'flex'),
					A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
					A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
					A2($elm$html$Html$Attributes$style, 'z-index', '1000'),
					A2($elm$html$Html$Attributes$style, 'cursor', 'pointer')
				]),
			_List_fromArray(
				[
					function () {
					switch (popup.$) {
						case 0:
							var fallbackName = popup.b;
							return A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'color', 'white'),
										A2($elm$html$Html$Attributes$style, 'font-style', 'italic'),
										A2($elm$html$Html$Attributes$style, 'font-size', '1rem')
									]),
								_List_fromArray(
									[
										$elm$html$Html$text(fallbackName + '…')
									]));
						case 1:
							var moveName = popup.b;
							return A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'color', 'white'),
										A2($elm$html$Html$Attributes$style, 'font-style', 'italic'),
										A2($elm$html$Html$Attributes$style, 'font-size', '1rem')
									]),
								_List_fromArray(
									[
										$elm$html$Html$text(moveName + '…')
									]));
						case 5:
							var id = popup.a;
							return A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'background', 'white'),
										A2($elm$html$Html$Attributes$style, 'border-radius', '8px'),
										A2($elm$html$Html$Attributes$style, 'padding', '1.5rem 2rem'),
										A2($elm$html$Html$Attributes$style, 'color', '#4a5568'),
										A2($elm$html$Html$Attributes$style, 'font-size', '0.95rem')
									]),
								_List_fromArray(
									[
										$elm$html$Html$text('Card not found: ' + id)
									]));
						case 2:
							var cardData = popup.b;
							return $author$project$Main$viewCardDetail(cardData);
						case 3:
							var cardData = popup.a;
							var moveName = popup.b;
							return A2($author$project$Main$viewMoveDetail, cardData, moveName);
						case 4:
							var info = popup.a;
							return $author$project$Main$viewDamageDetail(info);
						case 6:
							return $elm$html$Html$text('');
						case 9:
							return $elm$html$Html$text('');
						case 7:
							var cards = popup.a;
							var index = popup.b;
							return A3($author$project$Main$viewStackGallery, cache, cards, index);
						default:
							var cards = popup.a;
							return A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'display', 'flex'),
										A2($elm$html$Html$Attributes$style, 'flex-wrap', 'wrap'),
										A2($elm$html$Html$Attributes$style, 'gap', '1.2rem'),
										A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
										A2($elm$html$Html$Attributes$style, 'justify-content', 'center')
									]),
								_List_fromArray(
									[
										A2(
										$elm$html$Html$div,
										_List_fromArray(
											[
												A2($elm$html$Html$Attributes$style, 'display', 'flex'),
												A2($elm$html$Html$Attributes$style, 'gap', '0')
											]),
										A2(
											$elm$core$List$map,
											function (card) {
												var _v1 = A2($author$project$Main$cachedImageUrl, cache, card);
												if (!_v1.$) {
													var u = _v1.a;
													return A2(
														$elm$html$Html$img,
														_List_fromArray(
															[
																$elm$html$Html$Attributes$src(u),
																$elm$html$Html$Attributes$class('reveal'),
																A2($elm$html$Html$Attributes$style, 'max-height', '80vh'),
																A2($elm$html$Html$Attributes$style, 'max-width', '45vw'),
																A2($elm$html$Html$Attributes$style, 'display', 'block'),
																A2($elm$html$Html$Attributes$style, 'box-shadow', '0 8px 32px rgba(0,0,0,0.5)')
															]),
														_List_Nil);
												} else {
													return $elm$html$Html$text('');
												}
											},
											cards)),
										function () {
										var _v2 = A2(
											$elm$core$Maybe$andThen,
											$author$project$Main$cachedCardData(cache),
											$elm$core$List$head(cards));
										if (!_v2.$) {
											var data = _v2.a;
											return A2($author$project$Main$viewCardInfo, '80vh', data);
										} else {
											return $elm$html$Html$text('');
										}
									}()
									]));
					}
				}()
				]));
	});
var $author$project$Main$playerColor = F2(
	function (players, name) {
		if (!players.$) {
			var p = players.a;
			return _Utils_eq(name, p.fS) ? '#2c5282' : (_Utils_eq(name, p.eG) ? '#c53030' : '#2d3748');
		} else {
			return '#2d3748';
		}
	});
var $author$project$Main$viewSectionBadge = F2(
	function (color, label) {
		return A2(
			$elm$html$Html$span,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'background', color),
					A2($elm$html$Html$Attributes$style, 'color', 'white'),
					A2($elm$html$Html$Attributes$style, 'font-size', '0.7rem'),
					A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
					A2($elm$html$Html$Attributes$style, 'letter-spacing', '0.08em'),
					A2($elm$html$Html$Attributes$style, 'text-transform', 'uppercase'),
					A2($elm$html$Html$Attributes$style, 'padding', '0.2rem 0.55rem'),
					A2($elm$html$Html$Attributes$style, 'border-radius', '4px')
				]),
			_List_fromArray(
				[
					$elm$html$Html$text(label)
				]));
	});
var $author$project$Main$sectionNavInfo = F2(
	function (players, maybeSection) {
		if (maybeSection.$ === 1) {
			return _Utils_Tuple3(
				$elm$html$Html$text(''),
				_List_Nil,
				'#71809640');
		} else {
			var section = maybeSection.a;
			switch (section.$) {
				case 0:
					return _Utils_Tuple3(
						A2($author$project$Main$viewSectionBadge, '#718096', 'Setup'),
						_List_Nil,
						'#71809640');
				case 1:
					var turn = section.a;
					var badgeColor = A2($author$project$Main$playerColor, players, turn.f);
					return _Utils_Tuple3(
						A2(
							$author$project$Main$viewSectionBadge,
							badgeColor,
							'Turn ' + $elm$core$String$fromInt(turn.fB)),
						_List_fromArray(
							[
								A2(
								$elm$html$Html$span,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'font-weight', '600'),
										A2($elm$html$Html$Attributes$style, 'color', '#4a5568'),
										A2($elm$html$Html$Attributes$style, 'font-size', '0.95rem')
									]),
								_List_fromArray(
									[
										$elm$html$Html$text(turn.f)
									]))
							]),
						badgeColor + '40');
				case 2:
					return _Utils_Tuple3(
						A2($author$project$Main$viewSectionBadge, '#b7791f', 'Pokémon Checkup'),
						_List_Nil,
						'#b7791f40');
				default:
					return _Utils_Tuple3(
						A2($author$project$Main$viewSectionBadge, '#718096', 'Result'),
						_List_Nil,
						'#71809640');
			}
		}
	});
var $author$project$Main$IsAbility = 0;
var $author$project$Main$IsAttack = 1;
var $author$project$Main$hlColorOf = F2(
	function (players, name) {
		if (!players.$) {
			var p = players.a;
			return _Utils_eq(name, p.fS) ? '#2c5282' : '#c53030';
		} else {
			return '#ed8936';
		}
	});
var $author$project$Main$ChoiceMade = F2(
	function (a, b) {
		return {$: 15, a: a, b: b};
	});
var $elm$html$Html$button = _VirtualDom_node('button');
var $author$project$Main$choiceKey = F4(
	function (section, group, line, role) {
		return A2(
			$elm$core$String$join,
			'.',
			A2(
				$elm$core$List$map,
				$elm$core$String$fromInt,
				_List_fromArray(
					[section, group, line, role])));
	});
var $author$project$Main$viewChoice = F4(
	function (players, sectionNumber, groupNumber, cp) {
		var key = A4($author$project$Main$choiceKey, sectionNumber, groupNumber, cp.dU, cp.hr);
		var color = A2($author$project$Main$hlColorOf, players, cp.f);
		var button = function (c) {
			var isChosen = _Utils_eq(c.aR, cp.gG);
			var label = _Utils_ap(
				c.ht,
				(isChosen && (!cp.gK)) ? ' (guess)' : '');
			return A2(
				$elm$html$Html$button,
				_List_fromArray(
					[
						$elm$html$Html$Events$onClick(
						A2($author$project$Main$ChoiceMade, key, c.aR)),
						A2(
						$elm$html$Html$Attributes$attribute,
						'data-hl',
						$elm$core$String$fromInt(c.aR)),
						A2($elm$html$Html$Attributes$attribute, 'data-hl-color', color),
						A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
						A2($elm$html$Html$Attributes$style, 'font-size', '0.72rem'),
						A2($elm$html$Html$Attributes$style, 'padding', '0.1rem 0.5rem'),
						A2($elm$html$Html$Attributes$style, 'border-radius', '999px'),
						A2($elm$html$Html$Attributes$style, 'border', '1.5px solid ' + color),
						A2(
						$elm$html$Html$Attributes$style,
						'background',
						isChosen ? color : 'transparent'),
						A2(
						$elm$html$Html$Attributes$style,
						'color',
						isChosen ? 'white' : color),
						A2(
						$elm$html$Html$Attributes$style,
						'font-weight',
						(isChosen && cp.gK) ? '700' : '500')
					]),
				_List_fromArray(
					[
						$elm$html$Html$text(label)
					]));
		};
		return A2(
			$elm$html$Html$div,
			_Utils_ap(
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'display', 'flex'),
						A2($elm$html$Html$Attributes$style, 'flex-wrap', 'wrap'),
						A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
						A2($elm$html$Html$Attributes$style, 'gap', '0.3rem'),
						A2($elm$html$Html$Attributes$style, 'margin', '0.1rem 0 0.3rem 1.25rem')
					]),
				cp.gK ? _List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'padding', '0.1rem 0')
					]) : _List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'padding', '0.3rem 0.5rem'),
						A2($elm$html$Html$Attributes$style, 'background', '#fffaf0'),
						A2($elm$html$Html$Attributes$style, 'border-left', '4px solid #ed8936'),
						A2($elm$html$Html$Attributes$style, 'border-radius', '0 6px 6px 0'),
						A2($elm$html$Html$Attributes$style, 'box-shadow', '0 0 0 1px rgba(237, 137, 54, 0.35)')
					])),
			A2(
				$elm$core$List$cons,
				A2(
					$elm$html$Html$span,
					cp.gK ? _List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'font-size', '0.72rem'),
							A2($elm$html$Html$Attributes$style, 'color', '#718096')
						]) : _List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'font-size', '0.78rem'),
							A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
							A2($elm$html$Html$Attributes$style, 'color', '#c05621')
						]),
					_List_fromArray(
						[
							$elm$html$Html$text(
							cp.gK ? ('✓ ' + cp.fr) : ('⚠ ' + (cp.fr + ' (guessing, please choose)')))
						])),
				A2($elm$core$List$map, button, cp.gA)));
	});
var $author$project$Main$DamageClicked = function (a) {
	return {$: 27, a: a};
};
var $author$project$Main$viewDamageChip = F2(
	function (damage, info) {
		return A2(
			$elm$html$Html$span,
			_List_fromArray(
				[
					$elm$html$Html$Events$onClick(
					$author$project$Main$DamageClicked(info)),
					A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
					A2($elm$html$Html$Attributes$style, 'font-size', '0.8em'),
					A2($elm$html$Html$Attributes$style, 'font-weight', '600'),
					A2($elm$html$Html$Attributes$style, 'background', '#fed7d7'),
					A2($elm$html$Html$Attributes$style, 'color', '#9b2c2c'),
					A2($elm$html$Html$Attributes$style, 'padding', '0.1em 0.45em'),
					A2($elm$html$Html$Attributes$style, 'border-radius', '999px'),
					A2($elm$html$Html$Attributes$style, 'white-space', 'nowrap')
				]),
			_List_fromArray(
				[
					$elm$html$Html$text(
					$elm$core$String$fromInt(damage) + ' damage')
				]));
	});
var $author$project$Main$MoveRef = F3(
	function (a, b, c) {
		return {$: 3, a: a, b: b, c: c};
	});
var $author$project$Main$PlainText = function (a) {
	return {$: 0, a: a};
};
var $author$project$Main$splitByPhrase = F2(
	function (highlight, str) {
		var phrase = highlight.d9;
		if ($elm$core$String$isEmpty(phrase)) {
			return $elm$core$String$isEmpty(str) ? _List_Nil : _List_fromArray(
				[
					$author$project$Main$PlainText(str)
				]);
		} else {
			var _v0 = A2($elm$core$String$split, phrase, str);
			if (!_v0.b) {
				return _List_Nil;
			} else {
				if (!_v0.b.b) {
					var only = _v0.a;
					return $elm$core$String$isEmpty(only) ? _List_Nil : _List_fromArray(
						[
							$author$project$Main$PlainText(only)
						]);
				} else {
					var parts = _v0;
					var interleave = function (ps) {
						if (!ps.b) {
							return _List_Nil;
						} else {
							if (!ps.b.b) {
								var last = ps.a;
								return $elm$core$String$isEmpty(last) ? _List_Nil : _List_fromArray(
									[
										$author$project$Main$PlainText(last)
									]);
							} else {
								var first = ps.a;
								var rest = ps.b;
								return _Utils_ap(
									$elm$core$String$isEmpty(first) ? _List_Nil : _List_fromArray(
										[
											$author$project$Main$PlainText(first)
										]),
									A2(
										$elm$core$List$cons,
										A3($author$project$Main$MoveRef, phrase, highlight.dP, highlight.dr),
										interleave(rest)));
							}
						}
					};
					return interleave(parts);
				}
			}
		}
	});
var $author$project$Main$applyHighlights = F2(
	function (maybeHighlight, segs) {
		if (maybeHighlight.$ === 1) {
			return segs;
		} else {
			var highlight = maybeHighlight.a;
			return A2(
				$elm$core$List$concatMap,
				function (seg) {
					if (!seg.$) {
						var str = seg.a;
						return A2($author$project$Main$splitByPhrase, highlight, str);
					} else {
						var other = seg;
						return _List_fromArray(
							[other]);
					}
				},
				segs);
		}
	});
var $author$project$Main$CardRef = F3(
	function (a, b, c) {
		return {$: 1, a: a, b: b, c: c};
	});
var $author$project$Main$PlayerRef = F2(
	function (a, b) {
		return {$: 2, a: a, b: b};
	});
var $author$project$Main$colorPokemonPills = function (segs) {
	if (!segs.b) {
		return _List_Nil;
	} else {
		if (segs.a.$ === 2) {
			var _v1 = segs.a;
			var name = _v1.a;
			var color = _v1.b;
			var rest = segs.b;
			if ((((rest.b && (!rest.a.$)) && rest.b.b) && (rest.b.a.$ === 1)) && (rest.b.a.c.$ === 1)) {
				var possessive = rest.a.a;
				var _v3 = rest.b;
				var _v4 = _v3.a;
				var id = _v4.a;
				var cname = _v4.b;
				var _v5 = _v4.c;
				var further = _v3.b;
				return A2($elm$core$String$endsWith, '\'s ', possessive) ? A2(
					$elm$core$List$cons,
					A2($author$project$Main$PlayerRef, name, color),
					A2(
						$elm$core$List$cons,
						$author$project$Main$PlainText(possessive),
						A2(
							$elm$core$List$cons,
							A3(
								$author$project$Main$CardRef,
								id,
								cname,
								$elm$core$Maybe$Just(color)),
							$author$project$Main$colorPokemonPills(further)))) : A2(
					$elm$core$List$cons,
					A2($author$project$Main$PlayerRef, name, color),
					$author$project$Main$colorPokemonPills(rest));
			} else {
				return A2(
					$elm$core$List$cons,
					A2($author$project$Main$PlayerRef, name, color),
					$author$project$Main$colorPokemonPills(rest));
			}
		} else {
			var seg = segs.a;
			var rest = segs.b;
			return A2(
				$elm$core$List$cons,
				seg,
				$author$project$Main$colorPokemonPills(rest));
		}
	}
};
var $author$project$Main$isConnector = function (word) {
	return (word === 'of') || (word === 'at');
};
var $author$project$Main$hasCamelCase = function (word) {
	var _v0 = A3(
		$elm$core$List$foldl,
		F2(
			function (c, _v1) {
				var prevWasLower = _v1.a;
				var acc = _v1.b;
				return _Utils_Tuple2(
					$elm$core$Char$isLower(c),
					acc || ($elm$core$Char$isUpper(c) && prevWasLower));
			}),
		_Utils_Tuple2(false, false),
		$elm$core$String$toList(word));
	var found = _v0.b;
	return found;
};
var $author$project$Main$safeDigits = function (word) {
	var digits = A2($elm$core$String$filter, $elm$core$Char$isDigit, word);
	return $elm$core$String$isEmpty(digits) || (($elm$core$String$length(digits) === 1) && A2($elm$core$String$endsWith, digits, word));
};
var $author$project$Main$isNameToken = function (word) {
	return (word === 'ex') || function () {
		var _v0 = $elm$core$String$uncons(word);
		if (_v0.$ === 1) {
			return false;
		} else {
			var _v1 = _v0.a;
			var c = _v1.a;
			return $elm$core$Char$isUpper(c) && ($author$project$Main$safeDigits(word) && (!$author$project$Main$hasCamelCase(word)));
		}
	}();
};
var $author$project$Main$isVersionToken = function (word) {
	var _v0 = $elm$core$String$uncons(word);
	if (_v0.$ === 1) {
		return false;
	} else {
		var _v1 = _v0.a;
		var c = _v1.a;
		return $elm$core$Char$isDigit(c) && (A2($elm$core$String$contains, '.', word) && A2(
			$elm$core$String$all,
			function (ch) {
				return $elm$core$Char$isDigit(ch) || (ch === '.');
			},
			word));
	}
};
var $author$project$Main$stripTerminalPunct = function (word) {
	return (A2($elm$core$String$endsWith, ',', word) || A2($elm$core$String$endsWith, '.', word)) ? _Utils_Tuple2(
		A2($elm$core$String$dropRight, 1, word),
		true) : _Utils_Tuple2(word, false);
};
var $author$project$Main$collectName = function (words) {
	if (!words.b) {
		return _Utils_Tuple2(_List_Nil, false);
	} else {
		var word = words.a;
		var rest = words.b;
		var _v1 = $author$project$Main$stripTerminalPunct(word);
		var stripped = _v1.a;
		var hadPunct = _v1.b;
		if ($author$project$Main$isNameToken(stripped)) {
			if (hadPunct) {
				if (rest.b) {
					var nextWord = rest.a;
					var _v3 = $author$project$Main$stripTerminalPunct(nextWord);
					var nextStripped = _v3.a;
					if ((stripped !== 'ex') && (($elm$core$String$length(stripped) <= 3) && $author$project$Main$isNameToken(nextStripped))) {
						var _v4 = $author$project$Main$collectName(rest);
						var moreWords = _v4.a;
						var finalHadPunct = _v4.b;
						return _Utils_Tuple2(
							A2($elm$core$List$cons, word, moreWords),
							finalHadPunct);
					} else {
						return _Utils_Tuple2(
							_List_fromArray(
								[stripped]),
							true);
					}
				} else {
					return _Utils_Tuple2(
						_List_fromArray(
							[stripped]),
						true);
				}
			} else {
				var _v5 = $author$project$Main$collectName(rest);
				var moreWords = _v5.a;
				var finalHadPunct = _v5.b;
				return _Utils_Tuple2(
					A2($elm$core$List$cons, stripped, moreWords),
					finalHadPunct);
			}
		} else {
			if ($author$project$Main$isVersionToken(stripped)) {
				return _Utils_Tuple2(
					_List_fromArray(
						[stripped]),
					hadPunct);
			} else {
				if ($author$project$Main$isConnector(word)) {
					if (rest.b) {
						var nextWord = rest.a;
						var _v7 = $author$project$Main$stripTerminalPunct(nextWord);
						var nextStripped = _v7.a;
						if ($author$project$Main$isNameToken(nextStripped)) {
							var _v8 = $author$project$Main$collectName(rest);
							var moreWords = _v8.a;
							var finalHadPunct = _v8.b;
							return _Utils_Tuple2(
								A2($elm$core$List$cons, word, moreWords),
								finalHadPunct);
						} else {
							return _Utils_Tuple2(_List_Nil, false);
						}
					} else {
						return _Utils_Tuple2(_List_Nil, false);
					}
				} else {
					return _Utils_Tuple2(_List_Nil, false);
				}
			}
		}
	}
};
var $author$project$Main$trimTrailingColon = function (s) {
	return A2($elm$core$String$endsWith, ':', s) ? A2($elm$core$String$dropRight, 1, s) : s;
};
var $author$project$Main$extractCardName = function (content) {
	var leadingSpace = A2($elm$core$String$startsWith, ' ', content) ? 1 : 0;
	var body = A2($elm$core$String$dropLeft, leadingSpace, content);
	var words = $elm$core$String$words(body);
	var _v0 = $author$project$Main$collectName(words);
	var nameWords = _v0.a;
	var hadTerminalPunct = _v0.b;
	var rawName = A2($elm$core$String$join, ' ', nameWords);
	var name = $author$project$Main$trimTrailingColon(rawName);
	var offset = (leadingSpace + $elm$core$String$length(rawName)) + (hadTerminalPunct ? 1 : 0);
	var rest = A2($elm$core$String$dropLeft, offset, content);
	return _Utils_Tuple2(name, rest);
};
var $author$project$Main$isCardId = function (s) {
	return (!$elm$core$String$isEmpty(s)) && (A2($elm$core$String$contains, '_', s) && A2(
		$elm$core$String$all,
		function (c) {
			return $elm$core$Char$isAlpha(c) || ($elm$core$Char$isDigit(c) || ((c === '_') || (c === '-')));
		},
		s));
};
var $author$project$Main$splitByPlayer = F3(
	function (playerName, color, str) {
		if ($elm$core$String$isEmpty(playerName)) {
			return $elm$core$String$isEmpty(str) ? _List_Nil : _List_fromArray(
				[
					$author$project$Main$PlainText(str)
				]);
		} else {
			var _v0 = A2($elm$core$String$split, playerName, str);
			if (!_v0.b) {
				return _List_Nil;
			} else {
				if (!_v0.b.b) {
					var only = _v0.a;
					return $elm$core$String$isEmpty(only) ? _List_Nil : _List_fromArray(
						[
							$author$project$Main$PlainText(only)
						]);
				} else {
					var parts = _v0;
					var interleave = function (ps) {
						if (!ps.b) {
							return _List_Nil;
						} else {
							if (!ps.b.b) {
								var last = ps.a;
								return $elm$core$String$isEmpty(last) ? _List_Nil : _List_fromArray(
									[
										$author$project$Main$PlainText(last)
									]);
							} else {
								var first = ps.a;
								var rest = ps.b;
								return _Utils_ap(
									$elm$core$String$isEmpty(first) ? _List_Nil : _List_fromArray(
										[
											$author$project$Main$PlainText(first)
										]),
									A2(
										$elm$core$List$cons,
										A2($author$project$Main$PlayerRef, playerName, color),
										interleave(rest)));
							}
						}
					};
					return interleave(parts);
				}
			}
		}
	});
var $author$project$Main$segmentPlayers = F2(
	function (maybePlayers, str) {
		if (maybePlayers.$ === 1) {
			return $elm$core$String$isEmpty(str) ? _List_Nil : _List_fromArray(
				[
					$author$project$Main$PlainText(str)
				]);
		} else {
			var players = maybePlayers.a;
			return A2(
				$elm$core$List$concatMap,
				function (seg) {
					if (!seg.$) {
						var s = seg.a;
						return A3($author$project$Main$splitByPlayer, players.eG, '#c53030', s);
					} else {
						var other = seg;
						return _List_fromArray(
							[other]);
					}
				},
				A3($author$project$Main$splitByPlayer, players.fS, '#2c5282', str));
		}
	});
var $author$project$Main$parseParen = F2(
	function (players, str) {
		var _v0 = A2($elm$core$String$split, ')', str);
		if (_v0.b) {
			var id = _v0.a;
			var remainderParts = _v0.b;
			if ($author$project$Main$isCardId(id)) {
				var remainder = A2($elm$core$String$join, ')', remainderParts);
				var _v1 = $author$project$Main$extractCardName(remainder);
				var name = _v1.a;
				var rest = _v1.b;
				return A2(
					$elm$core$List$cons,
					A3($author$project$Main$CardRef, id, name, $elm$core$Maybe$Nothing),
					A2($author$project$Main$segmentPlayers, players, rest));
			} else {
				return A2($author$project$Main$segmentPlayers, players, '(' + str);
			}
		} else {
			return A2($author$project$Main$segmentPlayers, players, '(' + str);
		}
	});
var $author$project$Main$segmentText = F2(
	function (players, str) {
		var _v0 = A2($elm$core$String$split, '(', str);
		if (!_v0.b) {
			return _List_Nil;
		} else {
			var first = _v0.a;
			var rest = _v0.b;
			return $author$project$Main$colorPokemonPills(
				_Utils_ap(
					A2($author$project$Main$segmentPlayers, players, first),
					A2(
						$elm$core$List$concatMap,
						$author$project$Main$parseParen(players),
						rest)));
		}
	});
var $author$project$Main$CardClicked = F2(
	function (a, b) {
		return {$: 10, a: a, b: b};
	});
var $author$project$Main$MoveClicked = F2(
	function (a, b) {
		return {$: 26, a: a, b: b};
	});
var $author$project$Main$viewSegment = function (seg) {
	switch (seg.$) {
		case 0:
			var str = seg.a;
			return $elm$html$Html$text(str);
		case 1:
			var id = seg.a;
			var name = seg.b;
			var maybeColor = seg.c;
			return A2(
				$elm$html$Html$span,
				_List_fromArray(
					[
						$elm$html$Html$Events$onClick(
						A2($author$project$Main$CardClicked, id, name)),
						A2($elm$html$Html$Attributes$style, 'font-size', '0.8em'),
						A2($elm$html$Html$Attributes$style, 'font-weight', '600'),
						A2(
						$elm$html$Html$Attributes$style,
						'background',
						A2($elm$core$Maybe$withDefault, '#e2e8f0', maybeColor)),
						A2(
						$elm$html$Html$Attributes$style,
						'color',
						_Utils_eq(maybeColor, $elm$core$Maybe$Nothing) ? '#4a5568' : 'white'),
						A2($elm$html$Html$Attributes$style, 'padding', '0.1em 0.45em'),
						A2($elm$html$Html$Attributes$style, 'border-radius', '999px'),
						A2($elm$html$Html$Attributes$style, 'white-space', 'nowrap'),
						A2($elm$html$Html$Attributes$style, 'cursor', 'pointer')
					]),
				_List_fromArray(
					[
						$elm$html$Html$text(
						$elm$core$String$isEmpty(name) ? id : name)
					]));
		case 3:
			var name = seg.a;
			var kind = seg.b;
			var cardId = seg.c;
			return A2(
				$elm$html$Html$span,
				_List_fromArray(
					[
						$elm$html$Html$Events$onClick(
						A2($author$project$Main$MoveClicked, cardId, name)),
						A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
						A2($elm$html$Html$Attributes$style, 'font-size', '0.8em'),
						A2($elm$html$Html$Attributes$style, 'font-weight', '600'),
						A2($elm$html$Html$Attributes$style, 'padding', '0.1em 0.45em'),
						A2($elm$html$Html$Attributes$style, 'border-radius', '999px'),
						A2($elm$html$Html$Attributes$style, 'white-space', 'nowrap'),
						function () {
						if (!kind.$) {
							if (!kind.a) {
								var _v2 = kind.a;
								return A2($elm$html$Html$Attributes$style, 'background', '#9f7aea');
							} else {
								var _v3 = kind.a;
								return A2($elm$html$Html$Attributes$style, 'background', '#ed8936');
							}
						} else {
							return A2($elm$html$Html$Attributes$style, 'background', '#e2e8f0');
						}
					}(),
						function () {
						if (kind.$ === 1) {
							return A2($elm$html$Html$Attributes$style, 'color', '#4a5568');
						} else {
							return A2($elm$html$Html$Attributes$style, 'color', 'white');
						}
					}()
					]),
				_List_fromArray(
					[
						$elm$html$Html$text(name)
					]));
		default:
			var name = seg.a;
			var color = seg.b;
			return A2(
				$elm$html$Html$span,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'background', color),
						A2($elm$html$Html$Attributes$style, 'color', 'white'),
						A2($elm$html$Html$Attributes$style, 'font-size', '0.78em'),
						A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
						A2($elm$html$Html$Attributes$style, 'padding', '0.1em 0.45em'),
						A2($elm$html$Html$Attributes$style, 'border-radius', '999px'),
						A2($elm$html$Html$Attributes$style, 'white-space', 'nowrap'),
						A2($elm$html$Html$Attributes$style, 'vertical-align', 'middle')
					]),
				_List_fromArray(
					[
						$elm$html$Html$text(name)
					]));
	}
};
var $author$project$Main$viewInlineText = F3(
	function (players, highlight, str) {
		return A2(
			$elm$core$List$map,
			$author$project$Main$viewSegment,
			A2(
				$author$project$Main$applyHighlights,
				highlight,
				A2($author$project$Main$segmentText, players, str)));
	});
var $author$project$Main$viewLine = F3(
	function (players, highlight, line) {
		switch (line.$) {
			case 0:
				var content = line.a;
				return A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'padding', '0.2rem 0'),
							A2($elm$html$Html$Attributes$style, 'font-size', '0.9rem'),
							A2($elm$html$Html$Attributes$style, 'color', '#2d3748'),
							A2($elm$html$Html$Attributes$style, 'line-height', '1.5')
						]),
					A3($author$project$Main$viewInlineText, players, highlight, content));
			case 1:
				var content = line.a;
				return A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'padding', '0.15rem 0 0.15rem 1.25rem'),
							A2($elm$html$Html$Attributes$style, 'font-size', '0.875rem'),
							A2($elm$html$Html$Attributes$style, 'color', '#4a5568'),
							A2($elm$html$Html$Attributes$style, 'line-height', '1.5')
						]),
					A3($author$project$Main$viewInlineText, players, highlight, content));
			default:
				var content = line.a;
				return A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'padding', '0.1rem 0 0.1rem 2.5rem'),
							A2($elm$html$Html$Attributes$style, 'font-size', '0.85rem'),
							A2($elm$html$Html$Attributes$style, 'color', '#718096'),
							A2($elm$html$Html$Attributes$style, 'line-height', '1.4')
						]),
					A3($author$project$Main$viewInlineText, players, highlight, content));
		}
	});
var $author$project$Main$viewProblem = function (problem) {
	return A2(
		$elm$html$Html$div,
		_List_fromArray(
			[
				A2($elm$html$Html$Attributes$style, 'margin', '0.1rem 0 0.3rem 1.25rem'),
				A2($elm$html$Html$Attributes$style, 'padding', '0.25rem 0.5rem'),
				A2($elm$html$Html$Attributes$style, 'font-size', '0.75rem'),
				A2($elm$html$Html$Attributes$style, 'line-height', '1.4'),
				A2($elm$html$Html$Attributes$style, 'color', '#9b2c2c'),
				A2($elm$html$Html$Attributes$style, 'background', '#fff5f5'),
				A2($elm$html$Html$Attributes$style, 'border-left', '4px solid #e53e3e'),
				A2($elm$html$Html$Attributes$style, 'border-radius', '0 6px 6px 0')
			]),
		_List_fromArray(
			[
				$elm$html$Html$text('⚠ ' + problem.g5)
			]));
};
var $author$project$Main$viewActionGroupBody = F6(
	function (ctx, _v0, players, cache, group, correctedGroup) {
		var sectionNumber = _v0.a;
		var groupNumber = _v0.b;
		var wasDetailCorrected = A3(
			$elm$core$List$map2,
			F2(
				function (orig, corr) {
					return !_Utils_eq(orig.bB, corr.bB);
				}),
			group.eX,
			correctedGroup.eX);
		var topHighlight = function () {
			var _v6 = group.bk;
			if (_v6.$ === 20) {
				var attacker = _v6.a.dk;
				var move = _v6.a.cZ;
				var cleaned = function () {
					var trimmed = $elm$core$String$trim(move);
					return A2($elm$core$String$endsWith, '.', trimmed) ? A2($elm$core$String$dropRight, 1, trimmed) : trimmed;
				}();
				var cardId = attacker.j.bt;
				var kind = function () {
					var _v7 = A2($elm$core$Dict$get, cardId, cache);
					if (!_v7.$) {
						var cardData = _v7.a;
						return A2(
							$elm$core$List$any,
							function (a) {
								return _Utils_eq(a.bx, cleaned);
							},
							cardData.ev) ? $elm$core$Maybe$Just(0) : (A2(
							$elm$core$List$any,
							function (a) {
								return _Utils_eq(a.bx, cleaned);
							},
							cardData.eC) ? $elm$core$Maybe$Just(1) : $elm$core$Maybe$Nothing);
					} else {
						return $elm$core$Maybe$Nothing;
					}
				}();
				return $elm$core$Maybe$Just(
					{dr: cardId, dP: kind, d9: cleaned});
			} else {
				return $elm$core$Maybe$Nothing;
			}
		}();
		var indexedDetails = A4(
			$elm$core$List$map3,
			F3(
				function (a, b, c) {
					return _Utils_Tuple3(a, b, c);
				}),
			A2(
				$elm$core$List$range,
				1,
				$elm$core$List$length(correctedGroup.eX)),
			wasDetailCorrected,
			correctedGroup.eX);
		var hoverOnly = F2(
			function (line, html) {
				var _v5 = A2(
					$elm$core$List$filter,
					function (t) {
						return _Utils_eq(t.dU, line);
					},
					correctedGroup.gc);
				if (!_v5.b) {
					return html;
				} else {
					var ts = _v5;
					var first = ts.a;
					return A2(
						$elm$html$Html$div,
						_List_fromArray(
							[
								A2(
								$elm$html$Html$Attributes$attribute,
								'data-hl',
								A2(
									$elm$core$String$join,
									',',
									A2(
										$elm$core$List$map,
										function (t) {
											return $elm$core$String$fromInt(t.aR);
										},
										ts))),
								A2(
								$elm$html$Html$Attributes$attribute,
								'data-hl-color',
								A2($author$project$Main$hlColorOf, players, first.f))
							]),
						_List_fromArray(
							[html]));
				}
			});
		var hoverLine = F2(
			function (line, html) {
				var notes = _Utils_ap(
					A2(
						$elm$core$List$map,
						A3($author$project$Main$viewChoice, players, sectionNumber, groupNumber),
						A2(
							$elm$core$List$filter,
							function (cp) {
								return _Utils_eq(cp.dU, line);
							},
							correctedGroup.eM)),
					A2(
						$elm$core$List$map,
						$author$project$Main$viewProblem,
						A2(
							$elm$core$List$filter,
							function (p) {
								return _Utils_eq(p.dU, line);
							},
							correctedGroup.fO)));
				return $elm$core$List$isEmpty(notes) ? A2(hoverOnly, line, html) : A2(
					$elm$html$Html$div,
					_List_Nil,
					A2(
						$elm$core$List$cons,
						A2(hoverOnly, line, html),
						notes));
			});
		var topLine = function (content) {
			return A2(
				hoverLine,
				0,
				A3(
					$author$project$Main$viewLine,
					players,
					topHighlight,
					$author$project$Replay$TopLine(content)));
		};
		var viewDetailLines = function (_v4) {
			var lineNo = _v4.a;
			var wasCorrected = _v4.b;
			var detail = _v4.c;
			var detailLine = A2(
				hoverLine,
				lineNo,
				A3(
					$author$project$Main$viewLine,
					players,
					$elm$core$Maybe$Nothing,
					$author$project$Replay$DetailLine(detail.bB)));
			var wrappedLine = (ctx.aF && wasCorrected) ? A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'background-color', 'rgba(237, 137, 54, 0.15)'),
						A2($elm$html$Html$Attributes$style, 'border-left', '3px solid #ed8936'),
						A2($elm$html$Html$Attributes$style, 'padding-left', '4px'),
						A2($elm$html$Html$Attributes$style, 'margin-left', '-4px')
					]),
				_List_fromArray(
					[detailLine])) : detailLine;
			return A2(
				$elm$core$List$cons,
				wrappedLine,
				A2(
					$elm$core$List$map,
					function (bullet) {
						return A3(
							$author$project$Main$viewLine,
							players,
							$elm$core$Maybe$Nothing,
							$author$project$Replay$BulletLine(bullet.bB));
					},
					detail.dp));
		};
		var normalDetails = A2($elm$core$List$concatMap, viewDetailLines, indexedDetails);
		var _v1 = group.bk;
		if (_v1.$ === 20) {
			var target = _v1.a.cE;
			var modifier = _v1.a.dZ;
			if (!target.$) {
				var damage = target.a.gJ;
				if ((!_Utils_eq(modifier, $elm$core$Maybe$Nothing)) || A2(
					$elm$core$Maybe$withDefault,
					false,
					A2(
						$elm$core$Maybe$map,
						function (d) {
							return d.bB === 'Damage breakdown:';
						},
						$elm$core$List$head(correctedGroup.eX)))) {
					var nonBreakdownDetails = A2($elm$core$List$concatMap, viewDetailLines, indexedDetails);
					var forDamage = ' for ' + ($elm$core$String$fromInt(damage) + ' damage.');
					var prefixIdx = $elm$core$List$head(
						A2($elm$core$String$indexes, forDamage, group.bB));
					var breakdownLines = A2(
						$elm$core$List$concatMap,
						function (detail) {
							return A2(
								$elm$core$List$cons,
								detail.bB,
								A2(
									$elm$core$List$map,
									function ($) {
										return $.bB;
									},
									detail.dp));
						},
						A2(
							$elm$core$List$filter,
							function (d) {
								return d.bB === 'Damage breakdown:';
							},
							correctedGroup.eX));
					var damageInfo = {$7: breakdownLines};
					var attackPrefixRaw = function () {
						if (!prefixIdx.$) {
							var i = prefixIdx.a;
							return A2($elm$core$String$left, i, group.bB);
						} else {
							return group.bB;
						}
					}();
					return A2(
						$elm$core$List$cons,
						A2(
							hoverLine,
							0,
							A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'padding', '0.2rem 0'),
										A2($elm$html$Html$Attributes$style, 'font-size', '0.9rem'),
										A2($elm$html$Html$Attributes$style, 'color', '#2d3748'),
										A2($elm$html$Html$Attributes$style, 'line-height', '1.5')
									]),
								_Utils_ap(
									A3($author$project$Main$viewInlineText, players, topHighlight, attackPrefixRaw),
									_List_fromArray(
										[
											$elm$html$Html$text(' for '),
											A2($author$project$Main$viewDamageChip, damage, damageInfo)
										])))),
						nonBreakdownDetails);
				} else {
					return A2(
						$elm$core$List$cons,
						topLine(group.bB),
						normalDetails);
				}
			} else {
				return A2(
					$elm$core$List$cons,
					topLine(group.bB),
					normalDetails);
			}
		} else {
			return A2(
				$elm$core$List$cons,
				topLine(group.bB),
				normalDetails);
		}
	});
var $author$project$Main$viewMovesDebug = F3(
	function (players, moves, targets) {
		var zoneName = function (zone) {
			switch (zone) {
				case 0:
					return 'hand';
				case 1:
					return 'deck';
				case 2:
					return 'discard';
				case 3:
					return 'prizes';
				case 4:
					return 'active';
				case 5:
					return 'bench';
				case 6:
					return 'buried';
				case 7:
					return 'stadium';
				default:
					return '?';
			}
		};
		var targetName = function (t) {
			return (t.gH > 1) ? (t.j.bx + (' #' + $elm$core$String$fromInt(t.aR))) : t.j.bx;
		};
		var hlColor = function (name) {
			if (!players.$) {
				var p = players.a;
				return _Utils_eq(name, p.fS) ? '#2c5282' : '#c53030';
			} else {
				return '#ed8936';
			}
		};
		var viewMove = function (m) {
			return A2(
				$elm$html$Html$div,
				_Utils_ap(
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'font-family', 'monospace'),
							A2(
							$elm$html$Html$Attributes$style,
							'cursor',
							_Utils_eq(m.cE, $elm$core$Maybe$Nothing) ? 'default' : 'pointer'),
							A2($elm$html$Html$Attributes$style, 'font-size', '0.7rem'),
							A2($elm$html$Html$Attributes$style, 'color', '#718096'),
							A2($elm$html$Html$Attributes$style, 'padding-left', '6px'),
							A2($elm$html$Html$Attributes$style, 'border-left', '3px solid #cbd5e0')
						]),
					_Utils_ap(
						m.g_ ? _List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'border-left-color', '#ed8936'),
								A2($elm$html$Html$Attributes$style, 'background-color', 'rgba(237, 137, 54, 0.1)')
							]) : _List_Nil,
						function () {
							var _v0 = m.cE;
							if (!_v0.$) {
								var t = _v0.a;
								return _List_fromArray(
									[
										A2(
										$elm$html$Html$Attributes$attribute,
										'data-hl',
										$elm$core$String$fromInt(t.aR)),
										A2(
										$elm$html$Html$Attributes$attribute,
										'data-hl-color',
										hlColor(m.f))
									]);
							} else {
								return _List_Nil;
							}
						}())),
				_List_fromArray(
					[
						$elm$html$Html$text(
						m.f + (': ' + (zoneName(m.cr) + (' → ' + (zoneName(m.cG) + (' ×' + ($elm$core$String$fromInt(m.E) + (($elm$core$List$isEmpty(m.gC) ? '' : ('  ' + A2(
							$elm$core$String$join,
							', ',
							A2(
								$elm$core$List$map,
								function ($) {
									return $.bx;
								},
								m.gC)))) + function () {
							var _v1 = m.cE;
							if (!_v1.$) {
								var t = _v1.a;
								return '  → ' + targetName(t);
							} else {
								return '';
							}
						}()))))))))
					]));
		};
		var viewTarget = function (t) {
			return A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'font-family', 'monospace'),
						A2($elm$html$Html$Attributes$style, 'font-size', '0.7rem'),
						A2($elm$html$Html$Attributes$style, 'color', '#718096'),
						A2($elm$html$Html$Attributes$style, 'padding-left', '6px'),
						A2($elm$html$Html$Attributes$style, 'border-left', '3px solid #cbd5e0'),
						A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
						A2(
						$elm$html$Html$Attributes$attribute,
						'data-hl',
						$elm$core$String$fromInt(t.aR)),
						A2(
						$elm$html$Html$Attributes$attribute,
						'data-hl-color',
						hlColor(t.f))
					]),
				_List_fromArray(
					[
						$elm$html$Html$text(
						t.f + (': ' + (targetName(t) + (' — ' + t.fr))))
					]));
		};
		return A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'margin', '0.15rem 0 0.3rem 0.5rem')
				]),
			_Utils_ap(
				A2($elm$core$List$map, viewMove, moves),
				A2(
					$elm$core$List$map,
					viewTarget,
					A2(
						$elm$core$List$filter,
						function (t) {
							return t.fr !== '';
						},
						targets))));
	});
var $author$project$Main$viewActionGroup = F6(
	function (ctx, position, players, cache, group, correctedGroup) {
		return _Utils_ap(
			A6($author$project$Main$viewActionGroupBody, ctx, position, players, cache, group, correctedGroup),
			(ctx.aF && (!($elm$core$List$isEmpty(correctedGroup.fu) && A2(
				$elm$core$List$all,
				function (t) {
					return t.fr === '';
				},
				correctedGroup.gc)))) ? _List_fromArray(
				[
					A3($author$project$Main$viewMovesDebug, players, correctedGroup.fu, correctedGroup.gc)
				]) : _List_Nil);
	});
var $author$project$Main$FirstSection = {$: 4};
var $author$project$Main$LastSection = {$: 7};
var $elm$html$Html$Attributes$id = $elm$html$Html$Attributes$stringProperty('id');
var $author$project$Main$navArrow = F3(
	function (visible, msg, symbol) {
		return A2(
			$elm$html$Html$button,
			_List_fromArray(
				[
					$elm$html$Html$Events$onClick(msg),
					A2(
					$elm$html$Html$Attributes$style,
					'visibility',
					visible ? 'visible' : 'hidden'),
					A2($elm$html$Html$Attributes$style, 'background', 'none'),
					A2($elm$html$Html$Attributes$style, 'border', 'none'),
					A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
					A2($elm$html$Html$Attributes$style, 'font-size', '1rem'),
					A2($elm$html$Html$Attributes$style, 'color', '#718096'),
					A2($elm$html$Html$Attributes$style, 'padding', '0'),
					A2($elm$html$Html$Attributes$style, 'line-height', '1')
				]),
			_List_fromArray(
				[
					$elm$html$Html$text(symbol)
				]));
	});
var $author$project$Main$viewNavSection = function (_v0) {
	var badge = _v0.eF;
	var extra = _v0.e5;
	var borderColor = _v0.eJ;
	var content = _v0.eP;
	var hasPrev = _v0.fg;
	var hasNext = _v0.ff;
	return A2(
		$elm$html$Html$div,
		_List_fromArray(
			[
				A2($elm$html$Html$Attributes$style, 'display', 'flex'),
				A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
				A2($elm$html$Html$Attributes$style, 'flex', '1'),
				A2($elm$html$Html$Attributes$style, 'min-height', '0')
			]),
		_List_fromArray(
			[
				A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'display', 'flex'),
						A2($elm$html$Html$Attributes$style, 'justify-content', 'space-between'),
						A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
						A2($elm$html$Html$Attributes$style, 'margin-bottom', '0.5rem'),
						A2($elm$html$Html$Attributes$style, 'flex-shrink', '0')
					]),
				_List_fromArray(
					[
						A2(
						$elm$html$Html$div,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'display', 'flex'),
								A2($elm$html$Html$Attributes$style, 'gap', '0.35rem')
							]),
						_List_fromArray(
							[
								A3($author$project$Main$navArrow, hasPrev, $author$project$Main$FirstSection, '«'),
								A3($author$project$Main$navArrow, hasPrev, $author$project$Main$PrevSection, '‹')
							])),
						A2(
						$elm$html$Html$div,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'display', 'flex'),
								A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
								A2($elm$html$Html$Attributes$style, 'gap', '0.6rem')
							]),
						A2($elm$core$List$cons, badge, extra)),
						A2(
						$elm$html$Html$div,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'display', 'flex'),
								A2($elm$html$Html$Attributes$style, 'gap', '0.35rem')
							]),
						_List_fromArray(
							[
								A3($author$project$Main$navArrow, hasNext, $author$project$Main$NextSection, '›'),
								A3($author$project$Main$navArrow, hasNext, $author$project$Main$LastSection, '»')
							]))
					])),
				A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						$elm$html$Html$Attributes$id('action-content'),
						A2($elm$html$Html$Attributes$style, 'border-left', '3px solid ' + borderColor),
						A2($elm$html$Html$Attributes$style, 'padding-left', '0.75rem'),
						A2($elm$html$Html$Attributes$style, 'overflow-y', 'auto'),
						A2($elm$html$Html$Attributes$style, 'flex', '1'),
						A2($elm$html$Html$Attributes$style, 'min-height', '0')
					]),
				content)
			]));
};
var $author$project$Main$viewResultContent = F2(
	function (players, result) {
		return A2(
			$elm$html$Html$div,
			_List_Nil,
			_List_fromArray(
				[
					A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'font-size', '0.9rem'),
							A2($elm$html$Html$Attributes$style, 'color', '#4a5568'),
							A2($elm$html$Html$Attributes$style, 'padding', '0.2rem 0'),
							A2($elm$html$Html$Attributes$style, 'line-height', '1.5')
						]),
					_List_fromArray(
						[
							$elm$html$Html$text(result.hl)
						])),
					A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'font-size', '0.95rem'),
							A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
							A2(
							$elm$html$Html$Attributes$style,
							'color',
							A2($author$project$Main$playerColor, players, result.gm)),
							A2($elm$html$Html$Attributes$style, 'padding', '0.2rem 0')
						]),
					_List_fromArray(
						[
							$elm$html$Html$text(result.gm + ' wins.')
						]))
				]));
	});
var $author$project$Main$viewPastSectionGroups = F6(
	function (ctx, sectionNumber, cache, players, section, groupsWithPre) {
		var greyed = function (children) {
			return A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'opacity', '0.4')
					]),
				children);
		};
		if (section.$ === 3) {
			var result = section.a;
			return _List_fromArray(
				[
					greyed(
					_List_fromArray(
						[
							A2($author$project$Main$viewResultContent, players, result)
						]))
				]);
		} else {
			return A2(
				$elm$core$List$indexedMap,
				F2(
					function (j, _v1) {
						var group = _v1.a;
						var enriched = _v1.b;
						return greyed(
							A6(
								$author$project$Main$viewActionGroup,
								ctx,
								_Utils_Tuple2(
									sectionNumber,
									($elm$core$List$length(groupsWithPre) - 1) - j),
								players,
								cache,
								group,
								enriched));
					}),
				$elm$core$List$reverse(groupsWithPre));
		}
	});
var $author$project$Main$viewSectionDivider = F2(
	function (players, section) {
		var _v0 = function () {
			switch (section.$) {
				case 0:
					return _Utils_Tuple2('Setup', '#718096');
				case 1:
					var turn = section.a;
					return _Utils_Tuple2(
						'Turn ' + ($elm$core$String$fromInt(turn.fB) + (' · ' + turn.f)),
						A2($author$project$Main$playerColor, players, turn.f));
				case 2:
					return _Utils_Tuple2('Pokémon Checkup', '#b7791f');
				default:
					return _Utils_Tuple2('Result', '#718096');
			}
		}();
		var label = _v0.a;
		var color = _v0.b;
		return A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'display', 'flex'),
					A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
					A2($elm$html$Html$Attributes$style, 'gap', '0.5rem'),
					A2($elm$html$Html$Attributes$style, 'margin', '0.75rem 0'),
					A2($elm$html$Html$Attributes$style, 'opacity', '0.45')
				]),
			_List_fromArray(
				[
					A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'flex', '1'),
							A2($elm$html$Html$Attributes$style, 'height', '1px'),
							A2($elm$html$Html$Attributes$style, 'background', '#cbd5e0')
						]),
					_List_Nil),
					A2(
					$elm$html$Html$span,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'font-size', '0.7rem'),
							A2($elm$html$Html$Attributes$style, 'font-weight', '600'),
							A2($elm$html$Html$Attributes$style, 'color', color),
							A2($elm$html$Html$Attributes$style, 'white-space', 'nowrap'),
							A2($elm$html$Html$Attributes$style, 'letter-spacing', '0.05em'),
							A2($elm$html$Html$Attributes$style, 'text-transform', 'uppercase')
						]),
					_List_fromArray(
						[
							$elm$html$Html$text(label)
						])),
					A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'flex', '1'),
							A2($elm$html$Html$Attributes$style, 'height', '1px'),
							A2($elm$html$Html$Attributes$style, 'background', '#cbd5e0')
						]),
					_List_Nil)
				]));
	});
var $author$project$Main$viewReplay = F5(
	function (ctx, cache, replay, sectionIndex, groupIndex) {
		var total = $elm$core$List$length(replay.Z);
		var players = replay.y;
		var sectionsWithPres = function () {
			if (players.$ === 1) {
				return A2(
					$elm$core$List$map,
					function (sec) {
						return _Utils_Tuple2(sec, _List_Nil);
					},
					replay.Z);
			} else {
				var ps = players.a;
				return $elm$core$List$reverse(
					A3(
						$elm$core$List$foldl,
						F2(
							function (_v8, _v9) {
								var sectionNumber = _v8.a;
								var section = _v8.b;
								var state = _v9.a;
								var acc = _v9.b;
								var rawGroups = $author$project$Enrich$groupSection(
									$author$project$Main$sectionLines(section));
								var isSetup = function () {
									if (!section.$) {
										return true;
									} else {
										return false;
									}
								}();
								var _v10 = A3(
									$elm$core$List$foldl,
									F2(
										function (_v11, _v12) {
											var group = _v11.a;
											var following = _v11.b;
											var st = _v12.a;
											var gacc = _v12.b;
											var _v13 = A6(
												$author$project$Main$enrichStepAhead,
												following,
												ps,
												isSetup,
												A3(
													$author$project$Main$groupChoicesFor,
													ctx.h,
													sectionNumber,
													$elm$core$List$length(gacc)),
												st,
												group);
											var enriched = _v13.a;
											var nextState = _v13.b;
											return _Utils_Tuple2(
												nextState,
												A2(
													$elm$core$List$cons,
													_Utils_Tuple2(group, enriched),
													gacc));
										}),
									_Utils_Tuple2(state, _List_Nil),
									$author$project$Main$withNext(rawGroups));
								var newState = _v10.a;
								var revGroups = _v10.b;
								return _Utils_Tuple2(
									newState,
									A2(
										$elm$core$List$cons,
										_Utils_Tuple2(
											section,
											$elm$core$List$reverse(revGroups)),
										acc));
							}),
						_Utils_Tuple2($author$project$Main$emptyKnown, _List_Nil),
						A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, replay.Z)).b);
			}
		}();
		var pastSectionsWithPre = A2($elm$core$List$take, sectionIndex, sectionsWithPres);
		var pastContent = A2(
			$elm$core$List$concatMap,
			function (_v5) {
				var k = _v5.a;
				var _v6 = _v5.b;
				var section = _v6.a;
				var groupsWithPre = _v6.b;
				return A2(
					$elm$core$List$cons,
					A2($author$project$Main$viewSectionDivider, players, section),
					A6($author$project$Main$viewPastSectionGroups, ctx, (sectionIndex - 1) - k, cache, players, section, groupsWithPre));
			},
			A2(
				$elm$core$List$indexedMap,
				$elm$core$Tuple$pair,
				$elm$core$List$reverse(pastSectionsWithPre)));
		var hasPrev = (groupIndex > 0) || (sectionIndex > 0);
		var currentSectionWithPre = $elm$core$List$head(
			A2($elm$core$List$drop, sectionIndex, sectionsWithPres));
		var currentSection = A2($elm$core$Maybe$map, $elm$core$Tuple$first, currentSectionWithPre);
		var totalGroupsInCurrent = A2(
			$elm$core$Maybe$withDefault,
			0,
			A2($elm$core$Maybe$map, $author$project$Main$sectionGroupCount, currentSection));
		var hasNext = (_Utils_cmp(groupIndex, totalGroupsInCurrent - 1) < 0) || (_Utils_cmp(sectionIndex, total - 1) < 0);
		var currentContent = function () {
			if (currentSectionWithPre.$ === 1) {
				return _List_Nil;
			} else {
				var _v2 = currentSectionWithPre.a;
				var section = _v2.a;
				var groupsWithPre = _v2.b;
				if (section.$ === 3) {
					var result = section.a;
					return _List_fromArray(
						[
							A2($author$project$Main$viewResultContent, players, result)
						]);
				} else {
					return A2(
						$elm$core$List$indexedMap,
						F2(
							function (i, _v4) {
								var group = _v4.a;
								var enriched = _v4.b;
								return A2(
									$elm$html$Html$div,
									(i > 0) ? _List_fromArray(
										[
											A2($elm$html$Html$Attributes$style, 'opacity', '0.4')
										]) : _List_Nil,
									A6(
										$author$project$Main$viewActionGroup,
										ctx,
										_Utils_Tuple2(sectionIndex, groupIndex - i),
										players,
										cache,
										group,
										enriched));
							}),
						$elm$core$List$reverse(
							A2($elm$core$List$take, groupIndex + 1, groupsWithPre)));
				}
			}
		}();
		var _v0 = A2($author$project$Main$sectionNavInfo, players, currentSection);
		var badge = _v0.a;
		var extra = _v0.b;
		var borderColor = _v0.c;
		return $author$project$Main$viewNavSection(
			{
				eF: badge,
				eJ: borderColor,
				eP: _Utils_ap(currentContent, pastContent),
				e5: extra,
				ff: hasNext,
				fg: hasPrev
			});
	});
var $author$project$Main$viewContent = function (model) {
	switch (model.$) {
		case 0:
			return $elm$html$Html$text('');
		case 1:
			return A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'color', '#718096'),
						A2($elm$html$Html$Attributes$style, 'font-style', 'italic')
					]),
				_List_fromArray(
					[
						$elm$html$Html$text('Loading replay…')
					]));
		case 2:
			return A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'color', '#718096'),
						A2($elm$html$Html$Attributes$style, 'font-style', 'italic')
					]),
				_List_fromArray(
					[
						$elm$html$Html$text('Loading replay…')
					]));
		case 3:
			var replay = model.b;
			var index = model.c;
			var groupIndex = model.d;
			var cache = model.f;
			var ctx = model.g;
			return A5($author$project$Main$viewReplay, ctx, cache, replay, index, groupIndex);
		default:
			return $elm$html$Html$text('');
	}
};
var $author$project$Main$DeckTabChosen = function (a) {
	return {$: 22, a: a};
};
var $author$project$Main$DecklistChanged = F2(
	function (a, b) {
		return {$: 23, a: a, b: b};
	});
var $author$project$Main$DecklistTab = 2;
var $author$project$Main$UnknownTab = 1;
var $elm$html$Html$Events$alwaysStop = function (x) {
	return _Utils_Tuple2(x, true);
};
var $elm$json$Json$Decode$at = F2(
	function (fields, decoder) {
		return A3($elm$core$List$foldr, $elm$json$Json$Decode$field, decoder, fields);
	});
var $elm$html$Html$Events$targetValue = A2(
	$elm$json$Json$Decode$at,
	_List_fromArray(
		['target', 'value']),
	$elm$json$Json$Decode$string);
var $elm$html$Html$Events$onInput = function (tagger) {
	return A2(
		$elm$html$Html$Events$stopPropagationOn,
		'input',
		A2(
			$elm$json$Json$Decode$map,
			$elm$html$Html$Events$alwaysStop,
			A2($elm$json$Json$Decode$map, tagger, $elm$html$Html$Events$targetValue)));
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
				if (!_v1.$) {
					var _v2 = _v1.a;
					var count = _v2.a;
					var name = _v2.b;
					return _Utils_Tuple2(
						A2(
							$elm$core$List$cons,
							{
								E: count,
								bx: $elm$core$String$trim(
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
			var key = $author$project$Odds$nameKey(entry.bx);
			return A2(
				$elm$core$List$any,
				function (c) {
					return _Utils_eq(
						$author$project$Odds$nameKey(c.bx),
						key);
				},
				merged) ? A2(
				$elm$core$List$map,
				function (c) {
					return _Utils_eq(
						$author$project$Odds$nameKey(c.bx),
						key) ? _Utils_update(
						c,
						{E: c.E + entry.E}) : c;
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
		gC: cards,
		bF: $elm$core$List$sum(
			A2(
				$elm$core$List$map,
				function ($) {
					return $.E;
				},
				cards)),
		dd: $elm$core$List$reverse(reversedUnreadable)
	};
};
var $elm$html$Html$Attributes$placeholder = $elm$html$Html$Attributes$stringProperty('placeholder');
var $elm$html$Html$textarea = _VirtualDom_node('textarea');
var $elm$html$Html$Attributes$value = $elm$html$Html$Attributes$stringProperty('value');
var $author$project$Main$PileCardClicked = F2(
	function (a, b) {
		return {$: 25, a: a, b: b};
	});
var $author$project$Main$groupCardsBy = F2(
	function (key, cards) {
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
			cards);
	});
var $author$project$Main$groupDiscard = $author$project$Main$groupCardsBy(
	function (c) {
		return (!_Utils_eq(
			$author$project$Main$basicEnergyImageUrl(c.bx),
			$elm$core$Maybe$Nothing)) ? c.bx : c.bt;
	});
var $author$project$Main$viewNoImageCard = F2(
	function (extraStyles, name) {
		return A2(
			$elm$html$Html$div,
			_Utils_ap(
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'background', '#1a202c'),
						A2($elm$html$Html$Attributes$style, 'color', 'white'),
						A2($elm$html$Html$Attributes$style, 'display', 'flex'),
						A2($elm$html$Html$Attributes$style, 'align-items', 'flex-start'),
						A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
						A2($elm$html$Html$Attributes$style, 'text-align', 'center'),
						A2($elm$html$Html$Attributes$style, 'font-size', '0.6rem'),
						A2($elm$html$Html$Attributes$style, 'font-weight', '600'),
						A2($elm$html$Html$Attributes$style, 'line-height', '1.3'),
						A2($elm$html$Html$Attributes$style, 'padding', '4px'),
						A2($elm$html$Html$Attributes$style, 'padding-top', '8px'),
						A2($elm$html$Html$Attributes$style, 'overflow', 'hidden')
					]),
				extraStyles),
			_List_fromArray(
				[
					$elm$html$Html$text(name)
				]));
	});
var $author$project$Main$pictureOverPlaceholder = F4(
	function (outer, name, url, position) {
		return A2(
			$elm$html$Html$div,
			_Utils_ap(
				outer,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'position', 'relative'),
						A2($elm$html$Html$Attributes$style, 'overflow', 'hidden')
					])),
			_List_fromArray(
				[
					A2(
					$author$project$Main$viewNoImageCard,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'position', 'absolute'),
							A2($elm$html$Html$Attributes$style, 'inset', '0'),
							A2($elm$html$Html$Attributes$style, 'width', '100%'),
							A2($elm$html$Html$Attributes$style, 'height', '100%'),
							A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box')
						]),
					name),
					A2(
					$elm$html$Html$img,
					_List_fromArray(
						[
							$elm$html$Html$Attributes$src(url),
							$elm$html$Html$Attributes$alt(''),
							$elm$html$Html$Attributes$class('reveal'),
							A2($elm$html$Html$Attributes$style, 'position', 'absolute'),
							A2($elm$html$Html$Attributes$style, 'inset', '0'),
							A2($elm$html$Html$Attributes$style, 'width', '100%'),
							A2($elm$html$Html$Attributes$style, 'height', '100%'),
							A2($elm$html$Html$Attributes$style, 'object-fit', 'cover'),
							A2($elm$html$Html$Attributes$style, 'object-position', position)
						]),
					_List_Nil)
				]));
	});
var $author$project$Main$viewUnknownCardBack = F4(
	function (w, h, upsideDown, count) {
		return A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'width', w),
					A2($elm$html$Html$Attributes$style, 'height', h),
					A2($elm$html$Html$Attributes$style, 'border-radius', '4px'),
					A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
					A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box'),
					A2($elm$html$Html$Attributes$style, 'background', '#bfdbfe'),
					A2($elm$html$Html$Attributes$style, 'border', '2px solid #1e40af'),
					A2($elm$html$Html$Attributes$style, 'display', 'flex'),
					A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
					A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
					A2($elm$html$Html$Attributes$style, 'font-size', '1rem'),
					A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
					A2($elm$html$Html$Attributes$style, 'color', '#1e40af'),
					A2(
					$elm$html$Html$Attributes$style,
					'transform',
					upsideDown ? 'rotate(180deg)' : '')
				]),
			(count > 1) ? _List_fromArray(
				[
					A2(
					$elm$html$Html$span,
					_List_fromArray(
						[
							A2(
							$elm$html$Html$Attributes$style,
							'transform',
							upsideDown ? 'rotate(180deg)' : ''),
							A2($elm$html$Html$Attributes$style, 'display', 'inline-block')
						]),
					_List_fromArray(
						[
							$elm$html$Html$text(
							'×' + $elm$core$String$fromInt(count))
						]))
				]) : _List_Nil);
	});
var $author$project$Main$viewHiddenCardsTile = function (count) {
	return A2(
		$elm$html$Html$div,
		_List_fromArray(
			[
				A2($elm$html$Html$Attributes$style, 'position', 'relative'),
				A2($elm$html$Html$Attributes$style, 'width', '96px'),
				A2($elm$html$Html$Attributes$style, 'height', '134px'),
				A2($elm$html$Html$Attributes$style, 'flex-shrink', '0')
			]),
		_List_fromArray(
			[
				A4($author$project$Main$viewUnknownCardBack, '100%', '100%', false, 1),
				A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'position', 'absolute'),
						A2($elm$html$Html$Attributes$style, 'top', '-6px'),
						A2($elm$html$Html$Attributes$style, 'right', '-6px'),
						A2($elm$html$Html$Attributes$style, 'min-width', '24px'),
						A2($elm$html$Html$Attributes$style, 'height', '24px'),
						A2($elm$html$Html$Attributes$style, 'padding', '0 4px'),
						A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box'),
						A2($elm$html$Html$Attributes$style, 'border-radius', '12px'),
						A2($elm$html$Html$Attributes$style, 'background', '#1a202c'),
						A2($elm$html$Html$Attributes$style, 'color', 'white'),
						A2($elm$html$Html$Attributes$style, 'border', '1.5px solid rgba(255,255,255,0.85)'),
						A2($elm$html$Html$Attributes$style, 'box-shadow', '0 1px 3px rgba(0,0,0,0.35)'),
						A2($elm$html$Html$Attributes$style, 'font-size', '0.75rem'),
						A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
						A2($elm$html$Html$Attributes$style, 'display', 'flex'),
						A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
						A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
						A2($elm$html$Html$Attributes$style, 'pointer-events', 'none')
					]),
				_List_fromArray(
					[
						$elm$html$Html$text(
						$elm$core$String$fromInt(count))
					]))
			]));
};
var $author$project$Main$viewCardsWith = F5(
	function (flat, hidden, cache, emptyText, cards) {
		var tileW = '96px';
		var tileH = '134px';
		var viewTile = function (_v5) {
			var card = _v5.a;
			var count = _v5.b;
			var tileStyles = _List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'width', '100%'),
					A2($elm$html$Html$Attributes$style, 'height', '100%'),
					A2($elm$html$Html$Attributes$style, 'border-radius', '5px'),
					A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box')
				]);
			return A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'position', 'relative'),
						A2($elm$html$Html$Attributes$style, 'width', tileW),
						A2($elm$html$Html$Attributes$style, 'height', tileH),
						A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
						A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
						$elm$html$Html$Events$onClick(
						A2($author$project$Main$PileCardClicked, card.bt, card.bx))
					]),
				_Utils_ap(
					_List_fromArray(
						[
							function () {
							var _v4 = A3($author$project$Main$cachedThumbUrl, 240, cache, card);
							if (!_v4.$) {
								var u = _v4.a;
								return A4($author$project$Main$pictureOverPlaceholder, tileStyles, card.bx, u, 'center');
							} else {
								return A2($author$project$Main$viewNoImageCard, tileStyles, card.bx);
							}
						}()
						]),
					(count > 1) ? _List_fromArray(
						[
							A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'position', 'absolute'),
									A2($elm$html$Html$Attributes$style, 'top', '-6px'),
									A2($elm$html$Html$Attributes$style, 'right', '-6px'),
									A2($elm$html$Html$Attributes$style, 'min-width', '24px'),
									A2($elm$html$Html$Attributes$style, 'height', '24px'),
									A2($elm$html$Html$Attributes$style, 'padding', '0 4px'),
									A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box'),
									A2($elm$html$Html$Attributes$style, 'border-radius', '12px'),
									A2($elm$html$Html$Attributes$style, 'background', '#1a202c'),
									A2($elm$html$Html$Attributes$style, 'color', 'white'),
									A2($elm$html$Html$Attributes$style, 'border', '1.5px solid rgba(255,255,255,0.85)'),
									A2($elm$html$Html$Attributes$style, 'box-shadow', '0 1px 3px rgba(0,0,0,0.35)'),
									A2($elm$html$Html$Attributes$style, 'font-size', '0.75rem'),
									A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
									A2($elm$html$Html$Attributes$style, 'display', 'flex'),
									A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
									A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
									A2($elm$html$Html$Attributes$style, 'pointer-events', 'none')
								]),
							_List_fromArray(
								[
									$elm$html$Html$text(
									$elm$core$String$fromInt(count))
								]))
						]) : _List_Nil));
		};
		var grouped = $author$project$Main$groupDiscard(cards);
		var viewSection = function (_v3) {
			var title = _v3.a;
			var kind = _v3.b;
			var _v1 = A2(
				$elm$core$List$filter,
				function (_v2) {
					var c = _v2.a;
					return _Utils_eq(
						A2($author$project$Main$discardKind, cache, c),
						kind);
				},
				grouped);
			if (!_v1.b) {
				return $elm$core$Maybe$Nothing;
			} else {
				var entries = _v1;
				return $elm$core$Maybe$Just(
					A2(
						$elm$html$Html$div,
						_List_Nil,
						_List_fromArray(
							[
								A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'font-size', '0.7rem'),
										A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
										A2($elm$html$Html$Attributes$style, 'letter-spacing', '0.05em'),
										A2($elm$html$Html$Attributes$style, 'text-transform', 'uppercase'),
										A2($elm$html$Html$Attributes$style, 'color', '#718096'),
										A2($elm$html$Html$Attributes$style, 'margin-bottom', '0.5rem')
									]),
								_List_fromArray(
									[
										$elm$html$Html$text(
										title + (' (' + ($elm$core$String$fromInt(
											$elm$core$List$sum(
												A2($elm$core$List$map, $elm$core$Tuple$second, entries))) + ')')))
									])),
								A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'display', 'flex'),
										A2($elm$html$Html$Attributes$style, 'flex-wrap', 'wrap'),
										A2($elm$html$Html$Attributes$style, 'gap', '14px')
									]),
								A2($elm$core$List$map, viewTile, entries))
							])));
			}
		};
		if ($elm$core$List$isEmpty(cards)) {
			return A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'color', '#718096'),
						A2($elm$html$Html$Attributes$style, 'font-size', '0.9rem')
					]),
				_List_fromArray(
					[
						$elm$html$Html$text(emptyText)
					]));
		} else {
			if (flat) {
				var ordered = A2(
					$elm$core$List$sortBy,
					function (_v0) {
						var c = _v0.a;
						return _Utils_Tuple2(
							A2($elm$core$String$startsWith, '?', c.bt) ? 1 : 0,
							A2($author$project$Main$discardKind, cache, c));
					},
					grouped);
				return A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'flex-wrap', 'wrap'),
							A2($elm$html$Html$Attributes$style, 'gap', '14px'),
							A2($elm$html$Html$Attributes$style, 'padding', '8px 8px 4px 4px')
						]),
					_Utils_ap(
						A2($elm$core$List$map, viewTile, ordered),
						(hidden > 0) ? _List_fromArray(
							[
								$author$project$Main$viewHiddenCardsTile(hidden)
							]) : _List_Nil));
			} else {
				return A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
							A2($elm$html$Html$Attributes$style, 'gap', '1rem'),
							A2($elm$html$Html$Attributes$style, 'padding', '8px 8px 4px 4px')
						]),
					A2(
						$elm$core$List$filterMap,
						viewSection,
						_List_fromArray(
							[
								_Utils_Tuple2('Pokémon', 0),
								_Utils_Tuple2('Trainer', 1),
								_Utils_Tuple2('Energy', 2)
							])));
			}
		}
	});
var $author$project$Main$viewCardGrid = F3(
	function (cache, hidden, cards) {
		return A5($author$project$Main$viewCardsWith, true, hidden, cache, '', cards);
	});
var $author$project$Main$viewCardSections = F3(
	function (cache, emptyText, cards) {
		return A5($author$project$Main$viewCardsWith, false, 0, cache, emptyText, cards);
	});
var $author$project$Main$viewPileModalShell = F2(
	function (title, body) {
		return A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'position', 'fixed'),
					A2($elm$html$Html$Attributes$style, 'inset', '0'),
					A2($elm$html$Html$Attributes$style, 'z-index', '1000'),
					A2($elm$html$Html$Attributes$style, 'display', 'flex'),
					A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
					A2($elm$html$Html$Attributes$style, 'justify-content', 'center')
				]),
			_List_fromArray(
				[
					A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							$elm$html$Html$Events$onClick($author$project$Main$CloseCard),
							A2($elm$html$Html$Attributes$style, 'position', 'absolute'),
							A2($elm$html$Html$Attributes$style, 'inset', '0'),
							A2($elm$html$Html$Attributes$style, 'background', 'rgba(0,0,0,0.6)'),
							A2($elm$html$Html$Attributes$style, 'cursor', 'pointer')
						]),
					_List_Nil),
					A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'position', 'relative'),
							A2($elm$html$Html$Attributes$style, 'background', 'white'),
							A2($elm$html$Html$Attributes$style, 'border-radius', '8px'),
							A2($elm$html$Html$Attributes$style, 'padding', '1rem 1.25rem'),
							A2($elm$html$Html$Attributes$style, 'width', 'min(90vw, 760px)'),
							A2($elm$html$Html$Attributes$style, 'max-height', '80vh'),
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
							A2($elm$html$Html$Attributes$style, 'box-shadow', '0 8px 32px rgba(0,0,0,0.5)')
						]),
					_List_fromArray(
						[
							A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
									A2($elm$html$Html$Attributes$style, 'color', '#2d3748'),
									A2($elm$html$Html$Attributes$style, 'margin-bottom', '0.75rem'),
									A2($elm$html$Html$Attributes$style, 'flex-shrink', '0')
								]),
							_List_fromArray(
								[
									$elm$html$Html$text(title)
								])),
							body
						]))
				]));
	});
var $author$project$Main$viewDeckModal = F5(
	function (cache, tab, playerName, decklist, knowledge) {
		var tabButton = F2(
			function (which, label) {
				return A2(
					$elm$html$Html$button,
					_List_fromArray(
						[
							$elm$html$Html$Events$onClick(
							$author$project$Main$DeckTabChosen(which)),
							A2($elm$html$Html$Attributes$style, 'padding', '0.3rem 0.8rem'),
							A2($elm$html$Html$Attributes$style, 'border-radius', '6px'),
							A2($elm$html$Html$Attributes$style, 'border', '1px solid #cbd5e0'),
							A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
							A2($elm$html$Html$Attributes$style, 'font-weight', '600'),
							A2(
							$elm$html$Html$Attributes$style,
							'background',
							_Utils_eq(which, tab) ? '#1e40af' : 'white'),
							A2(
							$elm$html$Html$Attributes$style,
							'color',
							_Utils_eq(which, tab) ? 'white' : '#2d3748')
						]),
					_List_fromArray(
						[
							$elm$html$Html$text(label)
						]));
			});
		var prints = $elm$core$Dict$fromList(
			A2(
				$elm$core$List$map,
				function (_v7) {
					var ref = _v7.a;
					return _Utils_Tuple2(
						$author$project$Odds$nameKey(ref.bx),
						ref);
				},
				$author$project$Main$deckLineRefs(decklist)));
		var refFor = function (name) {
			var _v6 = A2(
				$elm$core$Dict$get,
				$author$project$Odds$nameKey(name),
				knowledge.ef);
			if (!_v6.$) {
				var card = _v6.a;
				return card;
			} else {
				return A2(
					$elm$core$Maybe$withDefault,
					{bt: '?' + name, bx: name},
					A2(
						$elm$core$Dict$get,
						$author$project$Odds$nameKey(name),
						prints));
			}
		};
		var knownCount = $elm$core$List$sum(
			A2($elm$core$List$map, $elm$core$Tuple$second, knowledge.bY));
		var unknownTotal = (knowledge.cp + knowledge.fM) - knownCount;
		var knownByKey = $elm$core$Dict$fromList(
			A2(
				$elm$core$List$map,
				function (_v5) {
					var c = _v5.a;
					var n = _v5.b;
					return _Utils_Tuple2(
						$author$project$Odds$nameKey(c.bx),
						n);
				},
				knowledge.bY));
		var heading = function (txt) {
			return A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'font-size', '0.7rem'),
						A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
						A2($elm$html$Html$Attributes$style, 'letter-spacing', '0.05em'),
						A2($elm$html$Html$Attributes$style, 'text-transform', 'uppercase'),
						A2($elm$html$Html$Attributes$style, 'color', '#718096'),
						A2($elm$html$Html$Attributes$style, 'margin', '0.25rem 0 0.5rem 0')
					]),
				_List_fromArray(
					[
						$elm$html$Html$text(txt)
					]));
		};
		var deckCards = A2(
			$elm$core$List$concatMap,
			function (line) {
				return A2(
					$elm$core$List$repeat,
					line.E,
					function () {
						var _v3 = line.fL;
						if (!_v3.$) {
							var _v4 = _v3.a;
							var set = _v4.a;
							var number = _v4.b;
							return {
								bt: $elm$core$String$toLower(set) + ('_' + $author$project$Main$withoutLeadingZeros(number)),
								bx: line.bx
							};
						} else {
							return refFor(line.bx);
						}
					}());
			},
			$author$project$Odds$decklistLines(decklist));
		var deck = $author$project$Odds$parseDecklist(decklist);
		var listed = !$elm$core$List$isEmpty(deck.gC);
		var unknownRows = A2(
			$elm$core$List$filterMap,
			function (c) {
				var key = $author$project$Odds$nameKey(c.bx);
				var left = (c.E - A2(
					$elm$core$Maybe$withDefault,
					0,
					A2($elm$core$Dict$get, key, knowledge.et))) - A2(
					$elm$core$Maybe$withDefault,
					0,
					A2($elm$core$Dict$get, key, knownByKey));
				return (left > 0) ? $elm$core$Maybe$Just(
					_Utils_Tuple2(c.bx, left)) : $elm$core$Maybe$Nothing;
			},
			deck.gC);
		var seenUnknown = A2(
			$elm$core$List$concatMap,
			function (_v2) {
				var name = _v2.a;
				var n = _v2.b;
				return A2(
					$elm$core$List$repeat,
					n,
					refFor(name));
			},
			unknownRows);
		return A2(
			$author$project$Main$viewPileModalShell,
			playerName + ('\'s deck (' + ($elm$core$String$fromInt(knowledge.cp) + ')')),
			A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'display', 'flex'),
						A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
						A2($elm$html$Html$Attributes$style, 'gap', '0.75rem'),
						A2($elm$html$Html$Attributes$style, 'overflow-y', 'auto')
					]),
				_Utils_ap(
					_List_fromArray(
						[
							A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'font-size', '0.85rem'),
									A2($elm$html$Html$Attributes$style, 'color', '#4a5568')
								]),
							_List_fromArray(
								[
									$elm$html$Html$text(
									$elm$core$String$fromInt(knowledge.cp) + (' cards in the deck, ' + ($elm$core$String$fromInt(knowledge.fM) + ' Prize cards left.')))
								])),
							A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'display', 'flex'),
									A2($elm$html$Html$Attributes$style, 'gap', '0.5rem')
								]),
							_List_fromArray(
								[
									A2(
									tabButton,
									0,
									'Known (' + ($elm$core$String$fromInt(knownCount) + ')')),
									A2(
									tabButton,
									1,
									'Unknown (' + ($elm$core$String$fromInt(unknownTotal) + ')')),
									A2(
									tabButton,
									2,
									listed ? ('Decklist (' + ($elm$core$String$fromInt(deck.bF) + ')')) : 'Decklist')
								]))
						]),
					function () {
						switch (tab) {
							case 0:
								return _List_fromArray(
									[
										heading(
										'Known to be in the deck (' + ($elm$core$String$fromInt(knownCount) + ')')),
										A3(
										$author$project$Main$viewCardSections,
										cache,
										'None: no card seen earlier has been shuffled back.',
										A2(
											$elm$core$List$concatMap,
											function (_v1) {
												var c = _v1.a;
												var n = _v1.b;
												return A2($elm$core$List$repeat, n, c);
											},
											knowledge.bY))
									]);
							case 1:
								return _List_fromArray(
									[
										heading(
										'Unknown: in the deck or the Prizes (' + ($elm$core$String$fromInt(unknownTotal) + ')')),
										listed ? A3($author$project$Main$viewCardSections, cache, 'Every card of the decklist is accounted for.', seenUnknown) : A2(
										$elm$html$Html$div,
										_List_fromArray(
											[
												A2($elm$html$Html$Attributes$style, 'display', 'flex'),
												A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
												A2($elm$html$Html$Attributes$style, 'gap', '1rem'),
												A2($elm$html$Html$Attributes$style, 'padding', '8px 8px 4px 4px')
											]),
										_List_fromArray(
											[
												$author$project$Main$viewHiddenCardsTile(unknownTotal),
												A2(
												$elm$html$Html$div,
												_List_fromArray(
													[
														A2($elm$html$Html$Attributes$style, 'color', '#718096'),
														A2($elm$html$Html$Attributes$style, 'font-size', '0.9rem')
													]),
												_List_fromArray(
													[
														$elm$html$Html$text('Add the decklist in the Decklist tab to see which cards these are.')
													]))
											]))
									]);
							default:
								return _List_fromArray(
									[
										heading('Decklist (saved in this browser for this player)'),
										A2(
										$elm$html$Html$textarea,
										_List_fromArray(
											[
												$elm$html$Html$Attributes$value(decklist),
												$elm$html$Html$Events$onInput(
												$author$project$Main$DecklistChanged(playerName)),
												$elm$html$Html$Attributes$placeholder('4 Mega Kangaskhan ex\n10 Basic Fire Energy\n...'),
												A2($elm$html$Html$Attributes$style, 'width', '100%'),
												A2($elm$html$Html$Attributes$style, 'min-height', '8rem'),
												A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box'),
												A2($elm$html$Html$Attributes$style, 'font-family', 'monospace'),
												A2($elm$html$Html$Attributes$style, 'font-size', '0.8rem')
											]),
										_List_Nil),
										listed ? A3(
										$author$project$Main$viewCardGrid,
										cache,
										60 - $elm$core$List$length(deckCards),
										deckCards) : $elm$html$Html$text('')
									]);
						}
					}())));
	});
var $author$project$Main$viewDiscardModal = F3(
	function (cache, playerName, cards) {
		return A2(
			$author$project$Main$viewPileModalShell,
			playerName + ('\'s discard pile (' + ($elm$core$String$fromInt(
				$elm$core$List$length(cards)) + ')')),
			A3($author$project$Main$viewCardSections, cache, 'No cards in the discard pile.', cards));
	});
var $author$project$Main$handCardImage = F2(
	function (cache, maybeCard) {
		if (maybeCard.$ === 1) {
			return $elm$core$Maybe$Nothing;
		} else {
			var card = maybeCard.a;
			return A3($author$project$Main$cachedThumbUrl, 240, cache, card);
		}
	});
var $author$project$Main$removeKnownFromHandSide = F2(
	function (toRemove, handSide) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (ref, acc) {
					var go = function (remaining) {
						if (!remaining.b) {
							return _List_Nil;
						} else {
							if (!remaining.a.$) {
								var c = remaining.a.a;
								var rest = remaining.b;
								return _Utils_eq(c.bt, ref.bt) ? rest : A2(
									$elm$core$List$cons,
									$elm$core$Maybe$Just(c),
									go(rest));
							} else {
								var _v1 = remaining.a;
								var rest = remaining.b;
								return A2(
									$elm$core$List$cons,
									$elm$core$Maybe$Nothing,
									go(rest));
							}
						}
					};
					return go(acc);
				}),
			handSide,
			toRemove);
	});
var $author$project$Main$removeLastNUnknowns = F2(
	function (n, handSide) {
		return A3(
			$elm$core$List$foldl,
			F2(
				function (card, _v0) {
					var remaining = _v0.a;
					var acc = _v0.b;
					return ((remaining > 0) && _Utils_eq(card, $elm$core$Maybe$Nothing)) ? _Utils_Tuple2(remaining - 1, acc) : _Utils_Tuple2(
						remaining,
						A2($elm$core$List$cons, card, acc));
				}),
			_Utils_Tuple2(n, _List_Nil),
			$elm$core$List$reverse(handSide)).b;
	});
var $author$project$Main$stripDrawnFromHandSide = F2(
	function (drawn, handSide) {
		var unknownCount = $elm$core$List$length(
			A2(
				$elm$core$List$filter,
				$elm$core$Basics$eq($elm$core$Maybe$Nothing),
				drawn));
		return A2(
			$author$project$Main$removeLastNUnknowns,
			unknownCount,
			A2(
				$author$project$Main$removeKnownFromHandSide,
				A2($elm$core$List$filterMap, $elm$core$Basics$identity, drawn),
				handSide));
	});
var $author$project$Main$HalvesClicked = function (a) {
	return {$: 12, a: a};
};
var $author$project$Main$activeRowH = 'calc(14vh + 1rem)';
var $author$project$Main$cardH = '14vh';
var $author$project$Main$cardW = 'calc(14vh * 0.72)';
var $author$project$Main$isTookPrizePlay = function (play) {
	return play.cc;
};
var $author$project$Main$playLabelOf = function (play) {
	return play.a$ ? 'Activated' : 'Played';
};
var $author$project$Main$isEnergyAttachment = F2(
	function (cache, item) {
		var _v0 = A2($elm$core$Dict$get, item.bt, cache);
		if (!_v0.$) {
			var cardData = _v0.a;
			var _v1 = cardData.eK;
			if (!_v1.$) {
				var cat = _v1.a;
				return $elm$core$String$toLower(cat) === 'energy';
			} else {
				return A2(
					$elm$core$String$contains,
					'energy',
					$elm$core$String$toLower(item.bx));
			}
		} else {
			return A2(
				$elm$core$String$contains,
				'energy',
				$elm$core$String$toLower(item.bx));
		}
	});
var $elm$core$List$sortWith = _List_sortWith;
var $author$project$Main$StackClicked = F2(
	function (a, b) {
		return {$: 11, a: a, b: b};
	});
var $author$project$Main$stackClicked = F4(
	function (cache, preEvos, attachments, card) {
		var _v0 = A2(
			$elm$core$List$partition,
			$author$project$Main$isEnergyAttachment(cache),
			attachments);
		var energies = _v0.a;
		var tools = _v0.b;
		var stack = _Utils_ap(
			A2(
				$author$project$Main$groupCardsBy,
				function ($) {
					return $.bx;
				},
				_Utils_ap(energies, tools)),
			A2(
				$elm$core$List$map,
				function (c) {
					return _Utils_Tuple2(c, 1);
				},
				_Utils_ap(
					$elm$core$List$reverse(preEvos),
					_List_fromArray(
						[card]))));
		return A2(
			$author$project$Main$StackClicked,
			stack,
			$elm$core$List$length(stack) - 1);
	});
var $author$project$Main$abbreviateCardName = function (name) {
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
var $author$project$Main$basicEnergyColor = function (apiName) {
	var key = A2($elm$core$String$startsWith, 'Basic ', apiName) ? A2($elm$core$String$dropLeft, 6, apiName) : apiName;
	switch (key) {
		case 'Grass Energy':
			return $elm$core$Maybe$Just('#4ade80');
		case 'Water Energy':
			return $elm$core$Maybe$Just('#60a5fa');
		case 'Fire Energy':
			return $elm$core$Maybe$Just('#f87171');
		case 'Lightning Energy':
			return $elm$core$Maybe$Just('#facc15');
		case 'Fighting Energy':
			return $elm$core$Maybe$Just('#fb923c');
		case 'Psychic Energy':
			return $elm$core$Maybe$Just('#c084fc');
		case 'Darkness Energy':
			return $elm$core$Maybe$Just('#818cf8');
		case 'Metal Energy':
			return $elm$core$Maybe$Just('#94a3b8');
		default:
			return $elm$core$Maybe$Nothing;
	}
};
var $author$project$CardSource$energyIconOfName = function (name) {
	var _v0 = A3($elm$core$String$replace, 'Basic ', '', name);
	switch (_v0) {
		case 'Grass Energy':
			return $author$project$CardSource$energyIconUrl('Grass');
		case 'Fire Energy':
			return $author$project$CardSource$energyIconUrl('Fire');
		case 'Water Energy':
			return $author$project$CardSource$energyIconUrl('Water');
		case 'Lightning Energy':
			return $author$project$CardSource$energyIconUrl('Lightning');
		case 'Psychic Energy':
			return $author$project$CardSource$energyIconUrl('Psychic');
		case 'Fighting Energy':
			return $author$project$CardSource$energyIconUrl('Fighting');
		case 'Darkness Energy':
			return $author$project$CardSource$energyIconUrl('Darkness');
		case 'Metal Energy':
			return $author$project$CardSource$energyIconUrl('Metal');
		default:
			return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Main$viewAttachmentCircle = F2(
	function (cache, item) {
		var maybeUrl = A3($author$project$Main$cachedThumbUrl, 160, cache, item);
		var isBasicEnergy = !_Utils_eq(
			$author$project$Main$basicEnergyImageUrl(item.bx),
			$elm$core$Maybe$Nothing);
		var bgPosition = isBasicEnergy ? 'center 55%' : 'center 30%';
		return A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'width', '18px'),
					A2($elm$html$Html$Attributes$style, 'height', '18px'),
					A2($elm$html$Html$Attributes$style, 'border-radius', '50%'),
					A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
					A2($elm$html$Html$Attributes$style, 'background-color', '#e2e8f0'),
					A2($elm$html$Html$Attributes$style, 'box-shadow', '0 0 3px 1px rgba(0,0,0,0.3), 0 1px 3px rgba(0,0,0,0.25)'),
					A2($elm$html$Html$Attributes$style, 'overflow', 'hidden'),
					A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
					A2($elm$html$Html$Attributes$style, 'pointer-events', 'auto'),
					$elm$html$Html$Events$onClick(
					A2($author$project$Main$CardClicked, item.bt, item.bx))
				]),
			_List_fromArray(
				[
					function () {
					var _v0 = _Utils_Tuple2(
						$author$project$CardSource$energyIconOfName(item.bx),
						maybeUrl);
					if (!_v0.a.$) {
						var icon = _v0.a.a;
						return A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'width', '100%'),
									A2($elm$html$Html$Attributes$style, 'height', '100%'),
									A2(
									$elm$html$Html$Attributes$style,
									'background-color',
									A2(
										$elm$core$Maybe$withDefault,
										'#e2e8f0',
										$author$project$Main$basicEnergyColor(item.bx))),
									A2($elm$html$Html$Attributes$style, 'background-image', 'url(\'' + (icon + '\')')),
									A2($elm$html$Html$Attributes$style, 'background-size', 'cover'),
									A2($elm$html$Html$Attributes$style, 'background-position', 'center')
								]),
							_List_Nil);
					} else {
						if (!_v0.b.$) {
							var _v1 = _v0.a;
							var u = _v0.b.a;
							return A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'width', '100%'),
										A2($elm$html$Html$Attributes$style, 'height', '100%'),
										A2($elm$html$Html$Attributes$style, 'background-image', 'url(\'' + (u + '\')')),
										A2($elm$html$Html$Attributes$style, 'background-size', '150%'),
										A2($elm$html$Html$Attributes$style, 'background-position', bgPosition)
									]),
								_List_Nil);
						} else {
							var _v2 = _v0.a;
							var _v3 = _v0.b;
							var _v4 = $author$project$Main$basicEnergyColor(item.bx);
							if (!_v4.$) {
								var color = _v4.a;
								return A2(
									$elm$html$Html$div,
									_List_fromArray(
										[
											A2($elm$html$Html$Attributes$style, 'width', '100%'),
											A2($elm$html$Html$Attributes$style, 'height', '100%'),
											A2($elm$html$Html$Attributes$style, 'background', color)
										]),
									_List_Nil);
							} else {
								return A2(
									$elm$html$Html$div,
									_List_fromArray(
										[
											A2($elm$html$Html$Attributes$style, 'width', '100%'),
											A2($elm$html$Html$Attributes$style, 'height', '100%'),
											A2($elm$html$Html$Attributes$style, 'display', 'flex'),
											A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
											A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
											A2($elm$html$Html$Attributes$style, 'font-size', '9px'),
											A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
											A2($elm$html$Html$Attributes$style, 'color', '#4a5568'),
											A2($elm$html$Html$Attributes$style, 'line-height', '1')
										]),
									_List_fromArray(
										[
											$elm$html$Html$text(
											$author$project$Main$abbreviateCardName(item.bx))
										]));
							}
						}
					}
				}()
				]));
	});
var $author$project$Main$viewAttachmentRect = F2(
	function (cache, item) {
		var maybeUrl = A3($author$project$Main$cachedThumbUrl, 240, cache, item);
		return A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'width', '34px'),
					A2($elm$html$Html$Attributes$style, 'height', '24px'),
					A2($elm$html$Html$Attributes$style, 'border-radius', '3px'),
					A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
					A2($elm$html$Html$Attributes$style, 'background-color', '#e2e8f0'),
					A2($elm$html$Html$Attributes$style, 'border', '1.5px solid rgba(255,255,255,0.85)'),
					A2($elm$html$Html$Attributes$style, 'box-shadow', '0 1px 3px rgba(0,0,0,0.35)'),
					A2($elm$html$Html$Attributes$style, 'overflow', 'hidden'),
					A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
					A2($elm$html$Html$Attributes$style, 'pointer-events', 'auto'),
					$elm$html$Html$Events$onClick(
					A2($author$project$Main$CardClicked, item.bt, item.bx))
				]),
			_List_fromArray(
				[
					function () {
					if (!maybeUrl.$) {
						var u = maybeUrl.a;
						return A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'width', '100%'),
									A2($elm$html$Html$Attributes$style, 'height', '100%'),
									A2($elm$html$Html$Attributes$style, 'background-image', 'url(\'' + (u + '\')')),
									A2($elm$html$Html$Attributes$style, 'background-size', '150%'),
									A2($elm$html$Html$Attributes$style, 'background-position', 'center 20%')
								]),
							_List_Nil);
					} else {
						return A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'width', '100%'),
									A2($elm$html$Html$Attributes$style, 'height', '100%'),
									A2($elm$html$Html$Attributes$style, 'display', 'flex'),
									A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
									A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
									A2($elm$html$Html$Attributes$style, 'font-size', '10px'),
									A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
									A2($elm$html$Html$Attributes$style, 'color', '#4a5568'),
									A2($elm$html$Html$Attributes$style, 'line-height', '1'),
									A2($elm$html$Html$Attributes$style, 'text-align', 'center')
								]),
							_List_fromArray(
								[
									$elm$html$Html$text(
									$author$project$Main$abbreviateCardName(item.bx))
								]));
					}
				}()
				]));
	});
var $author$project$Main$viewBenchCard = F7(
	function (upsideDown, cache, preEvos, cardAttachments, hpDamage, conditions, card) {
		var totalRotationDeg = upsideDown ? 180 : 0;
		var rotStyles = (!totalRotationDeg) ? _List_Nil : _List_fromArray(
			[
				A2(
				$elm$html$Html$Attributes$style,
				'transform',
				'rotate(' + ($elm$core$String$fromInt(totalRotationDeg) + 'deg)'))
			]);
		var maybeUrl = A3($author$project$Main$cachedThumbUrl, 360, cache, card);
		var cardStyles = _List_fromArray(
			[
				A2($elm$html$Html$Attributes$style, 'width', '100%'),
				A2($elm$html$Html$Attributes$style, 'height', '100%'),
				A2($elm$html$Html$Attributes$style, 'border-radius', '4px'),
				A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box'),
				A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
				$elm$html$Html$Events$onClick(
				A4($author$project$Main$stackClicked, cache, preEvos, cardAttachments, card))
			]);
		var cardDiv = function () {
			if (!maybeUrl.$) {
				var u = maybeUrl.a;
				return A4(
					$author$project$Main$pictureOverPlaceholder,
					_Utils_ap(cardStyles, rotStyles),
					card.bx,
					u,
					'center');
			} else {
				return A2(
					$author$project$Main$viewNoImageCard,
					_Utils_ap(cardStyles, rotStyles),
					card.bx);
			}
		}();
		var toolAttachments = A2(
			$elm$core$List$filter,
			function (a) {
				return !A2($author$project$Main$isEnergyAttachment, cache, a);
			},
			cardAttachments);
		var energyAttachments = A2(
			$elm$core$List$sortWith,
			F2(
				function (a, b) {
					var rank = function (x) {
						return (!_Utils_eq(
							$author$project$Main$basicEnergyImageUrl(x.bx),
							$elm$core$Maybe$Nothing)) ? 0 : 1;
					};
					var _v2 = A2(
						$elm$core$Basics$compare,
						rank(a),
						rank(b));
					if (_v2 === 1) {
						return A2($elm$core$Basics$compare, a.bx, b.bx);
					} else {
						var other = _v2;
						return other;
					}
				}),
			A2(
				$elm$core$List$filter,
				$author$project$Main$isEnergyAttachment(cache),
				cardAttachments));
		var groupedEnergies = A2(
			$author$project$Main$groupCardsBy,
			function ($) {
				return $.bx;
			},
			energyAttachments);
		var counterRotate = (!totalRotationDeg) ? _List_Nil : _List_fromArray(
			[
				A2(
				$elm$html$Html$Attributes$style,
				'transform',
				'rotate(' + ($elm$core$String$fromInt(-totalRotationDeg) + 'deg)'))
			]);
		var energyOverlay = $elm$core$List$isEmpty(groupedEnergies) ? _List_Nil : _List_fromArray(
			[
				A2(
				$elm$html$Html$div,
				_Utils_ap(
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'position', 'absolute'),
							A2($elm$html$Html$Attributes$style, 'bottom', '-9px'),
							A2($elm$html$Html$Attributes$style, 'left', '-9px'),
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'flex-direction', 'row'),
							A2($elm$html$Html$Attributes$style, 'gap', '3px')
						]),
					counterRotate),
				A2(
					$elm$core$List$map,
					function (_v1) {
						var item = _v1.a;
						var count = _v1.b;
						return A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'position', 'relative')
								]),
							A2(
								$elm$core$List$cons,
								A2($author$project$Main$viewAttachmentCircle, cache, item),
								(count > 1) ? _List_fromArray(
									[
										A2(
										$elm$html$Html$div,
										_List_fromArray(
											[
												A2($elm$html$Html$Attributes$style, 'position', 'absolute'),
												A2($elm$html$Html$Attributes$style, 'bottom', '-2px'),
												A2($elm$html$Html$Attributes$style, 'right', '-5px'),
												A2($elm$html$Html$Attributes$style, 'min-width', '12px'),
												A2($elm$html$Html$Attributes$style, 'height', '12px'),
												A2($elm$html$Html$Attributes$style, 'padding', '0 2px'),
												A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box'),
												A2($elm$html$Html$Attributes$style, 'border-radius', '6px'),
												A2($elm$html$Html$Attributes$style, 'background', 'white'),
												A2($elm$html$Html$Attributes$style, 'box-shadow', '0 0 3px 1px rgba(0,0,0,0.3)'),
												A2($elm$html$Html$Attributes$style, 'display', 'flex'),
												A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
												A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
												A2($elm$html$Html$Attributes$style, 'font-size', '9px'),
												A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
												A2($elm$html$Html$Attributes$style, 'color', '#1a202c'),
												A2($elm$html$Html$Attributes$style, 'line-height', '1'),
												A2($elm$html$Html$Attributes$style, 'pointer-events', 'none'),
												A2($elm$html$Html$Attributes$style, 'z-index', '1')
											]),
										_List_fromArray(
											[
												$elm$html$Html$text(
												$elm$core$String$fromInt(count))
											]))
									]) : _List_Nil));
					},
					groupedEnergies))
			]);
		var toolOverlay = $elm$core$List$isEmpty(toolAttachments) ? _List_Nil : _List_fromArray(
			[
				A2(
				$elm$html$Html$div,
				_Utils_ap(
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'position', 'absolute'),
							A2($elm$html$Html$Attributes$style, 'top', '25%'),
							A2($elm$html$Html$Attributes$style, 'left', '-10px'),
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
							A2($elm$html$Html$Attributes$style, 'gap', '2px')
						]),
					counterRotate),
				A2(
					$elm$core$List$map,
					$author$project$Main$viewAttachmentRect(cache),
					toolAttachments))
			]);
		var statusTokens = A2(
			$elm$core$List$filterMap,
			$elm$core$Basics$identity,
			_List_fromArray(
				[
					A2($elm$core$List$member, 'Asleep', conditions) ? $elm$core$Maybe$Just(
					_Utils_Tuple3('zZ', '#3182ce', '0 0 2px rgba(0,0,0,0.85), 0 0 2px rgba(0,0,0,0.85)')) : $elm$core$Maybe$Nothing,
					A2($elm$core$List$member, 'Confused', conditions) ? $elm$core$Maybe$Just(
					_Utils_Tuple3('?', '#805ad5', '0 0 2px rgba(0,0,0,0.85), 0 0 2px rgba(0,0,0,0.85)')) : $elm$core$Maybe$Nothing,
					A2($elm$core$List$member, 'Paralyzed', conditions) ? $elm$core$Maybe$Just(
					_Utils_Tuple3('⚡', '#ecc94b', '0 0 2px rgba(0,0,0,0.85), 0 0 2px rgba(0,0,0,0.85)')) : $elm$core$Maybe$Nothing,
					A2($elm$core$List$member, 'Burned', conditions) ? $elm$core$Maybe$Just(
					_Utils_Tuple3('🔥', '#a82222', '0 0 2px rgba(0,0,0,0.85), 0 0 2px rgba(0,0,0,0.85)')) : $elm$core$Maybe$Nothing,
					A2($elm$core$List$member, 'Poisoned', conditions) ? $elm$core$Maybe$Just(
					_Utils_Tuple3('☠️', '#2f855a', '0 0 2px rgba(0,0,0,0.85), 0 0 2px rgba(0,0,0,0.85)')) : $elm$core$Maybe$Nothing
				]));
		var statusOverlay = $elm$core$List$isEmpty(statusTokens) ? _List_Nil : _List_fromArray(
			[
				A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'position', 'absolute'),
						A2($elm$html$Html$Attributes$style, 'top', 'calc(25% + 32px)'),
						A2($elm$html$Html$Attributes$style, 'right', '2px'),
						A2($elm$html$Html$Attributes$style, 'display', 'flex'),
						A2($elm$html$Html$Attributes$style, 'flex-direction', 'row'),
						A2($elm$html$Html$Attributes$style, 'justify-content', 'flex-end'),
						A2($elm$html$Html$Attributes$style, 'gap', '2px')
					]),
				A2(
					$elm$core$List$map,
					function (_v0) {
						var emoji = _v0.a;
						var color = _v0.b;
						var glow = _v0.c;
						return A2(
							$elm$html$Html$div,
							_Utils_ap(
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'background', color),
										A2($elm$html$Html$Attributes$style, 'color', 'white'),
										A2($elm$html$Html$Attributes$style, 'border-radius', '50%'),
										A2($elm$html$Html$Attributes$style, 'width', '28px'),
										A2($elm$html$Html$Attributes$style, 'height', '28px'),
										A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
										A2($elm$html$Html$Attributes$style, 'overflow', 'hidden'),
										A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box'),
										A2($elm$html$Html$Attributes$style, 'font-size', '0.9rem'),
										A2($elm$html$Html$Attributes$style, 'font-weight', '800'),
										A2($elm$html$Html$Attributes$style, 'text-shadow', glow),
										A2($elm$html$Html$Attributes$style, 'display', 'flex'),
										A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
										A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
										A2($elm$html$Html$Attributes$style, 'pointer-events', 'none'),
										A2($elm$html$Html$Attributes$style, 'border', '1.5px solid rgba(255,255,255,0.85)'),
										A2($elm$html$Html$Attributes$style, 'box-shadow', '0 1px 3px rgba(0,0,0,0.35)')
									]),
								counterRotate),
							_List_fromArray(
								[
									$elm$html$Html$text(emoji)
								]));
					},
					statusTokens))
			]);
		var damageOverlay = (hpDamage > 0) ? _List_fromArray(
			[
				A2(
				$elm$html$Html$div,
				_Utils_ap(
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'position', 'absolute'),
							A2($elm$html$Html$Attributes$style, 'top', '25%'),
							A2($elm$html$Html$Attributes$style, 'right', '2px'),
							A2($elm$html$Html$Attributes$style, 'background', '#d69e2e'),
							A2($elm$html$Html$Attributes$style, 'color', 'white'),
							A2($elm$html$Html$Attributes$style, 'border-radius', '50%'),
							A2($elm$html$Html$Attributes$style, 'width', '28px'),
							A2($elm$html$Html$Attributes$style, 'height', '28px'),
							A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box'),
							A2($elm$html$Html$Attributes$style, 'font-size', '0.65rem'),
							A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
							A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
							A2($elm$html$Html$Attributes$style, 'pointer-events', 'none'),
							A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
							A2($elm$html$Html$Attributes$style, 'border', '1.5px solid rgba(255,255,255,0.85)'),
							A2($elm$html$Html$Attributes$style, 'text-shadow', '0 0 3px rgba(0,0,0,0.9), 0 1px 3px rgba(0,0,0,0.9)')
						]),
					counterRotate),
				_List_fromArray(
					[
						$elm$html$Html$text(
						$elm$core$String$fromInt(hpDamage))
					]))
			]) : _List_Nil;
		var overlayItems = _Utils_ap(
			energyOverlay,
			_Utils_ap(
				toolOverlay,
				_Utils_ap(statusOverlay, damageOverlay)));
		var rotatedOverlays = $elm$core$List$isEmpty(overlayItems) ? _List_Nil : _List_fromArray(
			[
				A2(
				$elm$html$Html$div,
				_Utils_ap(
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'position', 'absolute'),
							A2($elm$html$Html$Attributes$style, 'top', '0'),
							A2($elm$html$Html$Attributes$style, 'left', '0'),
							A2($elm$html$Html$Attributes$style, 'width', '100%'),
							A2($elm$html$Html$Attributes$style, 'height', '100%'),
							A2($elm$html$Html$Attributes$style, 'pointer-events', 'none')
						]),
					rotStyles),
				overlayItems)
			]);
		return A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'position', 'relative'),
					A2($elm$html$Html$Attributes$style, 'width', $author$project$Main$cardW),
					A2($elm$html$Html$Attributes$style, 'height', $author$project$Main$cardH),
					A2($elm$html$Html$Attributes$style, 'flex-shrink', '0')
				]),
			A2($elm$core$List$cons, cardDiv, rotatedOverlays));
	});
var $author$project$Main$KnownPlayCard = function (a) {
	return {$: 0, a: a};
};
var $author$project$Main$UnknownPlayCards = function (a) {
	return {$: 1, a: a};
};
var $author$project$Main$collapseUnknowns = function (cards) {
	var unknownCount = $elm$core$List$length(
		A2(
			$elm$core$List$filter,
			$elm$core$Basics$eq($elm$core$Maybe$Nothing),
			cards));
	var known = A2(
		$elm$core$List$filterMap,
		$elm$core$Maybe$map($author$project$Main$KnownPlayCard),
		cards);
	return (unknownCount > 0) ? A2(
		$elm$core$List$cons,
		$author$project$Main$UnknownPlayCards(unknownCount),
		known) : known;
};
var $author$project$Main$viewKnownCardThumb = F3(
	function (upsideDown, cache, card) {
		var maybeUrl = A3($author$project$Main$cachedThumbUrl, 240, cache, card);
		var baseStyles = _Utils_ap(
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'width', $author$project$Main$cardW),
					A2($elm$html$Html$Attributes$style, 'height', $author$project$Main$cardH),
					A2($elm$html$Html$Attributes$style, 'border-radius', '4px'),
					A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
					A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box'),
					A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
					$elm$html$Html$Events$onClick(
					A2($author$project$Main$CardClicked, card.bt, card.bx))
				]),
			upsideDown ? _List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'transform', 'rotate(180deg)')
				]) : _List_Nil);
		if (!maybeUrl.$) {
			var imageUrl = maybeUrl.a;
			return A4($author$project$Main$pictureOverPlaceholder, baseStyles, card.bx, imageUrl, 'center');
		} else {
			return A2($author$project$Main$viewNoImageCard, baseStyles, card.bx);
		}
	});
var $author$project$Main$viewPlayerPlayInfo = F7(
	function (cache, upsideDown, isTookPrize, playedLabel, color, playerCards, maybePlayedCard) {
		var viewPlayItem = function (item) {
			if (!item.$) {
				var card = item.a;
				return A3($author$project$Main$viewKnownCardThumb, upsideDown, cache, card);
			} else {
				var n = item.a;
				return A4($author$project$Main$viewUnknownCardBack, $author$project$Main$cardW, $author$project$Main$cardH, upsideDown, n);
			}
		};
		var labeledGroup = F2(
			function (label, cards) {
				return A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
							A2($elm$html$Html$Attributes$style, 'gap', '0.3rem'),
							A2($elm$html$Html$Attributes$style, 'flex-shrink', '0')
						]),
					_List_fromArray(
						[
							A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'font-size', '0.7rem'),
									A2($elm$html$Html$Attributes$style, 'font-weight', '600'),
									A2($elm$html$Html$Attributes$style, 'color', color),
									A2($elm$html$Html$Attributes$style, 'line-height', '1')
								]),
							_List_fromArray(
								[
									$elm$html$Html$text(label)
								])),
							A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'display', 'flex'),
									A2($elm$html$Html$Attributes$style, 'gap', '0.35rem')
								]),
							A2(
								$elm$core$List$map,
								viewPlayItem,
								$author$project$Main$collapseUnknowns(cards)))
						]));
			});
		var optionalGroup = F2(
			function (label, cards) {
				return $elm$core$List$isEmpty(cards) ? _List_Nil : _List_fromArray(
					[
						A2(labeledGroup, label, cards)
					]);
			});
		var cardGroups = isTookPrize ? A2(optionalGroup, 'Prizes taken', playerCards.ar) : _Utils_ap(
			function () {
				if (!maybePlayedCard.$) {
					var card = maybePlayedCard.a;
					return _List_fromArray(
						[
							A2(
							labeledGroup,
							playedLabel,
							_List_fromArray(
								[
									$elm$core$Maybe$Just(card)
								]))
						]);
				} else {
					return _List_Nil;
				}
			}(),
			_Utils_ap(
				A2(optionalGroup, 'Discarded', playerCards.aP),
				_Utils_ap(
					A2(optionalGroup, 'Shuffled', playerCards.bD),
					_Utils_ap(
						A2(optionalGroup, 'Drawn', playerCards.ar),
						A2(optionalGroup, 'Benched', playerCards.bl)))));
		return $elm$core$List$isEmpty(cardGroups) ? $elm$html$Html$text('') : A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'display', 'flex'),
					A2($elm$html$Html$Attributes$style, 'flex-direction', 'row'),
					A2($elm$html$Html$Attributes$style, 'align-items', 'flex-start'),
					A2($elm$html$Html$Attributes$style, 'gap', '0.5rem'),
					A2($elm$html$Html$Attributes$style, 'overflow-x', 'auto'),
					$elm$html$Html$Attributes$class('play-info-scroll')
				]),
			cardGroups);
	});
var $author$project$Main$withInstanceMarker = F2(
	function (maybeIid, inner) {
		if (!maybeIid.$) {
			var iid = maybeIid.a;
			return A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2(
						$elm$html$Html$Attributes$attribute,
						'data-iid',
						$elm$core$String$fromInt(iid)),
						A2($elm$html$Html$Attributes$style, 'display', 'contents')
					]),
				_List_fromArray(
					[inner]));
		} else {
			return inner;
		}
	});
var $author$project$Main$viewActiveZone = F9(
	function (players, cache, flipOpponent, maybeStadium, instances, attachments, damageState, conditions, maybePlay) {
		var stadiumSlot = function (maybeEntry) {
			if (!maybeEntry.$) {
				var _v5 = maybeEntry.a;
				var cards = _v5.a;
				var upsideDown = _v5.b;
				var shadowColor = _v5.c;
				var pair = $elm$core$List$length(cards) > 1;
				var cardBox = function (card) {
					return A2(
						$elm$html$Html$div,
						_Utils_ap(
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'width', $author$project$Main$cardW),
									A2($elm$html$Html$Attributes$style, 'height', $author$project$Main$cardH),
									A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
									A2($elm$html$Html$Attributes$style, 'overflow', 'hidden')
								]),
							pair ? _List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'pointer-events', 'none')
								]) : _List_Nil),
						_List_fromArray(
							[
								A7($author$project$Main$viewBenchCard, upsideDown, cache, _List_Nil, _List_Nil, 0, _List_Nil, card)
							]));
				};
				return A2(
					$elm$html$Html$div,
					_Utils_ap(
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'display', 'flex'),
								A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
								A2($elm$html$Html$Attributes$style, 'border-radius', '4px'),
								A2($elm$html$Html$Attributes$style, 'box-shadow', '0 0 0 4px ' + shadowColor),
								A2($elm$html$Html$Attributes$style, 'overflow', 'hidden')
							]),
						pair ? _List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
								$elm$html$Html$Events$onClick(
								$author$project$Main$HalvesClicked(cards))
							]) : _List_Nil),
					A2($elm$core$List$map, cardBox, cards));
			} else {
				return A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'width', $author$project$Main$cardW),
							A2($elm$html$Html$Attributes$style, 'height', $author$project$Main$cardH),
							A2($elm$html$Html$Attributes$style, 'border-radius', '4px'),
							A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
							A2($elm$html$Html$Attributes$style, 'border', '2px dashed #cbd5e0'),
							A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box')
						]),
					_List_Nil);
			}
		};
		var red = players.fS;
		var stadiumEntry = function () {
			if (!maybeStadium.$) {
				var s = maybeStadium.a;
				var upsideDown = flipOpponent && (!_Utils_eq(s.f, red));
				var borderColor = _Utils_eq(s.f, red) ? 'rgba(44, 82, 130, 0.45)' : 'rgba(197, 48, 48, 0.45)';
				return $elm$core$Maybe$Just(
					_Utils_Tuple3(
						$author$project$Main$stadiumCardsInOrder(s),
						upsideDown,
						borderColor));
			} else {
				return $elm$core$Maybe$Nothing;
			}
		}();
		var activeCard = F2(
			function (upsideDown, activePlayer) {
				var _v2 = A2($author$project$Instances$activeSlot, instances, activePlayer);
				if (!_v2.$) {
					var instance = _v2.a.aR;
					var card = _v2.a.j;
					var maybeIid = $elm$core$Maybe$Just(instance);
					var hp = A2(
						$elm$core$Maybe$withDefault,
						0,
						A2(
							$elm$core$Maybe$andThen,
							function (iid) {
								return A2($elm$core$Dict$get, iid, damageState);
							},
							maybeIid));
					var conds = A2(
						$elm$core$Maybe$withDefault,
						_List_Nil,
						A2(
							$elm$core$Maybe$map,
							$author$project$Main$lookupConditions(conditions),
							maybeIid));
					var atts = A2(
						$elm$core$Maybe$withDefault,
						_List_Nil,
						A2(
							$elm$core$Maybe$map,
							$author$project$Main$lookupAttachments(attachments),
							maybeIid));
					return A2(
						$author$project$Main$withInstanceMarker,
						maybeIid,
						A7(
							$author$project$Main$viewBenchCard,
							upsideDown,
							cache,
							A2(
								$elm$core$Maybe$withDefault,
								_List_Nil,
								A2(
									$elm$core$Maybe$map,
									$author$project$Instances$preEvolutions(instances),
									maybeIid)),
							atts,
							hp,
							conds,
							card));
				} else {
					return A2(
						$elm$html$Html$div,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'width', $author$project$Main$cardW),
								A2($elm$html$Html$Attributes$style, 'height', $author$project$Main$cardH),
								A2($elm$html$Html$Attributes$style, 'border-radius', '4px'),
								A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
								A2($elm$html$Html$Attributes$style, 'border', '2px dashed #cbd5e0'),
								A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box')
							]),
						_List_Nil);
				}
			});
		return A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'display', 'flex'),
					A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
					A2($elm$html$Html$Attributes$style, 'gap', '0.35rem'),
					A2($elm$html$Html$Attributes$style, 'min-width', '0'),
					A2($elm$html$Html$Attributes$style, 'padding-bottom', '1rem')
				]),
			_List_fromArray(
				[
					A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
							A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
							A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
							A2($elm$html$Html$Attributes$style, 'gap', '0.2rem'),
							A2($elm$html$Html$Attributes$style, 'visibility', 'hidden')
						]),
					_List_fromArray(
						[
							A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'font-size', '0.7rem'),
									A2($elm$html$Html$Attributes$style, 'writing-mode', 'vertical-rl'),
									A2($elm$html$Html$Attributes$style, 'max-height', '80px')
								]),
							_List_fromArray(
								[
									$elm$html$Html$text('X')
								])),
							A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'font-size', '0.65rem')
								]),
							_List_fromArray(
								[
									$elm$html$Html$text('(0)')
								]))
						])),
					function () {
					var isTookPrize = A2(
						$elm$core$Maybe$withDefault,
						false,
						A2($elm$core$Maybe$map, $author$project$Main$isTookPrizePlay, maybePlay));
					var redPlay = function () {
						if (!maybePlay.$) {
							var play = maybePlay.a;
							var redPlayedCard = _Utils_eq(play.f, red) ? play.j : $elm$core$Maybe$Nothing;
							return A7(
								$author$project$Main$viewPlayerPlayInfo,
								cache,
								false,
								isTookPrize,
								$author$project$Main$playLabelOf(play),
								'#2c5282',
								play.fS,
								redPlayedCard);
						} else {
							return $elm$html$Html$text('');
						}
					}();
					var bluePlay = function () {
						if (!maybePlay.$) {
							var play = maybePlay.a;
							var bluePlayedCard = (!_Utils_eq(play.f, red)) ? play.j : $elm$core$Maybe$Nothing;
							return A7(
								$author$project$Main$viewPlayerPlayInfo,
								cache,
								flipOpponent,
								isTookPrize,
								$author$project$Main$playLabelOf(play),
								'#c53030',
								play.eG,
								bluePlayedCard);
						} else {
							return $elm$html$Html$text('');
						}
					}();
					return A2(
						$elm$html$Html$div,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'display', 'grid'),
								A2($elm$html$Html$Attributes$style, 'grid-template-columns', 'minmax(0,1fr) 72px auto 72px minmax(0,1fr)'),
								A2($elm$html$Html$Attributes$style, 'grid-template-rows', $author$project$Main$activeRowH + (' ' + $author$project$Main$activeRowH)),
								A2($elm$html$Html$Attributes$style, 'row-gap', '0.4rem'),
								A2($elm$html$Html$Attributes$style, 'align-items', 'end'),
								A2($elm$html$Html$Attributes$style, 'flex', '1'),
								A2($elm$html$Html$Attributes$style, 'min-width', '0')
							]),
						_List_fromArray(
							[
								A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'grid-column', '1'),
										A2($elm$html$Html$Attributes$style, 'grid-row', '1 / 3'),
										A2($elm$html$Html$Attributes$style, 'align-self', 'center'),
										A2($elm$html$Html$Attributes$style, 'display', 'flex'),
										A2($elm$html$Html$Attributes$style, 'justify-content', 'flex-end'),
										A2($elm$html$Html$Attributes$style, 'align-items', 'center')
									]),
								_List_fromArray(
									[
										stadiumSlot(stadiumEntry)
									])),
								A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'grid-column', '3'),
										A2($elm$html$Html$Attributes$style, 'grid-row', '1')
									]),
								_List_fromArray(
									[
										A2(activeCard, flipOpponent, players.eG)
									])),
								A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'grid-column', '3'),
										A2($elm$html$Html$Attributes$style, 'grid-row', '2')
									]),
								_List_fromArray(
									[
										A2(activeCard, false, players.fS)
									])),
								A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'grid-column', '5'),
										A2($elm$html$Html$Attributes$style, 'grid-row', '1'),
										A2($elm$html$Html$Attributes$style, 'overflow', 'hidden'),
										A2($elm$html$Html$Attributes$style, 'min-width', '0')
									]),
								_List_fromArray(
									[bluePlay])),
								A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'grid-column', '5'),
										A2($elm$html$Html$Attributes$style, 'grid-row', '2'),
										A2($elm$html$Html$Attributes$style, 'overflow', 'hidden'),
										A2($elm$html$Html$Attributes$style, 'min-width', '0')
									]),
								_List_fromArray(
									[redPlay]))
							]));
				}()
				]));
	});
var $author$project$Main$GoToGroup = F2(
	function (a, b) {
		return {$: 18, a: a, b: b};
	});
var $elm$html$Html$Attributes$boolProperty = F2(
	function (key, bool) {
		return A2(
			_VirtualDom_property,
			key,
			$elm$json$Json$Encode$bool(bool));
	});
var $elm$html$Html$Attributes$disabled = $elm$html$Html$Attributes$boolProperty('disabled');
var $author$project$Main$attentionChip = F8(
	function (color, symbol, _v0, count, places, here, hereCount, details) {
		var singular = _v0.a;
		var plural = _v0.b;
		if ($elm$core$List$isEmpty(places)) {
			return $elm$core$Maybe$Nothing;
		} else {
			var step = F2(
				function (arrow, target) {
					var common = _List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'width', '26px'),
							A2($elm$html$Html$Attributes$style, 'height', '26px'),
							A2($elm$html$Html$Attributes$style, 'padding', '0'),
							A2($elm$html$Html$Attributes$style, 'border', 'none'),
							A2($elm$html$Html$Attributes$style, 'border-radius', '50%'),
							A2($elm$html$Html$Attributes$style, 'background', 'transparent'),
							A2($elm$html$Html$Attributes$style, 'font-size', '1.2rem'),
							A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
							A2($elm$html$Html$Attributes$style, 'line-height', '1'),
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
							A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
							A2($elm$html$Html$Attributes$style, 'appearance', 'none'),
							A2($elm$html$Html$Attributes$style, '-webkit-appearance', 'none')
						]);
					if (!target.$) {
						var _v2 = target.a;
						var section = _v2.a;
						var group = _v2.b;
						return A2(
							$elm$html$Html$button,
							_Utils_ap(
								common,
								_List_fromArray(
									[
										$elm$html$Html$Events$onClick(
										A2($author$project$Main$GoToGroup, section, group)),
										A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
										A2($elm$html$Html$Attributes$style, 'color', color)
									])),
							_List_fromArray(
								[
									$elm$html$Html$text(arrow)
								]));
					} else {
						return A2(
							$elm$html$Html$button,
							_Utils_ap(
								common,
								_List_fromArray(
									[
										$elm$html$Html$Attributes$disabled(true),
										A2($elm$html$Html$Attributes$style, 'color', '#cbd5e0')
									])),
							_List_fromArray(
								[
									$elm$html$Html$text(arrow)
								]));
					}
				});
			var popover = A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						$elm$html$Html$Attributes$class('attn-tip'),
						A2($elm$html$Html$Attributes$style, 'border-left', '4px solid ' + color)
					]),
				A2(
					$elm$core$List$cons,
					A2(
						$elm$html$Html$div,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
								A2($elm$html$Html$Attributes$style, 'margin-bottom', '0.4rem'),
								A2($elm$html$Html$Attributes$style, 'color', color)
							]),
						_List_fromArray(
							[
								$elm$html$Html$text(
								$elm$core$String$fromInt(count) + (' ' + (((count === 1) ? singular : plural) + (' in all' + ((hereCount > 0) ? (', ' + ($elm$core$String$fromInt(hereCount) + ' in this step:')) : ', none in this step')))))
							])),
					A2(
						$elm$core$List$map,
						function (line) {
							return A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'margin-bottom', '0.4rem')
									]),
								_List_fromArray(
									[
										$elm$html$Html$text(line)
									]));
						},
						details)));
			var before = $elm$core$List$head(
				$elm$core$List$reverse(
					A2(
						$elm$core$List$filter,
						function (p) {
							return !A2($elm$core$Basics$compare, p, here);
						},
						places)));
			var after = $elm$core$List$head(
				A2(
					$elm$core$List$filter,
					function (p) {
						return A2($elm$core$Basics$compare, p, here) === 2;
					},
					places));
			return $elm$core$Maybe$Just(
				A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							$elm$html$Html$Attributes$class('attn'),
							A2($elm$html$Html$Attributes$style, 'position', 'relative'),
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
							A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
							A2($elm$html$Html$Attributes$style, 'gap', '0.1rem'),
							A2($elm$html$Html$Attributes$style, 'cursor', 'help')
						]),
					_List_fromArray(
						[
							A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'display', 'flex'),
									A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
									A2($elm$html$Html$Attributes$style, 'gap', '0.15rem')
								]),
							_List_fromArray(
								[
									A2(step, '‹', before),
									A2(
									$elm$html$Html$div,
									_List_fromArray(
										[
											A2($elm$html$Html$Attributes$style, 'position', 'relative'),
											A2($elm$html$Html$Attributes$style, 'width', '44px'),
											A2($elm$html$Html$Attributes$style, 'height', '44px'),
											A2($elm$html$Html$Attributes$style, 'border-radius', '50%'),
											A2($elm$html$Html$Attributes$style, 'background', color),
											A2($elm$html$Html$Attributes$style, 'color', 'white'),
											A2($elm$html$Html$Attributes$style, 'display', 'flex'),
											A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
											A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
											A2($elm$html$Html$Attributes$style, 'font-size', '1rem'),
											A2($elm$html$Html$Attributes$style, 'font-weight', '800')
										]),
									_List_fromArray(
										[
											$elm$html$Html$text(
											_Utils_ap(
												symbol,
												$elm$core$String$fromInt(count))),
											(hereCount > 0) ? A2(
											$elm$html$Html$div,
											_List_fromArray(
												[
													A2($elm$html$Html$Attributes$style, 'position', 'absolute'),
													A2($elm$html$Html$Attributes$style, 'top', '-5px'),
													A2($elm$html$Html$Attributes$style, 'right', '-5px'),
													A2($elm$html$Html$Attributes$style, 'min-width', '18px'),
													A2($elm$html$Html$Attributes$style, 'height', '18px'),
													A2($elm$html$Html$Attributes$style, 'padding', '0 3px'),
													A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box'),
													A2($elm$html$Html$Attributes$style, 'border-radius', '9px'),
													A2($elm$html$Html$Attributes$style, 'background', 'white'),
													A2($elm$html$Html$Attributes$style, 'color', color),
													A2($elm$html$Html$Attributes$style, 'border', '2px solid ' + color),
													A2($elm$html$Html$Attributes$style, 'font-size', '0.65rem'),
													A2($elm$html$Html$Attributes$style, 'font-weight', '800'),
													A2($elm$html$Html$Attributes$style, 'display', 'flex'),
													A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
													A2($elm$html$Html$Attributes$style, 'justify-content', 'center')
												]),
											_List_fromArray(
												[
													$elm$html$Html$text(
													$elm$core$String$fromInt(hereCount))
												])) : $elm$html$Html$text('')
										])),
									A2(step, '›', after)
								])),
							popover
						])));
		}
	});
var $author$project$Main$viewAttention = F3(
	function (maybeGroup, places, here) {
		var undecided = A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2(
				$elm$core$Maybe$map,
				function (g) {
					return A2(
						$elm$core$List$filter,
						A2(
							$elm$core$Basics$composeL,
							$elm$core$Basics$not,
							function ($) {
								return $.gK;
							}),
						g.eM);
				},
				maybeGroup));
		var problems = A2(
			$elm$core$Maybe$withDefault,
			_List_Nil,
			A2(
				$elm$core$Maybe$map,
				function ($) {
					return $.fO;
				},
				maybeGroup));
		var guessSlot = function (cp) {
			return A2(
				$elm$core$Maybe$withDefault,
				'?',
				A2(
					$elm$core$Maybe$map,
					function ($) {
						return $.ht;
					},
					$elm$core$List$head(
						A2(
							$elm$core$List$filter,
							function (c) {
								return _Utils_eq(c.aR, cp.gW);
							},
							cp.gA))));
		};
		return A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'flex', '1'),
					A2($elm$html$Html$Attributes$style, 'align-self', 'stretch'),
					A2($elm$html$Html$Attributes$style, 'display', 'flex'),
					A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
					A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
					A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
					A2($elm$html$Html$Attributes$style, 'gap', '1rem'),
					A2($elm$html$Html$Attributes$style, 'min-height', '0'),
					A2($elm$html$Html$Attributes$style, 'padding', '0.9rem 0')
				]),
			A2(
				$elm$core$List$filterMap,
				$elm$core$Basics$identity,
				_List_fromArray(
					[
						A8(
						$author$project$Main$attentionChip,
						'#dd6b20',
						'?',
						_Utils_Tuple2('ambiguity', 'ambiguities'),
						places.d8,
						places.d7,
						here,
						$elm$core$List$length(undecided),
						A2(
							$elm$core$List$map,
							function (cp) {
								return cp.fr + (' Assumed ' + (guessSlot(cp) + '. Choose in the log on the right.'));
							},
							undecided)),
						A8(
						$author$project$Main$attentionChip,
						'#c53030',
						'⚠',
						_Utils_Tuple2('inconsistency', 'inconsistencies'),
						places.ed,
						places.fO,
						here,
						$elm$core$List$length(problems),
						A2(
							$elm$core$List$map,
							function ($) {
								return $.g5;
							},
							problems))
					])));
	});
var $author$project$Main$viewBenchRow = F8(
	function (upsideDown, cache, bgColor, instances, attachments, damageState, player, slots) {
		return A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'display', 'flex'),
					A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
					A2($elm$html$Html$Attributes$style, 'gap', '0.35rem'),
					A2($elm$html$Html$Attributes$style, 'min-width', '0')
				]),
			_List_fromArray(
				[
					A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
							A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
							A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
							A2($elm$html$Html$Attributes$style, 'gap', '0.2rem'),
							A2($elm$html$Html$Attributes$style, 'visibility', 'hidden')
						]),
					_List_fromArray(
						[
							A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'font-size', '0.7rem'),
									A2($elm$html$Html$Attributes$style, 'writing-mode', 'vertical-rl'),
									A2($elm$html$Html$Attributes$style, 'max-height', '80px')
								]),
							_List_fromArray(
								[
									$elm$html$Html$text('X')
								])),
							A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'font-size', '0.65rem')
								]),
							_List_fromArray(
								[
									$elm$html$Html$text('(0)')
								]))
						])),
					A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
							A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
							A2($elm$html$Html$Attributes$style, 'gap', '14px'),
							A2($elm$html$Html$Attributes$style, 'overflow-x', 'auto'),
							A2($elm$html$Html$Attributes$style, 'flex', '1'),
							A2($elm$html$Html$Attributes$style, 'min-width', '0'),
							A2($elm$html$Html$Attributes$style, 'min-height', $author$project$Main$cardH),
							A2($elm$html$Html$Attributes$style, 'padding', '10px 10px 14px 14px'),
							A2($elm$html$Html$Attributes$style, 'background', bgColor),
							A2($elm$html$Html$Attributes$style, 'border-radius', '6px')
						]),
					A2(
						$elm$core$List$map,
						function (slot) {
							var iid = slot.aR;
							var hp = A2(
								$elm$core$Maybe$withDefault,
								0,
								A2($elm$core$Dict$get, iid, damageState));
							var atts = A2($author$project$Main$lookupAttachments, attachments, iid);
							return A2(
								$author$project$Main$withInstanceMarker,
								$elm$core$Maybe$Just(iid),
								A7(
									$author$project$Main$viewBenchCard,
									upsideDown,
									cache,
									A2($author$project$Instances$preEvolutions, instances, slot.aR),
									atts,
									hp,
									_List_Nil,
									slot.j));
						},
						slots))
				]));
	});
var $author$project$Main$handCardH = 'calc(14vh * 0.60)';
var $author$project$Main$handCardW = 'calc(14vh * 0.86)';
var $author$project$Main$viewHandCard = F4(
	function (upsideDown, color, imageFor, maybeCard) {
		var rotationStyles = upsideDown ? _List_fromArray(
			[
				A2($elm$html$Html$Attributes$style, 'transform', 'rotate(180deg)')
			]) : _List_Nil;
		var radius = '4px';
		var baseStyles = _List_fromArray(
			[
				A2($elm$html$Html$Attributes$style, 'width', $author$project$Main$handCardW),
				A2($elm$html$Html$Attributes$style, 'height', $author$project$Main$handCardH),
				A2($elm$html$Html$Attributes$style, 'border-radius', radius),
				A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
				A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box')
			]);
		if (!maybeCard.$) {
			var card = maybeCard.a;
			var _v1 = imageFor(maybeCard);
			if (!_v1.$) {
				var imageUrl = _v1.a;
				return A4(
					$author$project$Main$pictureOverPlaceholder,
					_Utils_ap(
						baseStyles,
						_Utils_ap(
							rotationStyles,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
									$elm$html$Html$Events$onClick(
									A2($author$project$Main$CardClicked, card.bt, card.bx))
								]))),
					card.bx,
					imageUrl,
					'top center');
			} else {
				return A2(
					$author$project$Main$viewNoImageCard,
					_Utils_ap(
						baseStyles,
						_Utils_ap(
							rotationStyles,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
									$elm$html$Html$Events$onClick(
									A2($author$project$Main$CardClicked, card.bt, card.bx))
								]))),
					card.bx);
			}
		} else {
			return A2(
				$elm$html$Html$div,
				_Utils_ap(
					baseStyles,
					_Utils_ap(
						rotationStyles,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'background', '#bfdbfe'),
								A2($elm$html$Html$Attributes$style, 'border', '2px solid #1e40af')
							]))),
				_List_Nil);
		}
	});
var $author$project$Main$viewHandRow = F6(
	function (playerName, upsideDown, color, alignItems, cards, imageFor) {
		return A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'display', 'flex'),
					A2($elm$html$Html$Attributes$style, 'align-items', alignItems),
					A2($elm$html$Html$Attributes$style, 'gap', '0.35rem'),
					A2($elm$html$Html$Attributes$style, 'min-height', $author$project$Main$handCardH),
					A2($elm$html$Html$Attributes$style, 'min-width', '0')
				]),
			_List_fromArray(
				[
					A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'display', 'flex'),
							A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
							A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
							A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
							A2($elm$html$Html$Attributes$style, 'gap', '0.2rem')
						]),
					_List_fromArray(
						[
							A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'font-size', '0.7rem'),
									A2($elm$html$Html$Attributes$style, 'font-weight', '600'),
									A2($elm$html$Html$Attributes$style, 'color', color),
									A2($elm$html$Html$Attributes$style, 'writing-mode', 'vertical-rl'),
									A2($elm$html$Html$Attributes$style, 'transform', 'rotate(180deg)'),
									A2($elm$html$Html$Attributes$style, 'overflow', 'hidden'),
									A2($elm$html$Html$Attributes$style, 'white-space', 'nowrap'),
									A2($elm$html$Html$Attributes$style, 'max-height', '80px')
								]),
							_List_fromArray(
								[
									$elm$html$Html$text(playerName)
								])),
							A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'font-size', '0.65rem'),
									A2($elm$html$Html$Attributes$style, 'font-weight', '600'),
									A2($elm$html$Html$Attributes$style, 'color', color)
								]),
							_List_fromArray(
								[
									$elm$html$Html$text(
									'(' + ($elm$core$String$fromInt(
										$elm$core$List$length(cards)) + ')'))
								]))
						])),
					A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'overflow-x', 'auto'),
							A2($elm$html$Html$Attributes$style, 'flex', '1'),
							A2($elm$html$Html$Attributes$style, 'min-width', '0'),
							A2($elm$html$Html$Attributes$style, 'min-height', $author$project$Main$handCardH),
							(alignItems === 'flex-end') ? A2($elm$html$Html$Attributes$style, 'padding-top', '4px') : A2($elm$html$Html$Attributes$style, 'padding-bottom', '4px')
						]),
					_List_fromArray(
						[
							A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									A2($elm$html$Html$Attributes$style, 'display', 'flex'),
									A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
									A2($elm$html$Html$Attributes$style, 'gap', '0.35rem'),
									A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
									A2($elm$html$Html$Attributes$style, 'margin', '0 auto'),
									A2($elm$html$Html$Attributes$style, 'width', 'fit-content')
								]),
							A2(
								$elm$core$List$map,
								function (item) {
									if (!item.$) {
										var card = item.a;
										return A4(
											$author$project$Main$viewHandCard,
											upsideDown,
											color,
											imageFor,
											$elm$core$Maybe$Just(card));
									} else {
										var n = item.a;
										return A4($author$project$Main$viewUnknownCardBack, $author$project$Main$handCardW, $author$project$Main$handCardH, upsideDown, n);
									}
								},
								$author$project$Main$collapseUnknowns(cards)))
						]))
				]));
	});
var $author$project$Main$DeckClicked = function (a) {
	return {$: 21, a: a};
};
var $author$project$Main$DiscardClicked = function (a) {
	return {$: 20, a: a};
};
var $author$project$Main$PrizesClicked = function (a) {
	return {$: 24, a: a};
};
var $author$project$Main$viewPileStack = F5(
	function (maybeClick, label, count, bgColor, textColor) {
		return A2(
			$elm$html$Html$div,
			_Utils_ap(
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'width', $author$project$Main$cardW),
						A2($elm$html$Html$Attributes$style, 'height', $author$project$Main$cardH),
						A2($elm$html$Html$Attributes$style, 'border-radius', '4px'),
						A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
						A2($elm$html$Html$Attributes$style, 'display', 'flex'),
						A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
						A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
						A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
						A2($elm$html$Html$Attributes$style, 'gap', '0.25rem'),
						A2($elm$html$Html$Attributes$style, 'background', bgColor),
						A2($elm$html$Html$Attributes$style, 'color', textColor),
						A2($elm$html$Html$Attributes$style, 'font-size', '0.65rem'),
						A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
						A2($elm$html$Html$Attributes$style, 'letter-spacing', '0.03em'),
						A2($elm$html$Html$Attributes$style, 'user-select', 'none')
					]),
				function () {
					if (!maybeClick.$) {
						var msg = maybeClick.a;
						return _List_fromArray(
							[
								$elm$html$Html$Events$onClick(msg),
								A2($elm$html$Html$Attributes$style, 'cursor', 'pointer')
							]);
					} else {
						return _List_Nil;
					}
				}()),
			_List_fromArray(
				[
					A2(
					$elm$html$Html$div,
					_List_Nil,
					_List_fromArray(
						[
							$elm$html$Html$text(label)
						])),
					A2(
					$elm$html$Html$div,
					_List_fromArray(
						[
							A2($elm$html$Html$Attributes$style, 'font-size', '1.1rem')
						]),
					_List_fromArray(
						[
							$elm$html$Html$text(
							$elm$core$String$fromInt(count))
						]))
				]));
	});
var $author$project$Main$viewPrizeStack = F3(
	function (maybeClick, count, color) {
		return A2(
			$elm$html$Html$div,
			_Utils_ap(
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'width', $author$project$Main$cardW),
						A2($elm$html$Html$Attributes$style, 'height', $author$project$Main$cardH),
						A2($elm$html$Html$Attributes$style, 'border-radius', '4px'),
						A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
						A2($elm$html$Html$Attributes$style, 'display', 'flex'),
						A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
						A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
						A2($elm$html$Html$Attributes$style, 'background', color),
						A2($elm$html$Html$Attributes$style, 'color', 'white'),
						A2($elm$html$Html$Attributes$style, 'font-size', '1.4rem'),
						A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
						A2($elm$html$Html$Attributes$style, 'user-select', 'none')
					]),
				function () {
					if (!maybeClick.$) {
						var msg = maybeClick.a;
						return _List_fromArray(
							[
								$elm$html$Html$Events$onClick(msg),
								A2($elm$html$Html$Attributes$style, 'cursor', 'pointer')
							]);
					} else {
						return _List_Nil;
					}
				}()),
			_List_fromArray(
				[
					$elm$html$Html$text(
					$elm$core$String$fromInt(count))
				]));
	});
var $author$project$Main$viewPlayerPiles = F7(
	function (prizesOnTop, prizesClickable, playerName, deckCount, discardCount, prizeCount, color) {
		var prize = A3(
			$author$project$Main$viewPrizeStack,
			prizesClickable ? $elm$core$Maybe$Just(
				$author$project$Main$PrizesClicked(playerName)) : $elm$core$Maybe$Nothing,
			prizeCount,
			color);
		var deckBin = A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'display', 'flex'),
					A2($elm$html$Html$Attributes$style, 'gap', '0.35rem'),
					A2($elm$html$Html$Attributes$style, 'flex-shrink', '0')
				]),
			_List_fromArray(
				[
					A5(
					$author$project$Main$viewPileStack,
					$elm$core$Maybe$Just(
						$author$project$Main$DeckClicked(playerName)),
					'Deck',
					deckCount,
					'#bfdbfe',
					'#1e40af'),
					A5(
					$author$project$Main$viewPileStack,
					$elm$core$Maybe$Just(
						$author$project$Main$DiscardClicked(playerName)),
					'Bin',
					discardCount,
					'#718096',
					'white')
				]));
		var children = prizesOnTop ? _List_fromArray(
			[prize, deckBin]) : _List_fromArray(
			[deckBin, prize]);
		return A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'display', 'flex'),
					A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
					A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
					A2($elm$html$Html$Attributes$style, 'gap', '0.35rem'),
					A2($elm$html$Html$Attributes$style, 'flex-shrink', '0')
				]),
			children);
	});
var $author$project$Main$viewHandState = function (players) {
	return function (cache) {
		return function (flipOpponent) {
			return function (hand) {
				return function (maybeStadium) {
					return function (instances) {
						return function (attachments) {
							return function (damageState) {
								return function (conditions) {
									return function (piles) {
										return function (maybePlay) {
											return function (maybeGroup) {
												return function (places) {
													return function (here) {
														var stripDrawnFromHand = false;
														var redDisplay = function () {
															if (stripDrawnFromHand) {
																if (!maybePlay.$) {
																	var play = maybePlay.a;
																	return A2($author$project$Main$stripDrawnFromHandSide, play.fS.ar, hand.fS);
																} else {
																	return hand.fS;
																}
															} else {
																return hand.fS;
															}
														}();
														var blueDisplay = function () {
															if (stripDrawnFromHand) {
																if (!maybePlay.$) {
																	var play = maybePlay.a;
																	return A2($author$project$Main$stripDrawnFromHandSide, play.eG.ar, hand.eG);
																} else {
																	return hand.eG;
																}
															} else {
																return hand.eG;
															}
														}();
														return A2(
															$elm$html$Html$div,
															_List_fromArray(
																[
																	A2($elm$html$Html$Attributes$style, 'display', 'flex'),
																	A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
																	A2($elm$html$Html$Attributes$style, 'gap', '0.75rem'),
																	A2($elm$html$Html$Attributes$style, 'padding', '0.5rem 0'),
																	A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
																	A2($elm$html$Html$Attributes$style, 'min-width', '0')
																]),
															_List_fromArray(
																[
																	A2(
																	$elm$html$Html$div,
																	_List_fromArray(
																		[
																			A2($elm$html$Html$Attributes$style, 'display', 'flex'),
																			A2($elm$html$Html$Attributes$style, 'align-items', 'stretch'),
																			A2($elm$html$Html$Attributes$style, 'gap', '0.75rem'),
																			A2($elm$html$Html$Attributes$style, 'min-width', '0')
																		]),
																	_List_fromArray(
																		[
																			A2(
																			$elm$html$Html$div,
																			_List_fromArray(
																				[
																					A2($elm$html$Html$Attributes$style, 'display', 'flex'),
																					A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
																					A2($elm$html$Html$Attributes$style, 'gap', '0.4rem'),
																					A2($elm$html$Html$Attributes$style, 'flex', '1'),
																					A2($elm$html$Html$Attributes$style, 'min-width', '0')
																				]),
																			_List_fromArray(
																				[
																					A6(
																					$author$project$Main$viewHandRow,
																					'RED',
																					flipOpponent,
																					'#c53030',
																					'flex-end',
																					blueDisplay,
																					$author$project$Main$handCardImage(cache)),
																					A8(
																					$author$project$Main$viewBenchRow,
																					flipOpponent,
																					cache,
																					'rgba(197, 48, 48, 0.08)',
																					instances,
																					attachments,
																					damageState,
																					players.eG,
																					A2($author$project$Instances$benchSlots, instances, players.eG)),
																					A9($author$project$Main$viewActiveZone, players, cache, flipOpponent, maybeStadium, instances, attachments, damageState, conditions, maybePlay),
																					A8(
																					$author$project$Main$viewBenchRow,
																					false,
																					cache,
																					'rgba(44, 82, 130, 0.08)',
																					instances,
																					attachments,
																					damageState,
																					players.fS,
																					A2($author$project$Instances$benchSlots, instances, players.fS)),
																					A6(
																					$author$project$Main$viewHandRow,
																					'BLUE',
																					false,
																					'#2c5282',
																					'flex-start',
																					redDisplay,
																					$author$project$Main$handCardImage(cache))
																				])),
																			A2(
																			$elm$html$Html$div,
																			_List_fromArray(
																				[
																					A2($elm$html$Html$Attributes$style, 'display', 'flex'),
																					A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
																					A2($elm$html$Html$Attributes$style, 'justify-content', 'space-between'),
																					A2($elm$html$Html$Attributes$style, 'flex-shrink', '0')
																				]),
																			_List_fromArray(
																				[
																					A7($author$project$Main$viewPlayerPiles, false, true, players.eG, piles.a2, piles.bp, piles.ba, '#c53030'),
																					A3($author$project$Main$viewAttention, maybeGroup, places, here),
																					A7($author$project$Main$viewPlayerPiles, true, true, players.fS, piles.a3, piles.bq, piles.bb, '#2c5282')
																				]))
																		]))
																]));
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
var $author$project$Main$SlotEmpty = {$: 2};
var $author$project$Main$SlotTaken = function (a) {
	return {$: 0, a: a};
};
var $author$project$Main$SlotUnknown = {$: 1};
var $author$project$Main$prizeTakeOrder = _List_fromArray(
	[4, 5, 2, 3, 0, 1]);
var $author$project$Main$prizeSlots = F2(
	function (takenCount, remaining) {
		var takeIndex = function (position) {
			return A2(
				$elm$core$Maybe$withDefault,
				0,
				A2(
					$elm$core$Maybe$map,
					$elm$core$Tuple$first,
					$elm$core$List$head(
						A2(
							$elm$core$List$filter,
							function (_v0) {
								var p = _v0.b;
								return _Utils_eq(p, position);
							},
							A2($elm$core$List$indexedMap, $elm$core$Tuple$pair, $author$project$Main$prizeTakeOrder)))));
		};
		return A2(
			$elm$core$List$map,
			function (position) {
				var k = takeIndex(position);
				return (_Utils_cmp(k, takenCount) < 0) ? $author$project$Main$SlotTaken(k) : ((_Utils_cmp(k, takenCount + remaining) < 0) ? $author$project$Main$SlotUnknown : $author$project$Main$SlotEmpty);
			},
			A2($elm$core$List$range, 0, 5));
	});
var $author$project$Main$viewPrizesModal = F4(
	function (cache, playerName, taken, remaining) {
		var tileW = '110px';
		var tileH = '154px';
		var viewTaken = function (card) {
			return A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'width', tileW),
						A2($elm$html$Html$Attributes$style, 'height', tileH),
						A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
						$elm$html$Html$Events$onClick(
						A2($author$project$Main$PileCardClicked, card.bt, card.bx))
					]),
				_List_fromArray(
					[
						function () {
						var _v2 = A3($author$project$Main$cachedThumbUrl, 240, cache, card);
						if (!_v2.$) {
							var u = _v2.a;
							return A4(
								$author$project$Main$pictureOverPlaceholder,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'width', '100%'),
										A2($elm$html$Html$Attributes$style, 'height', '100%'),
										A2($elm$html$Html$Attributes$style, 'border-radius', '5px')
									]),
								card.bx,
								u,
								'center');
						} else {
							return A2(
								$author$project$Main$viewNoImageCard,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'width', '100%'),
										A2($elm$html$Html$Attributes$style, 'height', '100%'),
										A2($elm$html$Html$Attributes$style, 'border-radius', '5px'),
										A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box')
									]),
								card.bx);
						}
					}()
					]));
		};
		var emptySlot = A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'width', tileW),
					A2($elm$html$Html$Attributes$style, 'height', tileH),
					A2($elm$html$Html$Attributes$style, 'border-radius', '5px'),
					A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box'),
					A2($elm$html$Html$Attributes$style, 'border', '2px dashed #cbd5e0')
				]),
			_List_Nil);
		var viewSlot = function (slot) {
			switch (slot.$) {
				case 0:
					var k = slot.a;
					var _v1 = A2(
						$elm$core$Maybe$andThen,
						$elm$core$Basics$identity,
						$elm$core$List$head(
							A2($elm$core$List$drop, k, taken)));
					if (!_v1.$) {
						var card = _v1.a;
						return viewTaken(card);
					} else {
						return emptySlot;
					}
				case 1:
					return A4($author$project$Main$viewUnknownCardBack, tileW, tileH, false, 1);
				default:
					return emptySlot;
			}
		};
		return A2(
			$author$project$Main$viewPileModalShell,
			playerName + ('\'s prize cards' + (($elm$core$List$isEmpty(taken) && (!remaining)) ? '' : (' (' + ($elm$core$String$fromInt(remaining) + ' left)')))),
			($elm$core$List$isEmpty(taken) && (!remaining)) ? A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'color', '#718096'),
						A2($elm$html$Html$Attributes$style, 'font-size', '0.9rem')
					]),
				_List_fromArray(
					[
						$elm$html$Html$text('No prize cards laid out yet.')
					])) : A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'display', 'grid'),
						A2($elm$html$Html$Attributes$style, 'grid-template-columns', 'repeat(2, ' + (tileW + ')')),
						A2($elm$html$Html$Attributes$style, 'gap', '14px'),
						A2($elm$html$Html$Attributes$style, 'justify-content', 'center'),
						A2($elm$html$Html$Attributes$style, 'overflow-y', 'auto'),
						A2($elm$html$Html$Attributes$style, 'padding', '8px')
					]),
				A2(
					$elm$core$List$map,
					viewSlot,
					A2(
						$author$project$Main$prizeSlots,
						$elm$core$List$length(taken),
						remaining))));
	});
var $author$project$Main$ResetChoices = {$: 16};
var $author$project$Main$ShowBoardImage = {$: 17};
var $author$project$Main$LanguageSelected = function (a) {
	return {$: 30, a: a};
};
var $author$project$Main$languageFlag = function (code) {
	switch (code) {
		case 'de':
			return '🇩🇪';
		case 'es':
			return '🇪🇸';
		case 'fr':
			return '🇫🇷';
		case 'it':
			return '🇮🇹';
		case 'ptbr':
			return '🇧🇷';
		default:
			return '🇺🇸';
	}
};
var $author$project$Main$languageLetters = function (code) {
	if (code === 'ptbr') {
		return 'PT';
	} else {
		return $elm$core$String$toUpper(code);
	}
};
var $author$project$Main$languageSelect = function (model) {
	if (model.$ === 3) {
		var ctx = model.g;
		return A2(
			$elm$html$Html$div,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$style, 'display', 'inline-flex'),
					A2($elm$html$Html$Attributes$style, 'gap', '2px'),
					A2($elm$html$Html$Attributes$style, 'flex-shrink', '0')
				]),
			A2(
				$elm$core$List$map,
				function (_v1) {
					var code = _v1.a;
					var name = _v1.b;
					return A2(
						$elm$html$Html$button,
						_List_fromArray(
							[
								$elm$html$Html$Events$onClick(
								$author$project$Main$LanguageSelected(code)),
								$elm$html$Html$Attributes$title(name),
								A2(
								$elm$html$Html$Attributes$attribute,
								'aria-pressed',
								_Utils_eq(code, ctx.i) ? 'true' : 'false'),
								A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
								A2($elm$html$Html$Attributes$style, 'padding', '0 0.2rem'),
								A2($elm$html$Html$Attributes$style, 'line-height', '1.3'),
								A2($elm$html$Html$Attributes$style, 'font-size', '0.95rem'),
								A2($elm$html$Html$Attributes$style, 'border-radius', '4px'),
								A2(
								$elm$html$Html$Attributes$style,
								'border',
								_Utils_eq(code, ctx.i) ? '1px solid #4a5568' : '1px solid transparent'),
								A2(
								$elm$html$Html$Attributes$style,
								'background',
								_Utils_eq(code, ctx.i) ? 'white' : 'transparent'),
								A2(
								$elm$html$Html$Attributes$style,
								'opacity',
								_Utils_eq(code, ctx.i) ? '1' : '0.5')
							]),
						_List_fromArray(
							[
								A2(
								$elm$html$Html$span,
								_List_fromArray(
									[
										$elm$html$Html$Attributes$class('lang-emoji')
									]),
								_List_fromArray(
									[
										$elm$html$Html$text(
										$author$project$Main$languageFlag(code))
									])),
								A2(
								$elm$html$Html$span,
								_List_fromArray(
									[
										$elm$html$Html$Attributes$class('lang-code')
									]),
								_List_fromArray(
									[
										$elm$html$Html$text(
										$author$project$Main$languageLetters(code))
									]))
							]));
				},
				$author$project$CardSource$languages));
	} else {
		return $elm$html$Html$text('');
	}
};
var $author$project$Main$shareButton = function (model) {
	if (model.$ === 3) {
		return A2(
			$elm$html$Html$button,
			_List_fromArray(
				[
					A2($elm$html$Html$Attributes$attribute, 'data-share', ''),
					$elm$html$Html$Attributes$title('Copy a link to this exact step'),
					A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
					A2($elm$html$Html$Attributes$style, 'padding', '0.1rem 0.6rem'),
					A2($elm$html$Html$Attributes$style, 'border-radius', '4px'),
					A2($elm$html$Html$Attributes$style, 'border', '1px solid #a0aec0'),
					A2($elm$html$Html$Attributes$style, 'background', 'white'),
					A2($elm$html$Html$Attributes$style, 'font-size', '0.72rem'),
					A2($elm$html$Html$Attributes$style, 'color', '#4a5568'),
					A2($elm$html$Html$Attributes$style, 'white-space', 'nowrap'),
					A2($elm$html$Html$Attributes$style, 'flex-shrink', '0')
				]),
			_List_fromArray(
				[
					A2(
					$elm$html$Html$span,
					_List_fromArray(
						[
							$elm$html$Html$Attributes$class('share-label')
						]),
					_List_fromArray(
						[
							$elm$html$Html$text('🔗 Share')
						]))
				]));
	} else {
		return $elm$html$Html$text('');
	}
};
var $elm$core$Dict$sizeHelp = F2(
	function (n, dict) {
		sizeHelp:
		while (true) {
			if (dict.$ === -2) {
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
var $author$project$Main$viewSettings = function (model) {
	var debug = $author$project$Main$currentDebug(model);
	return A2(
		$elm$html$Html$div,
		_List_fromArray(
			[
				A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
				A2($elm$html$Html$Attributes$style, 'padding', '0.4rem 0'),
				A2($elm$html$Html$Attributes$style, 'display', 'flex'),
				A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
				A2($elm$html$Html$Attributes$style, 'gap', '0.35rem')
			]),
		_List_fromArray(
			[
				A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'display', 'flex'),
						A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
						A2($elm$html$Html$Attributes$style, 'justify-content', 'space-between'),
						A2($elm$html$Html$Attributes$style, 'gap', '0.5rem')
					]),
				_List_fromArray(
					[
						$author$project$Main$languageSelect(model),
						$author$project$Main$shareButton(model)
					])),
				debug ? A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'display', 'flex'),
						A2($elm$html$Html$Attributes$style, 'align-items', 'center'),
						A2($elm$html$Html$Attributes$style, 'gap', '0.5rem'),
						A2($elm$html$Html$Attributes$style, 'white-space', 'nowrap')
					]),
				_List_fromArray(
					[
						A2(
						$elm$html$Html$span,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'padding', '0.1rem 0.4rem'),
								A2($elm$html$Html$Attributes$style, 'border-radius', '4px'),
								A2($elm$html$Html$Attributes$style, 'background', 'rgba(237, 137, 54, 0.15)'),
								A2($elm$html$Html$Attributes$style, 'border', '1px solid #ed8936'),
								A2($elm$html$Html$Attributes$style, 'font-size', '0.65rem'),
								A2($elm$html$Html$Attributes$style, 'color', '#c05621'),
								A2($elm$html$Html$Attributes$style, 'font-weight', '700'),
								A2($elm$html$Html$Attributes$style, 'letter-spacing', '0.05em'),
								A2($elm$html$Html$Attributes$style, 'user-select', 'none')
							]),
						_List_fromArray(
							[
								$elm$html$Html$text('DEBUG')
							])),
						A2(
						$elm$html$Html$button,
						_List_fromArray(
							[
								$elm$html$Html$Events$onClick($author$project$Main$ResetChoices),
								A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
								A2($elm$html$Html$Attributes$style, 'padding', '0.1rem 0.5rem'),
								A2($elm$html$Html$Attributes$style, 'border-radius', '4px'),
								A2($elm$html$Html$Attributes$style, 'border', '1px solid #a0aec0'),
								A2($elm$html$Html$Attributes$style, 'background', 'white'),
								A2($elm$html$Html$Attributes$style, 'font-size', '0.7rem'),
								A2($elm$html$Html$Attributes$style, 'color', '#4a5568'),
								A2($elm$html$Html$Attributes$style, 'white-space', 'nowrap')
							]),
						_List_fromArray(
							[
								$elm$html$Html$text(
								'Reset choices (' + ($elm$core$String$fromInt(
									$elm$core$Dict$size(
										$author$project$Main$currentChoices(model))) + ')'))
							])),
						A2(
						$elm$html$Html$button,
						_List_fromArray(
							[
								$elm$html$Html$Events$onClick($author$project$Main$ShowBoardImage),
								A2($elm$html$Html$Attributes$style, 'cursor', 'pointer'),
								A2($elm$html$Html$Attributes$style, 'padding', '0.1rem 0.5rem'),
								A2($elm$html$Html$Attributes$style, 'border-radius', '4px'),
								A2($elm$html$Html$Attributes$style, 'border', '1px solid #a0aec0'),
								A2($elm$html$Html$Attributes$style, 'background', 'white'),
								A2($elm$html$Html$Attributes$style, 'font-size', '0.7rem'),
								A2($elm$html$Html$Attributes$style, 'color', '#4a5568'),
								A2($elm$html$Html$Attributes$style, 'white-space', 'nowrap')
							]),
						_List_fromArray(
							[
								$elm$html$Html$text('Board image')
							]))
					])) : $elm$html$Html$text('')
			]));
};
var $author$project$Main$LoadClicked = {$: 1};
var $author$project$Main$UrlChanged = function (a) {
	return {$: 0, a: a};
};
var $elm$html$Html$input = _VirtualDom_node('input');
var $elm$json$Json$Decode$fail = _Json_fail;
var $author$project$Main$onEnter = function (msg) {
	return A2(
		$elm$html$Html$Events$on,
		'keydown',
		A2(
			$elm$json$Json$Decode$andThen,
			function (key) {
				return (key === 'Enter') ? $elm$json$Json$Decode$succeed(msg) : $elm$json$Json$Decode$fail('not enter');
			},
			A2($elm$json$Json$Decode$field, 'key', $elm$json$Json$Decode$string)));
};
var $elm$html$Html$Attributes$type_ = $elm$html$Html$Attributes$stringProperty('type');
var $author$project$Main$viewUrlBar = function (model) {
	var url = $author$project$Main$currentUrl(model);
	var isLoading = function () {
		switch (model.$) {
			case 1:
				return true;
			case 2:
				return true;
			default:
				return false;
		}
	}();
	var hasError = function () {
		if (model.$ === 4) {
			return true;
		} else {
			return false;
		}
	}();
	return A2(
		$elm$html$Html$div,
		_List_fromArray(
			[
				A2($elm$html$Html$Attributes$style, 'margin-bottom', '0.25rem')
			]),
		_List_fromArray(
			[
				A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'display', 'flex'),
						A2($elm$html$Html$Attributes$style, 'gap', '0.5rem')
					]),
				_List_fromArray(
					[
						A2(
						$elm$html$Html$input,
						_List_fromArray(
							[
								$elm$html$Html$Attributes$type_('url'),
								$elm$html$Html$Attributes$placeholder('Paste a raw replay file URL…'),
								$elm$html$Html$Attributes$value(url),
								$elm$html$Html$Events$onInput($author$project$Main$UrlChanged),
								$author$project$Main$onEnter($author$project$Main$LoadClicked),
								A2($elm$html$Html$Attributes$style, 'flex', '1'),
								A2($elm$html$Html$Attributes$style, 'min-width', '0'),
								A2($elm$html$Html$Attributes$style, 'padding', '0.6rem 0.75rem'),
								A2($elm$html$Html$Attributes$style, 'font-size', '0.95rem'),
								A2(
								$elm$html$Html$Attributes$style,
								'border',
								hasError ? '1px solid #fc8181' : '1px solid #cbd5e0'),
								A2($elm$html$Html$Attributes$style, 'border-radius', '6px'),
								A2($elm$html$Html$Attributes$style, 'outline', 'none')
							]),
						_List_Nil),
						A2(
						$elm$html$Html$button,
						_List_fromArray(
							[
								$elm$html$Html$Events$onClick($author$project$Main$LoadClicked),
								A2($elm$html$Html$Attributes$style, 'padding', '0.6rem 1.5rem'),
								A2(
								$elm$html$Html$Attributes$style,
								'background',
								isLoading ? '#a0aec0' : '#4a5568'),
								A2($elm$html$Html$Attributes$style, 'color', 'white'),
								A2($elm$html$Html$Attributes$style, 'border', 'none'),
								A2($elm$html$Html$Attributes$style, 'border-radius', '6px'),
								A2(
								$elm$html$Html$Attributes$style,
								'cursor',
								isLoading ? 'default' : 'pointer'),
								A2($elm$html$Html$Attributes$style, 'font-size', '0.95rem'),
								A2($elm$html$Html$Attributes$style, 'font-weight', '600'),
								A2($elm$html$Html$Attributes$style, 'white-space', 'nowrap')
							]),
						_List_fromArray(
							[
								$elm$html$Html$text(
								isLoading ? 'Loading…' : 'Load')
							]))
					])),
				function () {
				if (model.$ === 4) {
					var err = model.b;
					return A2(
						$elm$html$Html$div,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'margin-top', '0.5rem'),
								A2($elm$html$Html$Attributes$style, 'color', '#e53e3e'),
								A2($elm$html$Html$Attributes$style, 'font-size', '0.875rem')
							]),
						_List_fromArray(
							[
								$elm$html$Html$text(err)
							]));
				} else {
					return $elm$html$Html$text('');
				}
			}()
			]));
};
var $author$project$Main$view = function (model) {
	return A2(
		$elm$html$Html$div,
		_List_fromArray(
			[
				A2($elm$html$Html$Attributes$style, 'font-family', 'system-ui, -apple-system, sans-serif'),
				A2($elm$html$Html$Attributes$style, 'padding', '0.5rem 1.5rem 0'),
				A2($elm$html$Html$Attributes$style, 'color', '#1a202c'),
				A2($elm$html$Html$Attributes$style, 'height', '100%'),
				A2($elm$html$Html$Attributes$style, 'display', 'flex'),
				A2($elm$html$Html$Attributes$style, 'flex-direction', 'column'),
				A2($elm$html$Html$Attributes$style, 'box-sizing', 'border-box')
			]),
		_List_fromArray(
			[
				A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						A2($elm$html$Html$Attributes$style, 'flex', '1'),
						A2($elm$html$Html$Attributes$style, 'min-height', '0'),
						A2($elm$html$Html$Attributes$style, 'display', 'flex'),
						A2($elm$html$Html$Attributes$style, 'flex-direction', 'row'),
						A2($elm$html$Html$Attributes$style, 'gap', '1.5rem'),
						A2($elm$html$Html$Attributes$style, 'margin-top', '0.5rem')
					]),
				_List_fromArray(
					[
						A2(
						$elm$html$Html$div,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'flex', '3'),
								A2($elm$html$Html$Attributes$style, 'min-width', '0'),
								A2($elm$html$Html$Attributes$style, 'display', 'flex'),
								A2($elm$html$Html$Attributes$style, 'flex-direction', 'column')
							]),
						_List_fromArray(
							[
								A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'flex-shrink', '0'),
										A2($elm$html$Html$Attributes$style, 'margin-bottom', '0.25rem')
									]),
								_List_fromArray(
									[
										$author$project$Main$viewUrlBar(model)
									])),
								function () {
								if (model.$ === 3) {
									var replay = model.b;
									var sectionIndex = model.c;
									var groupIndex = model.d;
									var cache = model.f;
									var ctx = model.g;
									var _v1 = replay.y;
									if (!_v1.$) {
										var players = _v1.a;
										var everything = A3($author$project$Main$enrichEverything, players, ctx.h, replay);
										var groups = A2(
											$elm$core$List$map,
											function ($) {
												return $.dz;
											},
											A2(
												$elm$core$List$filter,
												function (e) {
													return A2(
														$elm$core$Basics$compare,
														_Utils_Tuple2(e.bd, e.a7),
														_Utils_Tuple2(sectionIndex, groupIndex)) !== 2;
												},
												everything));
										var hand = A2($author$project$Main$computeHand, players, groups);
										var instances = A2($author$project$Main$computeInstances, players, groups);
										var piles = A2($author$project$Main$computePiles, players, groups);
										var stadium = A2($author$project$Main$computeStadium, players, groups);
										var damageState = A2($author$project$Main$computeDamage, players, groups);
										var conditions = A2($author$project$Main$computeConditions, players, groups);
										var attachments = A2($author$project$Main$computeAttachments, players, groups);
										var maybePlay = A2(
											$elm$core$Maybe$andThen,
											A3($author$project$Main$currentPlayFor, players, instances, attachments),
											A4($author$project$Main$currentGroupFrom, replay, sectionIndex, groupIndex, groups));
										return $author$project$Main$viewHandState(players)(cache)(ctx.m)(hand)(stadium)(instances)(attachments)(damageState)(conditions)(piles)(maybePlay)(
											A4($author$project$Main$currentGroupFrom, replay, sectionIndex, groupIndex, groups))(
											$author$project$Main$attentionPlaces(everything))(
											_Utils_Tuple2(sectionIndex, groupIndex));
									} else {
										return $elm$html$Html$text('');
									}
								} else {
									return $elm$html$Html$text('');
								}
							}()
							])),
						A2(
						$elm$html$Html$div,
						_List_fromArray(
							[
								A2($elm$html$Html$Attributes$style, 'flex', '0 0 320px'),
								A2($elm$html$Html$Attributes$style, 'min-height', '0'),
								A2($elm$html$Html$Attributes$style, 'display', 'flex'),
								A2($elm$html$Html$Attributes$style, 'flex-direction', 'column')
							]),
						_List_fromArray(
							[
								$author$project$Main$viewSettings(model),
								$author$project$Main$viewContent(model)
							]))
					])),
				function () {
				if ((model.$ === 3) && (!model.e.$)) {
					switch (model.e.a.$) {
						case 6:
							var replay = model.b;
							var si = model.c;
							var gi = model.d;
							var _v3 = model.e.a;
							var kind = _v3.a;
							var player = _v3.b;
							var inner = _v3.c;
							var cache = model.f;
							var ctxForModal = model.g;
							var modal = function () {
								var _v5 = replay.y;
								if (_v5.$ === 1) {
									return $elm$html$Html$text('');
								} else {
									var players = _v5.a;
									var groups = A5($author$project$Main$collectAndCorrectGroups, players, ctxForModal.h, replay, si, gi);
									switch (kind.$) {
										case 0:
											var discard = A2($author$project$Main$computeDiscard, players, groups);
											return A3(
												$author$project$Main$viewDiscardModal,
												cache,
												player,
												_Utils_eq(player, players.fS) ? discard.fS : discard.eG);
										case 2:
											var tab = kind.a;
											return A5(
												$author$project$Main$viewDeckModal,
												cache,
												tab,
												player,
												A2(
													$elm$core$Maybe$withDefault,
													'',
													A2($elm$core$Dict$get, player, ctxForModal.ad)),
												A6($author$project$Main$deckKnowledgeAt, players, ctxForModal.h, replay, si, gi, player));
										default:
											return A4(
												$author$project$Main$viewPrizesModal,
												cache,
												player,
												A3(
													$author$project$Main$prizeCardsFor,
													player,
													A2($author$project$Main$computePrizeCards, players, groups),
													players),
												A3(
													$author$project$Main$prizesRemaining,
													players,
													A2($author$project$Main$computePiles, players, groups),
													player));
									}
								}
							}();
							return A2(
								$elm$html$Html$div,
								_List_Nil,
								A2(
									$elm$core$List$cons,
									modal,
									function () {
										if (!inner.$) {
											var innerPopup = inner.a;
											return _List_fromArray(
												[
													A2($author$project$Main$viewCardPopup, cache, innerPopup)
												]);
										} else {
											return _List_Nil;
										}
									}()));
						case 9:
							var replay = model.b;
							var si = model.c;
							var gi = model.d;
							var _v7 = model.e.a;
							var cache = model.f;
							var ctx = model.g;
							return A5($author$project$Main$viewBoardImage, replay, si, gi, cache, ctx);
						default:
							var popup = model.e.a;
							var cache = model.f;
							return A2($author$project$Main$viewCardPopup, cache, popup);
					}
				} else {
					return $elm$html$Html$text('');
				}
			}()
			]));
};
var $author$project$Main$main = $elm$browser$Browser$element(
	{
		g$: $author$project$Main$init,
		hw: function (_v0) {
			return $elm$core$Platform$Sub$batch(
				_List_fromArray(
					[
						$author$project$Main$onSwipe($author$project$Main$GotSwipe),
						$elm$browser$Browser$Events$onKeyDown(
						A2(
							$elm$json$Json$Decode$map,
							$author$project$Main$KeyDown,
							A2($elm$json$Json$Decode$field, 'key', $elm$json$Json$Decode$string)))
					]));
		},
		hD: $author$project$Main$update,
		hF: $author$project$Main$view
	});
_Platform_export({'Main':{'init':$author$project$Main$main(
	A2(
		$elm$json$Json$Decode$andThen,
		function (sectionIndex) {
			return A2(
				$elm$json$Json$Decode$andThen,
				function (replayUrl) {
					return A2(
						$elm$json$Json$Decode$andThen,
						function (language) {
							return A2(
								$elm$json$Json$Decode$andThen,
								function (groupIndex) {
									return A2(
										$elm$json$Json$Decode$andThen,
										function (flipOpponent) {
											return A2(
												$elm$json$Json$Decode$andThen,
												function (decklists) {
													return A2(
														$elm$json$Json$Decode$andThen,
														function (debug) {
															return A2(
																$elm$json$Json$Decode$andThen,
																function (choices) {
																	return $elm$json$Json$Decode$succeed(
																		{h: choices, aF: debug, ad: decklists, m: flipOpponent, W: groupIndex, i: language, fW: replayUrl, c8: sectionIndex});
																},
																A2($elm$json$Json$Decode$field, 'choices', $elm$json$Json$Decode$string));
														},
														A2($elm$json$Json$Decode$field, 'debug', $elm$json$Json$Decode$bool));
												},
												A2($elm$json$Json$Decode$field, 'decklists', $elm$json$Json$Decode$string));
										},
										A2($elm$json$Json$Decode$field, 'flipOpponent', $elm$json$Json$Decode$bool));
								},
								A2($elm$json$Json$Decode$field, 'groupIndex', $elm$json$Json$Decode$int));
						},
						A2($elm$json$Json$Decode$field, 'language', $elm$json$Json$Decode$string));
				},
				A2($elm$json$Json$Decode$field, 'replayUrl', $elm$json$Json$Decode$string));
		},
		A2($elm$json$Json$Decode$field, 'sectionIndex', $elm$json$Json$Decode$int)))(0)}});}(this));