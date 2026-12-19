/*
kind kernel
requires Elm.Kernel.Utils
package elm/core 1.0.5
*/
// eco's native `==` finds NaN equal to NaN (Utils::floatEqual in Utils.cpp), so that `x == x` holds for
// every value, a NaN nested in a record, list, custom type or Dict key included. elm/core's `_Utils_eqHelp`
// compares numbers with `===`, which finds NaN unequal to itself; this makes elm/core's JavaScript `==` and
// `/=` agree with native. A `==` with a literal operand is compiled to `===`, which is already right, since
// a literal is never NaN. Everything else goes to the function this one replaces, which may be another
// override's wrapper, so its name is this file's own. `_Utils_eq` and `_Utils_eqHelp` call `_Utils_eqHelp`
// by name, so NaNs nested in other values go through it too. `_Utils_eqHelp(x, y, depth, stack)` has this
// contract in every elm/core 1.0.x release.
var _KernelOverride_nanStockEqHelp = _Utils_eqHelp;
_Utils_eqHelp = function(x, y, depth, stack)
{
	if (x !== x)
	{
		return y !== y;
	}
	return _KernelOverride_nanStockEqHelp(x, y, depth, stack);
};
