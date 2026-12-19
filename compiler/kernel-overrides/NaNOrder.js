/*
kind kernel
requires Elm.Kernel.Utils
package elm/core 1.0.5
*/
// eco's native `compare` is a total order on Floats: NaN equals NaN and is above every number (including
// Infinity), and -0 equals 0 (Utils::compareFloat, design_docs/float-semantics.md). elm/core's `_Utils_cmp`
// gives GT whenever a NaN is involved, so `compare 1 nan` and `compare nan nan` are GT, which leaves a Dict
// or Set with a NaN key ill defined. This makes `compare` (`_Utils_compare`, which Dict and Set use) follow
// native's order, so it agrees with native and with `==` (NaNEquality.js). Only `compare` changes: `_Utils_cmp`
// takes native's order only while `_Utils_compare` runs, and keeps elm/core's behaviour where elm/core calls
// it directly (`<` `<=` `>` `>=` on two non-literal operands, and so `max`, `min` and `clamp`, and
// `List.sort`), as design_docs/float-semantics.md lists. `_Utils_cmp` calls itself by name for tuples and
// lists, so NaNs nested in them go through the wrapper too; it never calls Elm code, so the flag cannot
// leak. `_Utils_cmp(x, y, ord)` and `_Utils_compare` (an F2) have this contract in every elm/core 1.0.x
// release.
var _KernelOverride_nanTotalOrder = false;
var _KernelOverride_nanStockCmp = _Utils_cmp;
_Utils_cmp = function(x, y, ord)
{
	if (_KernelOverride_nanTotalOrder && typeof x === 'number' && (x !== x || y !== y))
	{
		return x !== x ? (y !== y ? 0 : 1) : -1;
	}
	return _KernelOverride_nanStockCmp(x, y, ord);
};
var _KernelOverride_nanStockCompare = _Utils_compare;
_Utils_compare = F2(function(x, y)
{
	_KernelOverride_nanTotalOrder = true;
	try
	{
		return A2(_KernelOverride_nanStockCompare, x, y);
	}
	finally
	{
		_KernelOverride_nanTotalOrder = false;
	}
});
