The goal of this project is to have a HTTP server and parser with minimum allocations.

Returning intermediate strings or lists is forbidden. All strings should be kept as spans
as much as possible and lists should be in reusable arrays allocated once. Immutable vectors should
be avoided. Result types should be avoided when an exception can be thrown for malformed HTTP.

Prefer using DynamicArrayFn instead of writing manual functions for growing arrays. Do not wrap mutable
structures like `array` in `ref`, if you want to grow the array, use a dynamic array.

Things that should work with both immutable vectors and mutable arrays should be split into
functors to avoid code duplication.