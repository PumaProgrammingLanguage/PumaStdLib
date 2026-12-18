Projects for defining the Puma standard libaries.

`PumaType/Utf8Char.hpp` provides `PumaType::Utf8Char`, `Utf8CharIterator`,
and `Utf8CharView` for iterating over UTF-8 bytes without decoding them. A view
borrows its `std::string_view` storage, so the storage must outlive the view and
its iterators. `size()` counts bytes; `Utf8CharView::length()` counts elements,
including embedded NUL bytes. An individual NUL character has `length() == 0`
and `size() == 1`.

These types group bytes according to the leading byte, not UTF-8 validity:
continuation and `11111xxx` bytes are single-byte elements, and a truncated
sequence advances one byte at a time. Truncated elements retain their original
byte and report a size of one. Use the existing code-point iterator when UTF-8
validation and replacement characters are needed.
