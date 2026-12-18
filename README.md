Projects for defining the Puma standard libaries.

`PumaType/Utf8Char.hpp` provides `PumaType::Utf8Char`, `Utf8CharIterator`,
and `Utf8CharView` for iterating over UTF-8 bytes without decoding them. A view
borrows its `std::string_view` storage, so the storage must outlive the view and
its iterators. `size()` counts bytes; `Utf8CharView::length()` counts elements,
including embedded NUL bytes. An individual NUL character has `length() == 0`
and `size() == 1`.

Both UTF-8 iterators validate complete sequences and replace each maximal
subpart of an ill-formed sequence with U+FFFD, following Unicode's recommended
substitution practice. Iteration resumes immediately after the maximal subpart
and does not modify the underlying bytes. `Utf8CharView::length()` and
`String::Length()` count the resulting elements, including replacements.
