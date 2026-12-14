# Binary column values in Strings

The grid data model keeps binary values (BINARY, VARBINARY, BLOB, spatial) as
`String` holding the raw bytes: `Col()`, `TGridValue.OldText/NewText`,
`EscapeBin(String)`, `GetWhereClause`. This is lossless in the lazarus branch
only because of the assumptions below.

Background: GitHub issue #2683. The Delphi build (trunk, v12) converted these
strings via the Windows ANSI codepage. With "Beta: Use Unicode UTF-8 for
worldwide language support" enabled (ACP 65001), invalid UTF-8 bytes became
U+FFFD (`EF BF BD`), so a BINARY(16) key turned into 24 bytes in the WHERE
clause and every grid UPDATE matched 0 rows. Fixed in trunk with
`BinToString`/`StringToBin` in `apphelpers.pas` (commit 50d4bd2f). Lazarus is
not affected, verified with the same setting.

## Assumptions that must hold

1. **`String` is `AnsiString`.** Units use `{$mode delphi}` or `{$mode objfpc}`
   with `{$H+}`. Never `{$mode delphiunicode}` or `{$modeswitch unicodestrings}`:
   `String` would be UTF-16 and the trunk bug returns on all platforms.

2. **`DefaultSystemCodePage = CP_UTF8`.** LazUTF8 (pulled in by the LCL) sets it
   at startup, on Windows too, whatever the ACP is. Then `AnsiString`, `String`
   and `RawByteString` share one codepage and assignments copy bytes. Broken
   by `-dDisableUTF8RTL`, or by programs using these units without the LCL
   initialization.

3. **No types with a different declared codepage.** FPC converts when a binary
   string is assigned to a type whose codepage differs. Never route binary
   data through `UnicodeString`, `WideString`, `Variant` (`TField.Value`,
   `AsVariant`), `UTF8String` mixed with `AnsiString(<cp>)`,
   `SetCodePage(..., True)`, `UTF8Decode`/`Utf8ToString` or
   `DecodeAPIString`. For SQLdb fields use `Field.AsBytes`, not `AsString`,
   `AsWideString` or `Value`.

## Further rules

4. **No UTF-8 routines on binary strings.** `UTF8Length`, `UTF8Copy`,
   `UTF8LowerCase` etc. count/change code points, not bytes. Truncation for
   display (`GRIDMAXDATA`) and length checks on binary columns: `Length`/`Copy`.

5. **Display may be lossy, data paths must not.** LCL controls and the
   clipboard need valid UTF-8; GTK and Cocoa may cut or drop invalid UTF-8.
   A value that went through display or a text editor must never flow back
   into `NewText` or the WHERE clause. Data paths go via hex or bytes:
   `HexValue`, `GetColBinData`, `EscapeBin(TBytes)`.

## Long-term option

Keep binary values as `TBytes` or hex in the update row and WHERE clause
instead of raw-byte Strings. Then nothing depends on assumptions 1 to 3. Not
urgent while they hold.
