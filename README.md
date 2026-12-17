![Test](https://github.com/zotonic/jsxrecord/workflows/Test/badge.svg)

# JSON encoding with records and 'null'/'undefined' mapping

Originally, this was a wrapper around `jsx` to handle encoding and decoding of Erlang records, but [euneus](https://github.com/williamthome/euneus) gives to
jsxrecord a better performance.

Requires Erlang/OTP 27 or later for the native `json` module.

## JSON null handling

To ease the interop between Erlang and JSON the 'null' handling is changed:

    Erlang    ->    JSON     ->     Erlang

    undefined       null            undefined
    null            null            undefined


## How to use

Before records can be encoded or decoded the record definitions need to be loaded.

After the definitions are loaded then all encoding/decoding is done transparently.

### Loading record definitions

The record definitions are loaded from modules and compiled into a runtime loaded module
containing all field names and default values.

To add record definitions from `mymodule`

    ok = jsxrecord:load_records( [ mymodule ]).

To see the current record definitions:

    jsxrecord:record_defs()

This returns a map with all known record definitions.

### Encoding/decoding records

Let's assume the following record definition has been loaded:

    -record(test, { a = 1, b = 2, c }).

This can now be encoded with:

    jsxrecord:encode( #test{} ).

The resulting JSON is:

    {"_type":"test","a":1,"b":2,"c":null}

Decoding returns the `#test{}`:

    #test{} = jsxrecord:decode(<<"{\"_type\":\"test\",\"a\":1,\"b\":2,\"c\":null}">>).

Defaults are automatically added for fields missing in the JSON:

    #test{ a = 1, b = 2, c = undefined } = jsxrecord:decode(<<"{\"_type\":\"test\"}">>).

### Encoding and decoding datetime and timestamp tuples

Datetime tuples are assumed to be in UTC, and are converted into an ISO8601 string:

    <<"\"2008-12-10T13:30:00Z\"">> = jsxrecord:encode({{2008, 12, 10}, {13, 30, 0}})

They are converted back into a datetime tuple:

    {{2008, 12, 10}, {13, 30, 0}} = jsxrecord:decode(<<"\"2008-12-10T13:30:00Z\"">>)

Erlang timestamp tuples are also converted into an ISO8601 string, but with added precision:

    <<"\"2020-06-12T14:00:11.571Z\"">> = jsxrecord:encode({1591,970411,571321})

A little bit of precision is lost when converting it back to a timestamp tuple:

    {1591,970411,571000} = jsxrecord:decode(<<"\"2020-06-12T14:00:11.571Z\"">>)


### Restricting record decoding

The encoder uses every registered record. To accept only selected types from
JSON, pass their names as atoms or binaries in the `records` option.

```erlang
jsxrecord:decode(Json, #{records => [trans, <<"rsc_tree">>]}).
jsxrecord:decode(Json, #{records => {exclude, [upload, context, '_tuple']}}).
```

A list allows only the named types. An empty list disables all record and
tuple conversions. An exclusion list permits other registered types, including
future registrations. Prefer an allowlist for untrusted input.

Unknown and disallowed types stay maps with their `_type` field intact.
Each nested object is checked independently, including objects inside arrays.
When converting a map to a property list, a key matching a disallowed
single-field record stays binary to prevent the pair from becoming that record.

The special name `'_tuple'` controls generic tuple conversion. Dates and
timestamps are controlled separately by `codecs`. Validate field values and
record placement in the calling application.

To restrict both `decode/1` and `decode/2` throughout the application, configure
`decode_records` with the same options. The default is `true`. A call can
further restrict the application policy. Only types permitted by both are
converted.

```erlang
application:set_env(jsxrecord, decode_records, [trans, rsc_tree]).
```

### Preserving ordinary JSON values

`decode/2` accepts an options map. Existing `decode/1` behavior is unchanged:

```erlang
jsxrecord:decode(Json, #{codecs => [], records => false, null => null}).
```

This keeps date/time strings as binaries, `_type` objects as maps, and JSON null
as the atom `null`. Conversion is disabled inside nested objects and arrays too;
the document is decoded once without a subsequent conversion pass.

The independent options default to `codecs => [timestamp, datetime]`,
`records => true`, and `null => undefined`. Empty input and `undefined` still
return `undefined`.

## Configuration

Set the application env `jsxrecord.record_modules` to a list of modules whose records need to
be loaded on first use of the encoder or decoder.


## Performance

The input of encode and the output of decode are parsed and expanded.
This makes the encoder and decoder slower than pure `jsx`.
Though the difference shouldn't be too bad in normal usage.
