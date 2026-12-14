(* Node's global names, which the VM refuses as unsupported builtins
   (`unsupported: the builtin `X``) rather than reporting them undefined.
   Moved by hand from the transpiler's output for js/roc/Ast.roc at
   roc-js-interpreter f7166ccb (Ast.node_global_names and
   Ast.is_node_global), when the VM left the transpile run and the middle's
   generated Roc_shaped_ast stopped emitting them; the list is Roc's, byte
   for byte. Read by Compile and Value_rules. *)

open Roc

let node_global_names : Rstr.t Rlist.t = (Rlist.of_list [ "require"; "module"; "exports"; "__dirname"; "__filename"; "AbortController"; "AbortSignal"; "AggregateError"; "Array"; "ArrayBuffer"; "Atomics"; "BigInt"; "BigInt64Array"; "BigUint64Array"; "Blob"; "Boolean"; "BroadcastChannel"; "Buffer"; "ByteLengthQueuingStrategy"; "CompressionStream"; "CountQueuingStrategy"; "Crypto"; "CryptoKey"; "CustomEvent"; "DOMException"; "DataView"; "Date"; "DecompressionStream"; "Error"; "EvalError"; "Event"; "EventTarget"; "File"; "FinalizationRegistry"; "Float32Array"; "Float64Array"; "FormData"; "Function"; "Headers"; "Infinity"; "Int16Array"; "Int32Array"; "Int8Array"; "Intl"; "Iterator"; "JSON"; "Map"; "Math"; "MessageChannel"; "MessageEvent"; "MessagePort"; "NaN"; "Navigator"; "Number"; "Object"; "Performance"; "PerformanceEntry"; "PerformanceMark"; "PerformanceMeasure"; "PerformanceObserver"; "PerformanceObserverEntryList"; "PerformanceResourceTiming"; "Promise"; "Proxy"; "RangeError"; "ReadableByteStreamController"; "ReadableStream"; "ReadableStreamBYOBReader"; "ReadableStreamBYOBRequest"; "ReadableStreamDefaultController"; "ReadableStreamDefaultReader"; "ReferenceError"; "Reflect"; "RegExp"; "Request"; "Response"; "Set"; "SharedArrayBuffer"; "String"; "SubtleCrypto"; "Symbol"; "SyntaxError"; "TextDecoder"; "TextDecoderStream"; "TextEncoder"; "TextEncoderStream"; "TransformStream"; "TransformStreamDefaultController"; "TypeError"; "URIError"; "URL"; "URLSearchParams"; "Uint16Array"; "Uint32Array"; "Uint8Array"; "Uint8ClampedArray"; "WeakMap"; "WeakRef"; "WeakSet"; "WebAssembly"; "WebSocket"; "WritableStream"; "WritableStreamDefaultController"; "WritableStreamDefaultWriter"; "atob"; "btoa"; "clearImmediate"; "clearInterval"; "clearTimeout"; "console"; "crypto"; "decodeURI"; "decodeURIComponent"; "encodeURI"; "encodeURIComponent"; "escape"; "eval"; "fetch"; "global"; "globalThis"; "isFinite"; "isNaN"; "navigator"; "parseFloat"; "parseInt"; "performance"; "process"; "queueMicrotask"; "setImmediate"; "setInterval"; "setTimeout"; "structuredClone"; "undefined"; "unescape" ])

let is_node_global (name : Rstr.t) : bool =
(Rlist.contains ~eq:Rstr.is_eq (node_global_names) (name))
