(* The module's function imports, one fact, from one question: does the
   module have exports? Every module imports WASI's fd_write (function 0)
   and proc_exit (1), which the runtime's routines call by those indexes.
   A module with no exports, a WASI command, also imports args_sizes_get
   (2) and args_get (3), which process.argv's routine calls. A module with
   exports is a page's: the canvas pages supply fd_write and proc_exit
   alone, so a module importing more would not load there, and
   Lower_refusals refuses process.argv in one by name. `_start` is the
   function just past the imports, so its index is this list's length,
   never a second constant. *)

open Wasm_module

type import = { name : string; signature : function_type }

let fd_write = { name = "fd_write"; signature = { parameters = [ I32; I32; I32; I32 ]; results = [ I32 ] } }
let proc_exit = { name = "proc_exit"; signature = { parameters = [ I32 ]; results = [] } }
let args_sizes_get = { name = "args_sizes_get"; signature = { parameters = [ I32; I32 ]; results = [ I32 ] } }
let args_get = { name = "args_get"; signature = { parameters = [ I32; I32 ]; results = [ I32 ] } }

let imports ~exported = if exported then [ fd_write; proc_exit ] else [ fd_write; proc_exit; args_sizes_get; args_get ]

(* `_start`'s index, the first past the imports. *)
let start_index ~exported = List.length (imports ~exported)

(* The argument pair's indexes, in a module with no exports (Arguments_runtime's
   array routine calls them; in a module with exports it is a stub). *)
let sizes_import = 2
let values_import = 3
