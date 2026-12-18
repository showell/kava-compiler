open Wasm_module

type import = { name : string; signature : function_type }

let fd_write = { name = "fd_write"; signature = { parameters = [ I32; I32; I32; I32 ]; results = [ I32 ] } }
let proc_exit = { name = "proc_exit"; signature = { parameters = [ I32 ]; results = [] } }
let args_sizes_get = { name = "args_sizes_get"; signature = { parameters = [ I32; I32 ]; results = [ I32 ] } }
let args_get = { name = "args_get"; signature = { parameters = [ I32; I32 ]; results = [ I32 ] } }

let imports ~exported = if exported then [ fd_write; proc_exit ] else [ fd_write; proc_exit; args_sizes_get; args_get ]

let start_index ~exported = List.length (imports ~exported)

let sizes_import = 2
let values_import = 3
