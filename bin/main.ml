(* tc.ml *)
open Llvm

let () =
  (* 1. Grab the filename from arguments *)
  if Array.length Sys.argv < 2 then (
    prerr_endline "Usage: ./tc <file.ll>";
    exit 1
  );
  let filename = Sys.argv.(1) in

  (* 2. Create a global context (manages types and constants) *)
  let context = global_context () in

  (* 3. Load the .ll file into a memory buffer *)
  let mb = 
    try MemoryBuffer.of_file filename 
    with _ -> 
      failwith (Printf.sprintf "Could not open file: %s" filename) 
  in

  (* 4. Parse the IR. This returns a 'module' or raises an error *)
  let m =
    try Llvm_irreader.parse_ir context mb with
    | Llvm_irreader.Error msg ->
        prerr_endline ("Parse Error: " ^ msg);
        exit 1
  in

  (* 5. Print high-level "AST" info *)
(*  Printf.printf "Successfully parsed module: %s\n" (module_id m);*)

  iter_functions (fun f ->
    Printf.printf "Function: %s\n" (value_name f);
    
    (* Iterate over Basic Blocks *)
    iter_blocks (fun bb ->
      Printf.printf "  Block: %s\n" (value_name @@ value_of_block bb);
      
      (* Iterate over Instructions *)
      iter_instrs (fun instr ->
        (* Print the instruction as a string *)
        let instr_str = string_of_llvalue instr in
        Printf.printf "    Instr: %s\n" instr_str;

        (* Check for our specific '!sec' metadata *)
        let md = has_metadata instr in
        if md then (
          match metadata instr (mdkind_id context "sec") with
          | Some m_node -> 
              Printf.printf "      -> Found !sec metadata: %s\n" (string_of_llvalue m_node)
          | None -> ()
        )
      ) bb
    ) f
  ) m;

  (* Clean up (Optional in OCaml, but good practice with C bindings) *)
  dispose_module m
