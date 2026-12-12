(* Keep an OCaml .ml in sync with its .mli.

   Missing declarations are inserted near their .mli neighbours, so the two
   files keep roughly the same top-level order.  Stubs are generated where a
   declaration can be invented (functions, abstract types, module shells) and
   copied verbatim where the .mli already contains a valid .ml definition
   (type definitions, exceptions, externals, aliases, ...).

   Run with the compiler libraries loaded:

     ocaml -I +compiler-libs ocamlcommon.cma sync_mli.ml <file.mli> <file.ml> [<mli-name> <ml-name>]

   The optional names are used in parse errors, so a caller can pass the real
   paths while the parser reads temporary files.

   Output:

     OK <inserted_count> <first_line> <warning_count>
     <new .ml contents>

   or

     ERR
     <message>
*)

open Parsetree
open Asttypes

exception Fail of string

let fail fmt = Printf.ksprintf (fun message -> raise (Fail message)) fmt

let warnings = ref []

let warn fmt =
  Printf.ksprintf (fun message -> warnings := message :: !warnings) fmt

let read_file path =
  try In_channel.with_open_bin path In_channel.input_all
  with Sys_error message -> fail "cannot read %s: %s" path message

let lexbuf fname text =
  let lexbuf = Lexing.from_string text in
  lexbuf.lex_curr_p <-
    { lexbuf.lex_curr_p with pos_fname = fname; pos_lnum = 1 };
  lexbuf

let parse_mli fname text = Parse.interface (lexbuf fname text)
let parse_ml fname text = Parse.implementation (lexbuf fname text)

(* ------------------------------------------------------------------ text -- *)

let slice text start stop =
  if start < 0 || stop < start || stop > String.length text then ""
  else String.sub text start (stop - start)

let source_indent text loc =
  let start = loc.Location.loc_start.pos_cnum in
  let bol = loc.Location.loc_start.pos_bol in
  let column = start - bol in
  if column > 0 && column <= String.length text then
    let prefix = String.sub text bol column in
    if String.for_all (fun c -> c = ' ' || c = '\t') prefix then column else 0
  else 0

let line_start_after text pos =
  let pos = min (max pos 0) (String.length text) in
  match String.index_from_opt text pos '\n' with
  | Some index -> index + 1
  | None -> String.length text

let line_start_before text pos =
  let rec loop index =
    if index <= 0 then 0
    else if text.[index - 1] = '\n' then index
    else loop (index - 1)
  in
  loop (min (max pos 0) (String.length text))

let normalize_ws text =
  let buffer = Buffer.create (String.length text) in
  let pending_space = ref false in
  String.iter
    (fun character ->
      match character with
      | ' ' | '\t' | '\n' | '\r' -> pending_space := Buffer.length buffer > 0
      | _ ->
          if !pending_space then Buffer.add_char buffer ' ';
          pending_space := false;
          Buffer.add_char buffer character)
    text;
  Buffer.contents buffer

(* Whitespace is counted from the item's column.  The first line of a source
   slice starts at the item's first token and therefore carries no indent. *)
let take_indent count line =
  let width = String.length line in
  let rec loop index =
    if index < count && index < width
       && (line.[index] = ' ' || line.[index] = '\t')
    then loop (index + 1)
    else index
  in
  let skipped = loop 0 in
  String.sub line skipped (width - skipped)

let rebase ~src_indent ~dst_indent text =
  let lines = String.split_on_char '\n' text in
  let rec add_indent first = function
    | [] -> []
    | line :: rest ->
        let line =
          if line = "" then ""
          else if first then dst_indent ^ line
          else dst_indent ^ take_indent src_indent line
        in
        line :: add_indent false rest
  in
  String.concat "\n" (add_indent true lines)

let indent_lines indent text =
  if text = "" then ""
  else
    let lines = String.split_on_char '\n' text in
    String.concat "\n"
      (List.map (fun line -> if line = "" then "" else indent ^ line) lines)

(* ------------------------------------------------------------------- AST -- *)

let vkey name = "v:" ^ name
let tkey name = "t:" ^ name
let ekey name = "e:" ^ name
let mkey name = "m:" ^ name
let mtkey name = "mt:" ^ name
let ckey name = "c:" ^ name
let ctkey name = "ct:" ^ name

let rec pattern_names acc pattern =
  match pattern.ppat_desc with
  | Ppat_var { txt; _ } -> txt :: acc
  | Ppat_alias (inner, _) -> pattern_names acc inner
  | Ppat_constraint (inner, _) -> pattern_names acc inner
  | Ppat_or (left, right) -> pattern_names (pattern_names acc left) right
  | Ppat_exception inner | Ppat_lazy inner -> pattern_names acc inner
  | Ppat_tuple (patterns, _) ->
      List.fold_left (fun acc (_, pattern) -> pattern_names acc pattern) acc
        patterns
  | _ -> acc

let type_is_abstract type_declaration =
  match type_declaration.ptype_kind with
  | Ptype_abstract -> type_declaration.ptype_manifest = None
  | _ -> false

(* Abstract types have no .ml representation to copy.  Insert "= unit" after
   each abstract type name in a copied group, leaving defined members alone. *)
let patch_abstract_types item_start item_source type_declarations =
  let insertions =
    type_declarations
    |> List.filter type_is_abstract
    |> List.map (fun type_declaration ->
           ( type_declaration.ptype_name.loc.loc_end.pos_cnum - item_start,
             " = unit" ))
    |> List.sort (fun (a, _) (b, _) -> compare b a)
  in
  List.fold_left
    (fun source (offset, text) ->
      if offset < 0 || offset > String.length source then source
      else
        String.sub source 0 offset
        ^ text
        ^ String.sub source offset (String.length source - offset))
    item_source insertions

let is_plain_name name =
  let is_letter character =
    (character >= 'a' && character <= 'z')
    || (character >= 'A' && character <= 'Z')
  in
  let is_digit character = character >= '0' && character <= '9' in
  String.length name > 0
  && (let first = name.[0] in first = '_' || is_letter first)
  && String.for_all
       (fun character ->
         character = '_' || character = '\'' || is_letter character
         || is_digit character)
       name

(* Operator names such as [+] and [let*] must be parenthesised in a binding,
   while ordinary identifiers must not be. *)
let binding_name name =
  if is_plain_name name then name else "(" ^ name ^ ")"

let rec arrow_labels acc (typ : core_type) =
  match typ.ptyp_desc with
  | Ptyp_poly (_, body) | Ptyp_alias (body, _) -> arrow_labels acc body
  | Ptyp_arrow (label, _, result) -> arrow_labels (label :: acc) result
  | _ -> List.rev acc

let label_pattern = function
  | Nolabel -> "_"
  | Labelled name -> "~" ^ name
  | Optional name -> "?" ^ name

let value_stub name typ =
  match arrow_labels [] typ with
  | [] -> Printf.sprintf "let %s = failwith %S" (binding_name name) ("TODO: " ^ name)
  | labels ->
      let patterns = String.concat " " (List.map label_pattern labels) in
      Printf.sprintf "let %s = fun %s -> failwith %S"
        (binding_name name) patterns ("TODO: " ^ name)

(* Resolve a module signature, including module types declared in the same
   scope.  This lets "module M : S" generate the same shell body as an inline
   "module M : sig ... end". *)
let rec inner_signature modtypes seen module_type =
  match module_type.pmty_desc with
  | Pmty_signature signature -> Some signature
  | Pmty_functor (_, body) -> inner_signature modtypes seen body
  | Pmty_ident { txt = Lident name; _ } ->
      if List.mem name seen then None
      else (
        match Hashtbl.find_opt modtypes name with
        | Some definition -> inner_signature modtypes (name :: seen) definition
        | None -> None)
  | _ -> None

let collect_modtypes signature =
  let table = Hashtbl.create 8 in
  List.iter
    (fun item ->
      match item.psig_desc with
      | Psig_modtype { pmtd_name; pmtd_type = Some definition; _ } ->
          Hashtbl.replace table pmtd_name.txt definition
      | _ -> ())
    signature;
  table

let merge_modtypes outer local =
  let table = Hashtbl.copy outer in
  Hashtbl.iter
    (fun name definition -> Hashtbl.replace table name definition)
    local;
  table

(* ------------------------------------------------------------ declaration -- *)

type stub =
  | Copy
  | Patched of string
  | Generated of string
  | Module_stub of { text : string; inner : signature }
  | Skip of string

type mli_decl = {
  kind : string;
  keys : string list;
  source : string;
  source_indent : int;
  stub : stub;
  inner : signature option;
}

let rec make_mli_decl ~mli_text ~modtypes item =
  let source_start = item.psig_loc.loc_start.pos_cnum in
  let source_stop = item.psig_loc.loc_end.pos_cnum in
  let source = slice mli_text source_start source_stop in
  let source_indent = source_indent mli_text item.psig_loc in
  let decl kind keys stub inner =
    Some { kind; keys; source; source_indent; stub; inner }
  in
  match item.psig_desc with
  | Psig_value value ->
      let name = value.pval_name.txt in
      let stub =
        if value.pval_prim <> [] then Copy
        else Generated (value_stub name value.pval_type)
      in
      decl "value" [ vkey name ] stub None
  | Psig_type (_, type_declarations) ->
      let keys = List.map (fun td -> tkey td.ptype_name.txt) type_declarations in
      let stub =
        if List.exists type_is_abstract type_declarations then
          Patched (patch_abstract_types source_start source type_declarations)
        else Copy
      in
      decl "type" keys stub None
  | Psig_typesubst type_declarations ->
      let keys = List.map (fun td -> tkey td.ptype_name.txt) type_declarations in
      decl "type substitution" keys
        (Skip "type substitutions (:=) are not supported") None
  | Psig_typext extension ->
      let keys =
        List.map
          (fun constructor -> "xt:" ^ constructor.pext_name.txt)
          extension.ptyext_constructors
      in
      let keys =
        if keys = [] then [ "tx:" ^ normalize_ws source ] else keys
      in
      decl "type extension" keys Copy None
  | Psig_exception exception_ ->
      let name = exception_.ptyexn_constructor.pext_name.txt in
      decl "exception" [ ekey name ] Copy None
  | Psig_module module_declaration -> (
      match module_declaration.pmd_name.txt with
      | None -> None
      | Some name ->
          let inner = inner_signature modtypes [] module_declaration.pmd_type in
          let stub =
            match module_declaration.pmd_type.pmty_desc with
            | Pmty_alias _ -> Copy
            | _ ->
                Module_stub
                  { text = source; inner = Option.value ~default:[] inner }
          in
          decl "module" [ mkey name ] stub inner)
  | Psig_recmodule declarations ->
      let names = List.filter_map (fun md -> md.pmd_name.txt) declarations in
      decl "recursive module" (List.map mkey names)
        (Skip "recursive module declarations are not supported") None
  | Psig_modtype module_type_declaration ->
      let name = module_type_declaration.pmtd_name.txt in
      let stub =
        match module_type_declaration.pmtd_type with
        | Some _ -> Copy
        | None -> Generated (Printf.sprintf "module type %s = sig\nend" name)
      in
      decl "module type" [ mtkey name ] stub None
  | Psig_modsubst module_substitution ->
      decl "module substitution" [ mkey module_substitution.pms_name.txt ]
        (Skip "module substitutions (:=) are not supported") None
  | Psig_modtypesubst module_type_declaration ->
      decl "module type substitution"
        [ mtkey module_type_declaration.pmtd_name.txt ]
        (Skip "module type substitutions are not supported") None
  | Psig_open _ -> decl "open" [ "op:" ^ normalize_ws source ] Copy None
  | Psig_include _ ->
      (* An .mli [include] names a module type, while an .ml [include] names a
         module.  Copying the text is therefore not reliable. *)
      decl "include" [ "in:" ^ normalize_ws source ]
        (Skip "include declarations are not copied; add the members manually")
        None
  | Psig_class class_descriptions ->
      let names = List.map (fun cd -> cd.pci_name.txt) class_descriptions in
      decl "class" (List.map ckey names)
        (Skip "class declarations are not supported") None
  | Psig_class_type class_type_declarations ->
      let names =
        List.map (fun ctd -> ctd.pci_name.txt) class_type_declarations
      in
      decl "class type" (List.map ctkey names)
        (Skip "class type declarations are not supported") None
  | Psig_attribute _ | Psig_extension _ -> None

and render_stub ~mli_text ~modtypes ~indent declaration =
  match declaration.stub with
  | Copy ->
      Some
        (rebase ~src_indent:declaration.source_indent ~dst_indent:indent
           declaration.source)
  | Patched source ->
      Some
        (rebase ~src_indent:declaration.source_indent ~dst_indent:indent source)
  | Generated source -> Some (indent_lines indent source)
  | Module_stub { text; inner } ->
      let body_indent = String.make (declaration.source_indent + 2) ' ' in
      let end_indent = String.make declaration.source_indent ' ' in
      let body =
        render_signature_body ~mli_text ~outer_modtypes:modtypes
          ~indent:body_indent inner
      in
      let full =
        if body = "" then text ^ " = struct\n" ^ end_indent ^ "end"
        else text ^ " = struct\n" ^ body ^ "\n" ^ end_indent ^ "end"
      in
      Some
        (rebase ~src_indent:declaration.source_indent ~dst_indent:indent full)
  | Skip _ -> None

and render_signature_body ~mli_text ~outer_modtypes ~indent signature =
  let modtypes = merge_modtypes outer_modtypes (collect_modtypes signature) in
  let declarations =
    List.filter_map (make_mli_decl ~mli_text ~modtypes) signature
  in
  declarations
  |> List.filter_map (fun declaration ->
         match render_stub ~mli_text ~modtypes ~indent declaration with
         | Some block -> Some block
         | None ->
             warn "not generated inside a module body (%s): %s"
               (describe declaration)
               (match declaration.stub with Skip reason -> reason | _ -> "");
             None)
  |> String.concat "\n\n"

and describe declaration =
  match declaration.keys with
  | [] -> declaration.kind
  | keys -> declaration.kind ^ " " ^ String.concat "," keys

(* ---------------------------------------------------------------- .ml side -- *)

type ml_inner = {
  struct_start : int;
  end_pos : int;
  items : structure;
}

type ml_decl = {
  keys : string list;
  start_off : int;
  stop_off : int;
  inner : ml_inner option;
}

let rec unwrap_module_expr module_expr =
  match module_expr.pmod_desc with
  | Pmod_constraint (inner, _) -> unwrap_module_expr inner
  | Pmod_functor (_, body) -> unwrap_module_expr body
  | _ -> module_expr

let module_inner ml_text module_expr =
  let module_expr = unwrap_module_expr module_expr in
  match module_expr.pmod_desc with
  | Pmod_structure items ->
      let start = module_expr.pmod_loc.loc_start.pos_cnum in
      let stop = module_expr.pmod_loc.loc_end.pos_cnum in
      let end_pos =
        let candidate = stop - 3 in
        if candidate >= 0 && candidate + 3 <= String.length ml_text
           && String.sub ml_text candidate 3 = "end"
        then candidate
        else stop
      in
      Some { struct_start = start + 6; end_pos; items }
  | _ -> None

let make_ml_decl ml_text item =
  let start_off = item.pstr_loc.loc_start.pos_cnum in
  let stop_off = item.pstr_loc.loc_end.pos_cnum in
  let source = slice ml_text start_off stop_off in
  let decl keys inner = Some { keys; start_off; stop_off; inner } in
  match item.pstr_desc with
  | Pstr_value (_, value_bindings) ->
      let names =
        List.concat_map
          (fun binding -> List.rev (pattern_names [] binding.pvb_pat))
          value_bindings
      in
      decl (List.map vkey (List.sort_uniq String.compare names)) None
  | Pstr_primitive value -> decl [ vkey value.pval_name.txt ] None
  | Pstr_type (_, type_declarations) ->
      decl
        (List.map (fun td -> tkey td.ptype_name.txt) type_declarations)
        None
  | Pstr_typext extension ->
      let keys =
        List.map
          (fun constructor -> "xt:" ^ constructor.pext_name.txt)
          extension.ptyext_constructors
      in
      let keys =
        if keys = [] then [ "tx:" ^ normalize_ws source ] else keys
      in
      decl keys None
  | Pstr_exception exception_ ->
      decl [ ekey exception_.ptyexn_constructor.pext_name.txt ] None
  | Pstr_module module_binding -> (
      match module_binding.pmb_name.txt with
      | None -> None
      | Some name ->
          decl [ mkey name ] (module_inner ml_text module_binding.pmb_expr))
  | Pstr_recmodule module_bindings ->
      let names =
        List.filter_map (fun mb -> mb.pmb_name.txt) module_bindings
      in
      decl (List.map mkey names) None
  | Pstr_modtype module_type_declaration ->
      decl [ mtkey module_type_declaration.pmtd_name.txt ] None
  | Pstr_open _ -> decl [ "op:" ^ normalize_ws source ] None
  | Pstr_include _ -> decl [ "in:" ^ normalize_ws source ] None
  | Pstr_class class_declarations ->
      decl (List.map (fun cd -> ckey cd.pci_name.txt) class_declarations) None
  | Pstr_class_type class_type_declarations ->
      decl
        (List.map (fun ctd -> ctkey ctd.pci_name.txt) class_type_declarations)
        None
  | Pstr_eval _ | Pstr_attribute _ | Pstr_extension _ -> None

let index_ml declarations =
  let by_key = Hashtbl.create 64 in
  List.iter
    (fun declaration ->
      List.iter
        (fun key ->
          if not (Hashtbl.mem by_key key) then Hashtbl.add by_key key declaration)
        declaration.keys)
    declarations;
  by_key

(* --------------------------------------------------------------- insertion -- *)

type status =
  | Present of int * int
  | Partial
  | Absent

type insertion = {
  ins_pos : int;
  ins_order : int;
  ins_block : string;
  ins_verbatim : bool;
  ins_indent : string;
  ins_close_indent : string;
}

let insertions = ref []
let order_counter = ref 0

let body_indent ml_text items fallback =
  match items with
  | [] -> fallback ^ "  "
  | first :: _ ->
      let loc = first.pstr_loc in
      let column = loc.loc_start.pos_cnum - loc.loc_start.pos_bol in
      if column = 0 then ""
      else if column > 0 && column <= String.length ml_text then
        let prefix = String.sub ml_text loc.loc_start.pos_bol column in
        if String.for_all (fun c -> c = ' ' || c = '\t') prefix then prefix
        else fallback ^ "  "
      else fallback ^ "  "

let rec sync_scope ~mli_text ~ml_text ~outer_modtypes ~mli_sig ~ml_items
    ~target_indent ~append_pos ~end_pos ~nested ~close_indent =
  let modtypes = merge_modtypes outer_modtypes (collect_modtypes mli_sig) in
  let mli_decls =
    List.filter_map (make_mli_decl ~mli_text ~modtypes) mli_sig
  in
  let ml_decls = List.filter_map (make_ml_decl ml_text) ml_items in
  let by_key = index_ml ml_decls in
  let declarations = Array.of_list mli_decls in
  let count = Array.length declarations in
  let status = Array.make count Absent in
  let matched_ml = Array.make count None in
  for index = 0 to count - 1 do
    let declaration = declarations.(index) in
    let found = List.filter (Hashtbl.mem by_key) declaration.keys in
    let matched =
      List.filter_map (Hashtbl.find_opt by_key) declaration.keys
    in
    if declaration.keys <> [] && List.length found = List.length declaration.keys
    then (
      let starts = List.map (fun (ml : ml_decl) -> ml.start_off) matched in
      let stops = List.map (fun (ml : ml_decl) -> ml.stop_off) matched in
      status.(index) <-
        Present
          (List.fold_left min max_int starts, List.fold_left max min_int stops);
      matched_ml.(index) <- (match matched with ml :: _ -> Some ml | [] -> None))
    else if found <> [] then status.(index) <- Partial
  done;

  (* Use the furthest preceding match and the earliest following match.  When
     the .ml is already out of order this keeps a new declaration after every
     .mli predecessor that exists in the file, instead of trusting only the
     nearest neighbour. *)
  let backward = Array.make count None in
  let furthest_end = ref None in
  for index = 0 to count - 1 do
    backward.(index) <- !furthest_end;
    match status.(index) with
    | Present (_, stop) ->
        furthest_end :=
          Some
            (match !furthest_end with
            | None -> stop
            | Some previous -> max previous stop)
    | Partial | Absent -> ()
  done;

  let forward = Array.make count None in
  let earliest_start = ref None in
  for index = count - 1 downto 0 do
    forward.(index) <- !earliest_start;
    match status.(index) with
    | Present (start, _) ->
        earliest_start :=
          Some
            (match !earliest_start with
            | None -> start
            | Some following -> min following start)
    | Partial | Absent -> ()
  done;

  let insertion_after position =
    let position = line_start_after ml_text position in
    if nested && end_pos < String.length ml_text && position >= end_pos then
      (end_pos, true)
    else (min position (String.length ml_text), false)
  in
  let insertion_before position =
    (line_start_before ml_text position, false)
  in
  let insertion_end = (append_pos, false) in

  for index = 0 to count - 1 do
    let declaration = declarations.(index) in
    incr order_counter;
    let order = !order_counter in
    match status.(index) with
    | Partial ->
        warn "partially present in the .ml: %s" (describe declaration)
    | Present _ -> (
        match (declaration.inner, matched_ml.(index)) with
        | Some inner_signature, Some ml_declaration -> (
            match ml_declaration.inner with
            | Some inner ->
                let indent =
                  body_indent ml_text inner.items target_indent
                in
                sync_scope ~mli_text ~ml_text ~outer_modtypes:modtypes
                  ~mli_sig:inner_signature ~ml_items:inner.items
                  ~target_indent:indent ~append_pos:inner.struct_start
                  ~end_pos:inner.end_pos ~nested:true
                  ~close_indent:target_indent
            | None -> ())
        | _ -> ())
    | Absent -> (
        match declaration.stub with
        | Skip reason ->
            warn "not inserted (%s): %s" reason (describe declaration)
        | _ ->
            let position =
              match backward.(index) with
              | Some stop -> insertion_after stop
              | None -> (
                  match forward.(index) with
                  | Some start -> insertion_before start
                  | None -> insertion_end)
            in
            let pos, verbatim = position in
            match render_stub ~mli_text ~modtypes
                    ~indent:target_indent declaration with
            | Some block ->
                insertions :=
                  {
                    ins_pos = pos;
                    ins_order = order;
                    ins_block = block;
                    ins_verbatim = verbatim;
                    ins_indent = target_indent;
                    ins_close_indent = close_indent;
                  }
                  :: !insertions
            | None -> ())
  done

(* ------------------------------------------------------------------ output -- *)

let trailing_newlines text pos =
  let rec loop index count =
    if index < 0 then count
    else if text.[index] = '\n' then loop (index - 1) (count + 1)
    else count
  in
  loop (pos - 1) 0

let padded_prefix text pos =
  if pos <= 0 then ""
  else
    let count = trailing_newlines text pos in
    if count >= 2 then ""
    else if count = 1 then "\n"
    else "\n\n"

let padded_suffix text pos =
  if pos >= String.length text then "\n"
  else if text.[pos] = '\n' then "\n"
  else "\n\n"

let count_newlines text offset =
  let count = ref 0 in
  let limit = min offset (String.length text) in
  for index = 0 to limit - 1 do
    if text.[index] = '\n' then incr count
  done;
  !count

let apply_insertions ml_text =
  let sorted =
    List.sort
      (fun left right ->
        if left.ins_pos <> right.ins_pos then compare left.ins_pos right.ins_pos
        else compare left.ins_order right.ins_order)
      !insertions
  in
  let groups = ref [] in
  List.iter
    (fun insertion ->
      match !groups with
      | (pos, verbatim, indent, close_indent, blocks) :: rest
        when pos = insertion.ins_pos ->
          groups :=
            ( pos,
              verbatim || insertion.ins_verbatim,
              indent,
              close_indent,
              blocks @ [ insertion.ins_block ] )
            :: rest
      | _ ->
          groups :=
            ( insertion.ins_pos,
              insertion.ins_verbatim,
              insertion.ins_indent,
              insertion.ins_close_indent,
              [ insertion.ins_block ] )
            :: !groups)
    sorted;
  let groups = List.rev !groups in
  let buffer = Buffer.create (String.length ml_text + 512) in
  let last = ref 0 in
  let first_stub_offset = ref None in
  let inserted = ref 0 in
  List.iter
    (fun (pos, verbatim, indent, close_indent, blocks) ->
      let pos = min (max pos 0) (String.length ml_text) in
      if pos >= !last then begin
        Buffer.add_substring buffer ml_text !last (pos - !last);
        if !first_stub_offset = None then
          if verbatim then
            first_stub_offset := Some (Buffer.length buffer + 1)
          else
            first_stub_offset :=
              Some
                (Buffer.length buffer
                + String.length (padded_prefix ml_text pos));
        if verbatim then begin
          Buffer.add_char buffer '\n';
          Buffer.add_string buffer (String.concat "\n" blocks);
          Buffer.add_char buffer '\n';
          Buffer.add_string buffer close_indent
        end
        else begin
          Buffer.add_string buffer (padded_prefix ml_text pos);
          Buffer.add_string buffer (String.concat "\n\n" blocks);
          Buffer.add_string buffer (padded_suffix ml_text pos)
        end;
        inserted := !inserted + List.length blocks;
        last := pos
      end)
    groups;
  Buffer.add_substring buffer ml_text !last (String.length ml_text - !last);
  let new_text = Buffer.contents buffer in
  let first_line =
    match !first_stub_offset with
    | None -> 1
    | Some offset -> 1 + count_newlines new_text offset
  in
  (new_text, !inserted, first_line)

let message_of_exn exn =
  let buffer = Buffer.create 256 in
  let formatter = Format.formatter_of_buffer buffer in
  (try Location.report_exception formatter exn
   with _ -> Format.pp_print_string formatter (Printexc.to_string exn));
  Format.pp_print_flush formatter ();
  Buffer.contents buffer

let () =
  try
    if Array.length Sys.argv < 3 then
      fail "usage: sync_mli.ml <file.mli> <file.ml>";
    let mli_path = Sys.argv.(1) in
    let ml_path = Sys.argv.(2) in
    let mli_name =
      if Array.length Sys.argv > 3 then Sys.argv.(3) else mli_path
    in
    let ml_name = if Array.length Sys.argv > 4 then Sys.argv.(4) else ml_path in
    let mli_text = read_file mli_path in
    let ml_text = read_file ml_path in
    let mli_sig = parse_mli mli_name mli_text in
    let ml_items = parse_ml ml_name ml_text in
    sync_scope ~mli_text ~ml_text ~outer_modtypes:(Hashtbl.create 0) ~mli_sig
      ~ml_items ~target_indent:"" ~append_pos:(String.length ml_text)
      ~end_pos:(String.length ml_text) ~nested:false ~close_indent:"";
    let new_text, inserted, first_line = apply_insertions ml_text in
    List.iter
      (fun warning -> Printf.eprintf "warning: %s\n" warning)
      (List.rev !warnings);
    Printf.printf "OK %d %d %d\n%s" inserted first_line
      (List.length !warnings) new_text
  with
  | Fail message -> Printf.printf "ERR\n%s\n" message
  | Sys_error message -> Printf.printf "ERR\n%s\n" message
  | exn -> Printf.printf "ERR\n%s\n" (message_of_exn exn)
