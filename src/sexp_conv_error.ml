(* Conv_error: Module for Handling Errors during Automated S-expression Conversions *)

open StdLabels
open Printf
open Sexp_conv

exception Of_sexp_error = Of_sexp_error

let[@inline never] error ~loc ~sexp msg =
  of_sexp_error (sprintf "%s_of_sexp: %s" loc msg) sexp
;;

let[@inline never] simple_error msg loc sexp = error ~loc ~sexp msg

(* Errors concerning tuples *)

let[@inline never] tuple_of_size_n_expected loc n sexp =
  error ~loc ~sexp (sprintf "tuple of size %d expected" n)
;;

let[@inline never] tuple_pair_expected loc name sexp =
  let msg = sprintf "%s_of_sexp: expected a pair beginning with label %s" loc name in
  of_sexp_error msg sexp
;;

let[@inline never] tuple_incorrect_label loc name pos sexp =
  let msg =
    sprintf "%s_of_sexp: incorrect label for element %s at position %i" loc name pos
  in
  of_sexp_error msg sexp
;;

(* Errors concerning sum types *)

let[@inline never] stag_no_args loc sexp =
  simple_error "this constructor does not take arguments" loc sexp
;;

let[@inline never] stag_incorrect_n_args loc tag sexp =
  error ~loc ~sexp (sprintf "sum tag %S has incorrect number of arguments" tag)
;;

let[@inline never] stag_takes_args loc sexp =
  simple_error "this constructor requires arguments" loc sexp
;;

let[@inline never] nested_list_invalid_sum loc sexp =
  simple_error "expected a variant type, saw a nested list" loc sexp
;;

let[@inline never] empty_list_invalid_sum loc sexp =
  simple_error "expected a variant type, saw an empty list" loc sexp
;;

let[@inline never] unexpected_stag loc expected_cnstrs sexp =
  let max_cnstrs = 10 in
  let expected_cnstrs =
    if List.length expected_cnstrs <= max_cnstrs
    then expected_cnstrs
    else List.filteri expected_cnstrs ~f:(fun i _ -> i < max_cnstrs) @ [ "..." ]
  in
  let expected_cnstrs_string = String.concat expected_cnstrs ~sep:" " in
  error
    ~loc
    ~sexp
    (sprintf "unexpected variant constructor; expected one of %s" expected_cnstrs_string)
;;

(* Errors concerning records *)

let[@inline never] record_sexp_bool_with_payload loc sexp =
  simple_error "record conversion: a [sexp.bool] field was given a payload" loc sexp
;;

let[@inline never] record_only_pairs_expected loc sexp =
  simple_error
    "record conversion: only pairs expected, their first element must be an atom"
    loc
    sexp
;;

let[@inline never] record_invalid_fields ~what ~loc fld_names sexp =
  let fld_names_str = String.concat fld_names ~sep:" " in
  error ~loc ~sexp (sprintf "%s: %s" what fld_names_str)
;;

let[@inline never] record_duplicate_fields loc fld_names sexp =
  record_invalid_fields ~what:"duplicate fields" ~loc fld_names sexp
;;

let[@inline never] record_missing_and_extra_fields loc sexp ~missing ~extras =
  match missing, extras with
  | [], [] -> assert false
  | _ :: _, [] -> record_invalid_fields ~what:"missing fields" ~loc missing sexp
  | [], _ :: _ -> record_invalid_fields ~what:"extra fields" ~loc extras sexp
  | _ :: _, _ :: _ ->
    let missing_fields = String.concat ~sep:" " missing in
    let extra_fields = String.concat ~sep:" " extras in
    error
      ~loc
      ~sexp
      (sprintf
         "extra fields found while some fields missing; extra fields: %s; missing \
          fields: %s"
         extra_fields
         missing_fields)
;;

let[@inline never] record_list_instead_atom loc sexp =
  simple_error "list expected for record, found atom instead" loc sexp
;;

let[@inline never] record_poly_field_value loc sexp =
  simple_error
    "cannot convert values of types resulting from polymorphic record fields"
    loc
    sexp
;;

(* Errors concerning polymorphic variants *)

exception No_variant_match

let[@inline never] no_variant_match () = raise No_variant_match

let[@inline never] no_matching_variant_found loc sexp =
  simple_error "no matching variant found" loc sexp
;;

let[@inline never] ptag_no_args loc sexp =
  simple_error "polymorphic variant does not take arguments" loc sexp
;;

let[@inline never] ptag_incorrect_n_args loc cnstr sexp =
  error
    ~loc
    ~sexp
    (sprintf "polymorphic variant tag %S has incorrect number of arguments" cnstr)
;;

let[@inline never] ptag_takes_args loc sexp =
  simple_error "polymorphic variant tag takes an argument" loc sexp
;;

let[@inline never] nested_list_invalid_poly_var loc sexp =
  simple_error "a nested list is an invalid polymorphic variant" loc sexp
;;

let[@inline never] empty_list_invalid_poly_var loc sexp =
  simple_error "the empty list is an invalid polymorphic variant" loc sexp
;;

let[@inline never] empty_type loc sexp =
  simple_error "trying to convert an empty type" loc sexp
;;

type nothing = |
