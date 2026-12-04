(* Each declaration below has one error of [@@deriving capture] in a signature. *)

type number_in_signature = {a: int [@pb 1]} [@@deriving capture]

type case_number_in_signature = A [@pb 0] [@@deriving capture]

type interned_in_signature [@@deriving capture] [@@pb.interned "types"]

type container_on_a_record = {a: int} [@@deriving capture] [@@pb.container]

type container_on_an_option = int option [@@deriving capture] [@@pb.container]

type was_in_signature = {a: int [@pb.was "b"]} [@@deriving capture]

(* no error *)
type ok [@@deriving capture]

type ok_container [@@deriving capture] [@@pb.container]
