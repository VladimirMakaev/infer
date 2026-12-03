(* Each declaration below has one error of [@@deriving capture] in a signature. *)

type number_in_signature = {a: int [@pb 1]} [@@deriving capture]

type case_number_in_signature = A [@pb 0] [@@deriving capture]

type interned_in_signature [@@deriving capture] [@@pb.interned "types"]

type container_on_a_record = {a: int} [@@deriving capture] [@@pb.container]

(* no error *)
type ok [@@deriving capture]

type ok_container [@@deriving capture] [@@pb.container]
