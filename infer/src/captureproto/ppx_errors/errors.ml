(* Each declaration below has one local error of [@@deriving capture]. *)

type missing_number = {a: int} [@@deriving capture]

type number_and_derived = {a: int [@pb 1] [@pb.derived 0]} [@@deriving capture]

type number_zero = {a: int [@pb 0]} [@@deriving capture]

type number_reserved = {a: int [@pb 19000]} [@@deriving capture]

type number_too_large = {a: int [@pb 536870912]} [@@deriving capture]

type number_twice = {a: int [@pb 1]; b: int [@pb 1]} [@@deriving capture]

type derived_reads_derived = {a: int [@pb 1]; b: int [@pb.derived a]; c: int [@pb.derived b]}
[@@deriving capture]

type 'a type_parameter = {a: int [@pb 1]} [@@deriving capture]

type constructor_without_number = A [@pb 1] | B of int [@@deriving capture]

type gadt = A : gadt [@pb 1] [@@deriving capture]

type enum_without_zero = A [@pb 1] | B [@pb 2] [@@deriving capture]

type enum_negative = A [@pb 0] | B [@pb -1] [@@deriving capture]

type case_number_reserved = A [@pb 1] | B of int [@pb 19500] [@@deriving capture]

type case_twice = A [@pb 1] | B of int [@pb 1] [@@deriving capture]

type tuple_payload = A [@pb 1] | B of int * int [@pb 2] [@@deriving capture]

type derived_in_inline_record = A of {x: int [@pb.derived 0]} [@pb 1] [@@deriving capture]

type abstract [@@deriving capture]

type tuple_alias = int * int [@@deriving capture]

type tuple_names_count = int * int [@@deriving capture] [@@pb.tuple ["a"]]

type tuple_names_literals = int * int [@@deriving capture] [@@pb.tuple [a; b]]

type alias_of_option_list = int option list [@@deriving capture]

type open_type = .. [@@deriving capture]

type interned_alias = int [@@deriving capture] [@@pb.interned "types"]

type option_of_option = {a: int option option [@pb 1]} [@@deriving capture]

type list_of_lists = {a: int list list [@pb 1]} [@@deriving capture]

type array_of_options = {a: int option array [@pb 1]} [@@deriving capture]

type field_type_parameter = {a: int M.t [@pb 1]} [@@deriving capture]

type anonymous_tuple = {a: int * int [@pb 1]} [@@deriving capture]

type unsupported = {a: < x: int > [@pb 1]} [@@deriving capture]

type functor_application = {a: F(X).t [@pb 1]} [@@deriving capture]

type container_on_a_list = int list [@@deriving capture] [@@pb.container]

(* no error: the declarations compile *)
type ok = {a: int [@pb 1]; b: string option [@pb 2]} [@@deriving capture]
