(** Bounded PNG, JPEG, WebP, and GIF attachments. Images are validated by magic
    bytes only; no decoder, resizing, or OCR is performed. *)

type t = {
  mime_type : string;
  data : string;
  byte_size : int;
}

val max_raw_bytes : int
val max_base64_bytes : int
val max_images_per_message : int
val max_images_per_request : int
val supported_mime_types : string list

val encode_base64 : string -> string
val decode_base64 : string -> (string, string) result
val sniff_mime : string -> (string, string) result
val validate : mime_type:string -> data:string -> (t, string) result
val of_json : Yojson.Basic.t -> (t, string) result
val to_json : t -> Yojson.Basic.t
val placeholder : t -> string
val data_uri : t -> string

val make_user_content : text:string -> t list -> Yojson.Basic.t
val validate_content : Yojson.Basic.t -> (int, string) result
val validate_message_content : role:string -> Yojson.Basic.t -> (int, string) result
val validate_request :
  supports_images:bool -> (string * Yojson.Basic.t) list -> (unit, string) result
val api_user_content : Yojson.Basic.t -> (Yojson.Basic.t * int, string) result

(** Replace image payloads with bounded text placeholders for display and token
    estimates. Invalid image blocks become an invalid-image placeholder. *)
val safe_content : Yojson.Basic.t -> Yojson.Basic.t

(** Load a regular file below [root]. Relative paths may be rejected when
    [relative_only] is true; absolute paths are otherwise accepted only when
    their canonical target remains below [root]. Symlink targets must remain
    inside [root]. *)
val load_path : root:string -> relative_only:bool -> string -> (t, string) result
