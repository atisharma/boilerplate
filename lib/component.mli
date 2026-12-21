(** Component lifecycle and component-owned registrations. *)

type state =
  | Unmounted
  | Mounting
  | Mounted
  | Active
  | Deactivating
  | Unmounting
  | Failed

type dependency = {
  name : string;
  dependency_state : state option;
  (** [None] means that the dependency is missing. *)
}

type disposer = unit -> (unit, string) result

type t

exception Invalid_transition of state * state
exception Invalid_registration of string

val create : unit -> t
val state : t -> state
val state_to_string : state -> string

(** Apply a legal state transition, or raise [Invalid_transition]. *)
val transition : t -> state -> unit

(** Register a disposer owned by this component. Registration is legal while
    mounting, during an activation attempt, and while active. *)
val register : t -> string -> disposer -> unit

(** Check dependencies in declaration order before mounting. Mount work may
    register disposers. Own-work failure rolls back owned registrations and
    enters [Failed]. *)
val mount :
  dependencies:dependency list ->
  (register:(string -> disposer -> unit) -> (unit, string) result) ->
  t ->
  (unit, string) result

(** Check dependencies before activation work. Activation work may register
    disposers. Own-work failure rolls back all owned registrations and enters
    [Failed] through [Mounted]. *)
val activate :
  dependencies:dependency list ->
  (register:(string -> disposer -> unit) -> (unit, string) result) ->
  t ->
  (unit, string) result

(** Deactivate without user work or disposal. Invalid transitions raise. *)
val deactivate : t -> unit

(** Dispose owned registrations in reverse registration order. Disposer
    failure enters [Failed]; a later unmount does not rerun disposed entries. *)
val unmount : t -> (unit, string) result
