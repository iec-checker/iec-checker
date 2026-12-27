(* Names of types, interfaces, classes and programs are checked as written. *)
TYPE
  mode_t : (idle, run);
  BadMode : (stop, halt);              (* PLCOPEN-N4 *)
  level_t : INT (0..10);
  BadLevel : INT (0..10);              (* PLCOPEN-N4 *)
  word_t : WORD;
  BadWord : WORD;                      (* PLCOPEN-N4 *)
  alias_t : mode_t;
  BadAlias : mode_t;                   (* PLCOPEN-N4 *)
  samples_t : ARRAY [0..3] OF INT;
  BadSamples : ARRAY [0..3] OF INT;    (* PLCOPEN-N4 *)
  point_t : STRUCT x : INT; y : INT; END_STRUCT;
  BadPoint : STRUCT x : INT; END_STRUCT;  (* PLCOPEN-N4 *)
  text_t : STRING;
  BadText : STRING;                    (* PLCOPEN-N4 *)
  ptr_t : REF_TO INT;
  BadPtr : REF_TO INT;                 (* PLCOPEN-N4 *)
END_TYPE

INTERFACE i_feed
END_INTERFACE

INTERFACE IBad                         (* PLCOPEN-N4 *)
END_INTERFACE

CLASS valve
END_CLASS

CLASS BadValve                         (* PLCOPEN-N4 *)
END_CLASS

FUNCTION_BLOCK pump_fb
END_FUNCTION_BLOCK

PROGRAM main_prg
VAR the_mode : mode_t := idle; END_VAR
the_mode := run;
END_PROGRAM

PROGRAM BadPrg                         (* PLCOPEN-N4 *)
END_PROGRAM
