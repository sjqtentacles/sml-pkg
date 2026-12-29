(* cli.sml

   Implementation of the declarative argument parser described in cli.sig.
   Everything here is pure Standard ML over the Basis library. *)

structure Cli :> CLI =
struct
  datatype argType = Flag | IntOpt | StrOpt

  type arg = {
    long     : string,
    short    : char option,
    argType  : argType,
    required : bool,
    repeated : bool,
    default  : string option,
    help     : string
  }

  (* A spec carries its name/blurb, declared args (kept in declaration order
     by appending), and named subcommands paired with their own specs. *)
  datatype spec = Spec of {
    name : string,
    about : string,
    args : arg list,
    subs : (string * spec) list
  }

  datatype value =
      VBool   of bool
    | VInt    of int
    | VString of string
    | VList   of string list

  (* Bindings map a long name to its recovered value, plus every value of a
     repeated integer option (empty for all other kinds). *)
  datatype result = Result of {
    cmd : string list,
    positionals : string list,
    bindings : (string * value * int list) list
  }

  type error = string

  datatype 'a parsed = Ok of 'a | Err of error

  (* ---- Building a spec ------------------------------------------------- *)

  fun spec name about = Spec {name = name, about = about, args = [], subs = []}

  fun addArg a (Spec {name, about, args, subs}) =
    Spec {name = name, about = about, args = args @ [a], subs = subs}

  fun flag long short help =
    addArg {long = long, short = short, argType = Flag, required = false,
            repeated = false, default = NONE, help = help}

  fun intOpt long short {required, default} help =
    addArg {long = long, short = short, argType = IntOpt, required = required,
            repeated = false,
            default = Option.map Int.toString default, help = help}

  fun strOpt long short {required, default} help =
    addArg {long = long, short = short, argType = StrOpt, required = required,
            repeated = false, default = default, help = help}

  fun listOpt long short help =
    addArg {long = long, short = short, argType = StrOpt, required = false,
            repeated = true, default = NONE, help = help}

  fun sub subname subspec (Spec {name, about, args, subs}) =
    Spec {name = name, about = about, args = args, subs = subs @ [(subname, subspec)]}

  (* ---- Lookups over a spec -------------------------------------------- *)

  fun specArgs (Spec {args, ...}) = args
  fun specSubs (Spec {subs, ...}) = subs
  fun specName (Spec {name, ...}) = name

  fun findLong (Spec {args, ...}) long =
    List.find (fn a => #long a = long) args

  fun findShort (Spec {args, ...}) c =
    List.find (fn a => #short a = SOME c) args

  fun findSub sp name = List.find (fn (n, _) => n = name) (specSubs sp)

  (* ---- Parsing --------------------------------------------------------- *)

  (* The whole of `raw` as a decimal integer within the signed 32-bit range.
     `Int.fromString` RAISES Overflow past 2^31 on a 32-bit `int` (MLton) yet
     accepts far larger values on a 63-bit `int` (Poly/ML): an untrusted
     oversized value would crash one compiler and diverge on the other. Going
     through IntInf makes the parse total. IntInf.fromString also skips leading
     whitespace and stops at the first non-digit, so the shape (an optional
     sign, then only digits) is checked first. *)
  fun intOf raw =
    let
      val digits =
        if raw <> "" andalso Char.contains "+-~" (String.sub (raw, 0))
        then String.extract (raw, 1, NONE)
        else raw
    in
      if digits = "" orelse not (CharVector.all Char.isDigit digits) then NONE
      else
        case IntInf.fromString raw of
            SOME n =>
              if n >= ~2147483648 andalso n <= 2147483647
              then SOME (IntInf.toInt n)
              else NONE
          | NONE => NONE
    end

  (* Accumulator state during a single (sub)spec parse. `seen` collects
     (long, type, repeated, raw-occurrence) entries in encounter order; `pos`
     the positionals. `outer` carries what the enclosing specs of a subcommand
     recovered: their bindings and their `seen` entries. *)
  fun parseSpec sp (cmdPath : string list) outer (args0 : string list) : result parsed =
    let
      val (outerBindings, outerSeen) = outer

      (* Record an occurrence of option `a` with raw value `raw`. *)
      fun add seen a raw = seen @ [(#long a, #argType a, #repeated a, raw)]

      (* Consume one VALUE-bearing option whose value may be the next token. *)
      fun takeValue a inlineVal rest seen pos =
        case inlineVal of
            SOME v => loop rest (add seen a v) pos
          | NONE =>
              (case rest of
                   v :: rest' => loop rest' (add seen a v) pos
                 | [] => Err ("option --" ^ #long a ^ " requires a value"))

      (* Handle a single long token "--name", "--name=value". *)
      and longTok tok rest seen pos =
        let
          val body = String.extract (tok, 2, NONE)
          val (key, inlineVal) =
            case CharVector.findi (fn (_, c) => c = #"=") body of
                SOME (i, _) =>
                  (String.substring (body, 0, i),
                   SOME (String.extract (body, i + 1, NONE)))
              | NONE => (body, NONE)
        in
          case findLong sp key of
              NONE => Err ("unknown option --" ^ key)
            | SOME a =>
                (case #argType a of
                     Flag =>
                       (case inlineVal of
                            SOME _ => Err ("flag --" ^ key ^ " takes no value")
                          | NONE => loop rest (add seen a "true") pos)
                   | _ => takeValue a inlineVal rest seen pos)
        end

      (* Handle a short cluster "-abc", "-n5", "-n". The leading '-' is at 0. *)
      and shortTok tok rest seen pos =
        let
          (* Walk characters after '-'. A value-taking short option swallows
             the remainder of the token (if any) or the next token. *)
          fun walk i seen =
            if i >= String.size tok then loop rest seen pos
            else
              let val c = String.sub (tok, i) in
                case findShort sp c of
                    NONE => Err ("unknown option -" ^ String.str c)
                  | SOME a =>
                      (case #argType a of
                           Flag => walk (i + 1) (add seen a "true")
                         | _ =>
                             let
                               val rem = String.extract (tok, i + 1, NONE)
                             in
                               if rem <> ""
                               then loop rest (add seen a rem) pos
                               else
                                 (case rest of
                                      v :: rest' =>
                                        loop rest' (add seen a v) pos
                                    | [] =>
                                        Err ("option -" ^ String.str c
                                             ^ " requires a value"))
                             end)
              end
        in
          walk 1 seen
        end

      (* Main token loop. Returns once all tokens are consumed. *)
      and loop [] seen pos = finish false seen (List.rev pos)
        | loop (tok :: rest) seen pos =
            if tok = "--" then
              (* Everything after "--" is positional. *)
              finish false seen (List.rev pos @ rest)
            else if String.isPrefix "--" tok then
              longTok tok rest seen pos
            else if String.size tok >= 2 andalso String.sub (tok, 0) = #"-"
                    andalso tok <> "-" then
              shortTok tok rest seen pos
            else
              (* A bare token: maybe a subcommand (only as the FIRST
                 positional), otherwise an ordinary positional. *)
              (case (pos, findSub sp tok) of
                   ([], SOME (subname, subspec)) =>
                     (case finish true seen [] of
                          Err e => Err e
                        | Ok (Result {bindings, ...}) =>
                            parseSpec subspec (cmdPath @ [subname])
                              (bindings, seen @ outerNotIn seen) rest)
                 | _ => loop rest seen (tok :: pos))

      (* Entries of the enclosing specs that `seen` does not override. *)
      and outerNotIn seen =
        List.filter
          (fn (l, _, _, _) => not (List.exists (fn (l', _, _, _) => l' = l) seen))
          outerSeen

      (* Turn the raw occurrences + positionals into a result, applying
         defaults, requiredness, and int typing. `dispatched` is true for the
         options before a subcommand, where `required` is waived. *)
      and finish dispatched seen pos =
        let
          (* The occurrences of one declared arg. One that this spec was not
             given but an enclosing spec was, under the same name and kind,
             uses those. *)
          fun occOf (a : arg) =
            List.mapPartial
              (fn (l, ty, rep, raw) =>
                 if l = #long a andalso ty = #argType a andalso rep = #repeated a
                 then SOME raw else NONE)
              (seen @ outerNotIn seen)

          fun missing (a : arg) =
            if #required a andalso not dispatched
            then Err ("missing required option --" ^ #long a)
            else Ok NONE

          (* The raw values that apply to a value-bearing option: what was
             given, else the default, else nothing. *)
          fun rawsOf (a : arg) =
            case (occOf a, #default a) of
                ([], SOME d) => [d]
              | (occ, _) => occ

          fun build (a : arg) =
            case #argType a of
                Flag => Ok (SOME (#long a, VBool (not (null (occOf a))), []))
              | StrOpt =>
                  (case rawsOf a of
                       [] => missing a
                     | raws =>
                         Ok (SOME (#long a,
                                   if #repeated a then VList raws
                                   else VString (List.last raws), [])))
              | IntOpt =>
                  (* Every occurrence is checked, also those that a later one
                     overrides. *)
                  let
                    fun ints [] acc =
                          Ok (SOME (#long a, VInt (List.hd acc),
                                    if #repeated a then List.rev acc else []))
                      | ints (raw :: rest) acc =
                          (case intOf raw of
                               SOME n => ints rest (n :: acc)
                             | NONE =>
                                 Err ("option --" ^ #long a
                                      ^ " expects an integer, got \""
                                      ^ raw ^ "\""))
                  in
                    case rawsOf a of
                        [] => missing a
                      | raws => ints raws []
                  end

          fun gather [] acc = Ok (List.rev acc)
            | gather (a :: rest) acc =
                (case build a of
                     Err e => Err e
                   | Ok NONE => gather rest acc
                   | Ok (SOME b) => gather rest (b :: acc))
        in
          case gather (specArgs sp) [] of
              Err e => Err e
            | Ok bindings =>
                Ok (Result {cmd = cmdPath, positionals = pos,
                            bindings =
                              bindings
                              @ List.filter
                                  (fn (l, _, _) => not (isSome (findLong sp l)))
                                  outerBindings})
        end
    in
      loop args0 [] []
    end

  fun parse sp args = parseSpec sp [] ([], []) args

  fun parseArgv sp = parse sp (CommandLine.arguments ())

  (* ---- Reading values back -------------------------------------------- *)

  fun command (Result {cmd, ...}) = cmd
  fun positionals (Result {positionals = p, ...}) = p

  fun get (Result {bindings, ...}) long =
    Option.map (fn (_, v, _) => v)
      (List.find (fn (l, _, _) => l = long) bindings)

  fun getBool r long =
    case get r long of SOME (VBool b) => b | _ => false

  fun getInt r long =
    case get r long of
        SOME (VInt n) => SOME n
      | SOME _ => raise Fail ("option --" ^ long ^ " is not an int")
      | NONE => NONE

  fun getString r long =
    case get r long of
        SOME (VString s) => SOME s
      | SOME _ => raise Fail ("option --" ^ long ^ " is not a string")
      | NONE => NONE

  fun getList r long =
    case get r long of SOME (VList xs) => xs | _ => []

  fun getIntList (Result {bindings, ...}) long =
    case List.find (fn (l, _, _) => l = long) bindings of
        SOME (_, _, ns) => ns
      | NONE => []

  (* ---- Help / usage --------------------------------------------------- *)

  (* Render one option line: "  -n, --num <int>   help". Boolean flags omit
     the value placeholder. *)
  fun argLine (a : arg) =
    let
      val shortPart =
        case #short a of SOME c => "-" ^ String.str c ^ ", " | NONE => "    "
      val placeholder =
        case #argType a of
            Flag => ""
          | IntOpt => " <int>"
          | StrOpt => if #repeated a then " <str>..." else " <str>"
      val flags = shortPart ^ "--" ^ #long a ^ placeholder
    in
      "  " ^ flags ^ "  " ^ #help a
    end

  fun usage sp =
    let
      val name = specName sp
      val Spec {about, ...} = sp
      val header = name ^ " - " ^ about ^ "\n"
      val usageLine = "usage: " ^ name ^ " [options]"
        ^ (case specSubs sp of [] => "" | _ => " <command>") ^ "\n"
      val optLines =
        case specArgs sp of
            [] => ""
          | args =>
              "\noptions:\n"
              ^ String.concatWith "\n" (List.map argLine args) ^ "\n"
      val subLines =
        case specSubs sp of
            [] => ""
          | subs =>
              "\ncommands:\n"
              ^ String.concatWith "\n"
                  (List.map
                     (fn (n, Spec {about = a, ...}) => "  " ^ n ^ "  " ^ a)
                     subs)
              ^ "\n"
    in
      header ^ usageLine ^ optLines ^ subLines
    end
end
