(* pkg.sml (cli) -- the thin, impure `sml-pkg` command-line front end.

   Built on the vendored `sml-cli` argument parser. Subcommands:

     sml-pkg resolve            read ./sml.pkg, resolve against vendored
                                lib/..., write ./sml.lock and print it.
     sml-pkg lock               alias for resolve.
     sml-pkg sync   [--dry-run] ensure every resolved dependency is present
                                under lib/github.com/...; `git clone` the
                                missing ones (the impure edge), including
                                the requires of what was just fetched.
                                --dry-run only reports what would be fetched
                                (as far as the manifests on disk tell).
     sml-pkg vendor             alias for sync.
     sml-pkg mlb    [--out F]   generate the dependency .mlb and print it
                                (or write it to F).
     sml-pkg build [PROG.mlb] [--out F]
                                generate the dependency .mlb (default
                                bin/sml-pkg.mlb) and compile the program's
                                own PROG.mlb with `mlton` to bin/<repo>.
                                Without PROG.mlb, compile the dependency
                                .mlb itself to bin/sml-pkg.

   Only `sync`/`build` touch the network/processes; `resolve`/`lock`/`mlb`
   are pure transforms over on-disk data. All dependency math is delegated
   to the pure `structure Pkg`. *)

structure Main =
struct
  fun err s =
    ( TextIO.output (TextIO.stdErr, "sml-pkg: " ^ s ^ "\n")
    ; OS.Process.exit OS.Process.failure )

  fun ok () = OS.Process.exit OS.Process.success

  val root = "."

  fun resolveOrDie () =
    let
      val m = Driver.loadManifest root
      val reg = Driver.scanRegistry root
    in
      case Pkg.resolve (m, reg) of
        Pkg.Ok r => r
      | Pkg.Err e => err (Pkg.resolveErrorToString e)
    end

  (* ---- subcommands ---------------------------------------------------- *)

  fun cmdResolve () =
    let
      val r = resolveOrDie ()
      val lock = Pkg.lockfile r
    in
      Driver.writeFile (OS.Path.concat (root, "sml.lock")) lock;
      print lock;
      ok ()
    end

  fun cmdMlb out =
    let
      val r = resolveOrDie ()
      val text = Pkg.mlb Pkg.defaultMlbConfig r
    in
      case out of
        NONE => (print text; ok ())
      | SOME f => (Driver.writeFile f text;
                   print ("wrote " ^ f ^ "\n"); ok ())
    end

  fun cmdSync dryRun =
    let
      val m = Driver.loadManifest root

      (* Resolution stops at the first package the registry does not know.
         Handle that one and resolve again, until nothing is missing: a
         fetched package brings its own requires. In a dry run the packages
         reported so far count as leaves, since their manifests are not
         here. *)
      fun go handled =
        let
          val onDisk = Driver.scanRegistry root
          fun reg path =
            case onDisk path of
              SOME m' => SOME m'
            | NONE =>
                if dryRun andalso List.exists (fn p => p = path) handled
                then SOME { name = path, requires = [] }
                else NONE
        in
          case Pkg.resolve (m, reg) of
            Pkg.Ok _ => handled
          | Pkg.Err (Pkg.Missing { path, ... }) =>
              let
                val dest = Driver.vendorDir path
              in
                if dryRun then
                  print ("would fetch " ^ path ^ " -> " ^ dest ^ "\n")
                else
                  ( print ("fetching " ^ path ^ " -> " ^ dest ^ "\n")
                  ; Driver.fetchPackage path );
                go (path :: handled)
              end
          | Pkg.Err e => err (Pkg.resolveErrorToString e)
        end
      val handled = go []
    in
      if null handled then print "all dependencies present.\n"
      else if dryRun then ()
      else print "sync complete.\n";
      ok ()
    end

  fun cmdBuild (_ :: _ :: _, _) = err "build takes a single .mlb"
    | cmdBuild (progs, out) =
    let
      val r = resolveOrDie ()
      val mlbText = Pkg.mlb Pkg.defaultMlbConfig r
      val mlbFile =
        case out of SOME f => f | NONE => "bin/sml-pkg.mlb"
      val (source, binary) =
        case progs of
          prog :: _ => (prog, "bin/" ^ Pkg.repoName (#root r))
        | [] => (mlbFile, "bin/sml-pkg")
    in
      Driver.mkdirs "bin";
      Driver.writeFile mlbFile mlbText;
      print ("generated " ^ mlbFile ^ "\n");
      if Driver.runMlton source binary then
        (print ("build complete: " ^ binary ^ "\n"); ok ())
      else
        err "mlton build failed"
    end

  (* ---- spec ----------------------------------------------------------- *)

  val spec =
    let
      open Cli
      val resolveSpec = spec "resolve" "resolve deps and write sml.lock"
      val lockSpec    = spec "lock"    "alias for resolve"
      val syncSpec    =
        flag "dry-run" NONE "only report what would be fetched"
             (spec "sync" "fetch any missing vendored dependencies")
      val vendorSpec  =
        flag "dry-run" NONE "only report what would be fetched"
             (spec "vendor" "alias for sync")
      val mlbSpec     =
        strOpt "out" (SOME #"o") {required = false, default = NONE}
               "write the .mlb here instead of stdout"
               (spec "mlb" "generate and print the dependency .mlb")
      val buildSpec   =
        strOpt "out" (SOME #"o") {required = false, default = NONE}
               "write the .mlb here (default bin/sml-pkg.mlb)"
               (spec "build" "generate the .mlb and compile it, or PROG.mlb, with mlton")
      val top = spec "sml-pkg" "pure SML package resolver + thin build driver"
    in
      sub "resolve" resolveSpec
        (sub "lock" lockSpec
          (sub "sync" syncSpec
            (sub "vendor" vendorSpec
              (sub "mlb" mlbSpec
                (sub "build" buildSpec top)))))
    end

  fun dispatch r =
    case Cli.command r of
      ["resolve"] => cmdResolve ()
    | ["lock"]    => cmdResolve ()
    | ["sync"]    => cmdSync (Cli.getBool r "dry-run")
    | ["vendor"]  => cmdSync (Cli.getBool r "dry-run")
    | ["mlb"]     => cmdMlb (Cli.getString r "out")
    | ["build"]   => cmdBuild (Cli.positionals r, Cli.getString r "out")
    | _ => (print (Cli.usage spec); ok ())

  val () =
    (case Cli.parseArgv spec of
       Cli.Ok r => dispatch r
     | Cli.Err e => err e)
    handle Driver.DriverError m => err m
         | e => err (exnMessage e)
end
