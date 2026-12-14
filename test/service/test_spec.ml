let macos_spec =
  let open Ocaml_ci in
  let variant =
    Variant.v ~arch:`Aarch64 ~distro:"macos-homebrew"
      ~ocaml_version:Ocaml_version.Releases.v4_14_0 ~opam_version:`V2_1
    |> Result.get_ok
  in
  Opam_build.spec ~base:"macos-homebrew-ocaml-4.14" ~opam_version:`V2_1
    ~opam_files:[ "bondi.opam" ]
    ~selection:
      Selection.
        {
          variant;
          packages =
            [
              "bondi.dev";
              "base-bigarray.base";
              "base-threads.base";
              "base-unix.base";
              "dune.3.6.0";
              "menhir.20220210";
              "menhirLib.20220210";
              "menhirSdk.20220210";
              "ocaml.4.14.0";
              "ocaml-base-compiler.4.14.0";
              "ocaml-config.2";
              "ocaml-options-vanilla.1";
            ];
          only_packages = [];
          commit = "f207d3f018d642d1fcddb2c118e7fa8e65f4e366";
          lower_bound = false;
        }

let linux_spec =
  let open Ocaml_ci in
  let variant =
    Variant.v ~arch:`X86_64 ~distro:"debian-11"
      ~ocaml_version:Ocaml_version.Releases.v4_14_0 ~opam_version:`V2_1
    |> Result.get_ok
  in
  Opam_build.spec
    ~base:
      "ocaml/opam@sha256:03668731d460043acc763d35e1d5dfc6e6fe68a02f987849ac74f855e3e42c10"
    ~opam_version:`V2_1 ~opam_files:[ "bondi.opam" ]
    ~selection:
      Selection.
        {
          variant;
          packages =
            [
              "bondi.dev";
              "base-bigarray.base";
              "base-threads.base";
              "base-unix.base";
              "dune.3.6.0";
              "menhir.20220210";
              "menhirLib.20220210";
              "menhirSdk.20220210";
              "ocaml.4.14.0";
              "ocaml-base-compiler.4.14.0";
              "ocaml-config.2";
              "ocaml-options-vanilla.1";
            ];
          only_packages = [];
          commit = "f207d3f018d642d1fcddb2c118e7fa8e65f4e366";
          lower_bound = false;
        }

let windows_spec =
  let open Ocaml_ci in
  let variant =
    Variant.v ~arch:`X86_64 ~distro:"windows-server-mingw-ltsc2025"
      ~ocaml_version:Ocaml_version.Releases.v4_14_0 ~opam_version:`V2_3
    |> Result.get_ok
  in
  Opam_build.spec ~base:"windows-server-mingw-ltsc2025-ocaml-4.14"
    ~opam_version:`V2_3 ~opam_files:[ "bondi.opam" ]
    ~selection:
      Selection.
        {
          variant;
          packages =
            [
              "bondi.dev";
              "arch-x86_64.1";
              "base-bigarray.base";
              "base-threads.base";
              "base-unix.base";
              "conf-mingw-w64-gcc-x86_64.1";
              "dune.3.17.0";
              "flexdll.0.43";
              "host-arch-x86_64.1";
              "host-system-mingw.1";
              "menhir.20240715";
              "menhirCST.20240715";
              "menhirLib.20240715";
              "menhirSdk.20240715";
              "mingw-w64-shims.0.2.0";
              "ocaml.4.14.2";
              "ocaml-base-compiler.4.14.2";
              "ocaml-config.3";
              "ocaml-env-mingw64.1";
              "ocaml-options-vanilla.1";
              "system-mingw.1";
            ];
          only_packages = [];
          commit = "f207d3f018d642d1fcddb2c118e7fa8e65f4e366";
          lower_bound = false;
        }

let () =
  List.iter
    (fun (name, spec) ->
      Fmt.pr "# Expected obuilder spec for the %s build of bondi.@.%a@.@." name
        Obuilder_spec.pp spec)
    [ ("macos", macos_spec); ("linux", linux_spec); ("windows", windows_spec) ]
