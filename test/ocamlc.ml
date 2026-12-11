open Alcotest
open Zf.StringMap
open Repr.Typeformat

let ocamlc = Registry.Ocamlc.ocamlc

let files l = empty |> add "files" (Value (TList (TString None), l))

let ocamlc_test = [
  test_case "[ocamlc] entry evaluation succeeds with configuration : include dir, library and output" `Quick
    (Utils.test_evaluated_feature_id_with_configuration
      "compile"
      "ocamlc -I +unix unix.cma main.ml -o prog"
      ocamlc
      { Repr.Configuration.options = empty
          |> add "include_dir" (Value (TList (TString None), ["+unix"]))
          |> add "output" (Value (TOption (TString None), Some "prog"));
        args = files ["unix.cma"; "main.ml"] }
    );
  test_case "[ocamlc] entry evaluation : the order of the files is kept" `Quick
    (Utils.test_evaluated_feature_id_with_configuration
      "compile"
      "ocamlc b.ml a.ml"
      ocamlc
      { Repr.Configuration.options = empty; args = files ["b.ml"; "a.ml"] }
    );
  test_case "[ocamlc] entry evaluation : the order of the include dirs is kept" `Quick
    (Utils.test_evaluated_feature_id_with_configuration
      "compile"
      "ocamlc -I lib2 -I lib1 main.ml"
      ocamlc
      { Repr.Configuration.options = empty |> add "include_dir" (Value (TList (TString None), ["lib2"; "lib1"]));
        args = files ["main.ml"] }
    );
  test_case "[ocamlc] entry evaluation : options between and after the files" `Quick
    (Utils.test_evaluated_feature_id_with_configuration
      "compile"
      "ocamlc a.ml -o p b.ml -g"
      ocamlc
      { Repr.Configuration.options = empty
          |> add "output" (Value (TOption (TString None), Some "p"))
          |> add "debug" (Value (TOption TUnit, Some ()));
        args = files ["a.ml"; "b.ml"] }
    );
  test_case "[ocamlc] entry evaluation : compile only, wherever -c is" `Quick
    (Utils.test_evaluated_feature_id_with_configuration
      "compile"
      "ocamlc main.ml -c -I lib1"
      ocamlc
      { Repr.Configuration.options = empty
          |> add "compile_only" (Value (TOption TUnit, Some ()))
          |> add "include_dir" (Value (TList (TString None), ["lib1"]));
        args = files ["main.ml"] }
    );
  test_case "[ocamlc] entry evaluation fails : no file" `Quick
    (Utils.test_evaluated_feature_id_fails "ocamlc -c -g" ocamlc);
  test_case "[ocamlc] generated entry : include dir, library and output" `Quick (Utils.test_generated_entry
    "ocamlc -I +unix -o prog unix.cma main.ml"
    ocamlc
    "compile"
    { Repr.Configuration.options = empty
        |> add "include_dir" (Value (TList (TString None), ["+unix"]))
        |> add "output" (Value (TOption (TString None), Some "prog"));
      args = files ["unix.cma"; "main.ml"] }
  );
  test_case "[ocamlc] generated entry : compile only" `Quick (Utils.test_generated_entry
    "ocamlc -c -I lib2 -I lib1 main.ml"
    ocamlc
    "compile"
    { Repr.Configuration.options = empty
        |> add "compile_only" (Value (TOption TUnit, Some ()))
        |> add "include_dir" (Value (TList (TString None), ["lib2"; "lib1"]));
      args = files ["main.ml"] }
  );
]
