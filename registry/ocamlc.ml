open Zf

(* checked with ocamlc 5.4.0: the options may appear anywhere after [ocamlc],
   before, between or after the files; the order of the files is significant
   (link order), as is the order of the [-I] directories (the first one wins) *)
let ocamlcFeatures = StringMap.empty
  |> Feature.addFeature "compile" {
    options = (let open Feature.CommandOption in StringMap.empty
      |> StringMap.add "include_dir" (Any {
          encoding = Repeatable (ValueNextToken (TokenEncoding.FixedString ["-I"], TokenEncoding.FormattedString (Some TokenEncoding.FilePath)));
          description = "Add the directory to the list of directories searched for compiled interfaces and libraries";
          location = "options";
        })
      |> StringMap.add "output" (Any {
          encoding = Once (ValueNextToken (TokenEncoding.FixedString ["-o"], TokenEncoding.FormattedString (Some TokenEncoding.FilePath)));
          description = "Name of the output file";
          location = "options";
        })
      |> StringMap.add "compile_only" (Any {
          encoding = Once (SingleToken (TokenEncoding.FixedString ["-c"]));
          description = "Compile only, do not link";
          location = "options";
        })
      |> StringMap.add "debug" (Any {
          encoding = Once (SingleToken (TokenEncoding.FixedString ["-g"]));
          description = "Save debugging information";
          location = "options";
        })
    );
    anchors = StringMap.empty
      |> StringMap.add "options" [Feature.OptionAnchor.AfterLastDirective];
    args = StringMap.empty
      |> StringMap.add "files" (Feature.Argument.Any { encoding = Feature.Argument.Over (1, TokenEncoding.FormattedString (Some TokenEncoding.FilePath)); description = "Source files, object files and libraries, in link order" });
    description = "Compile and link OCaml files";
    path = FeaturePath.Token.[Directive "ocamlc"; Anchor "options"; ArgumentLocation "files"];
  }

let ocamlc : Zf.Command.command = {
  info = {
    commandName = "ocamlc";
    version = "5.4.0";
    description = "The OCaml bytecode compiler";
  };
  features = ocamlcFeatures;
}
