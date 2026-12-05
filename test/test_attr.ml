open Ppxlib
module Ap = Ppx_subliner.Attribute_parser

let loc = Location.none

module Term = struct
  module M = Ap.Term

  let test =
    Utils.test_equal Utils.pp (fun e ->
        e.pexp_attributes |> M.parse |> M.map (fun _ -> ()))

  let test_raises = Utils.test_raises (fun e -> M.parse e.pexp_attributes)

  let test_set =
    [
      test "empty" (M.make ()) [%expr t [@irrelevant]];
      test "term" (M.make ~term:() ()) [%expr t [@term]];
      test "deprecated" (M.make ~deprecated:() ()) [%expr t [@deprecated]];
      test "deprecated_" (M.make ~deprecated:() ()) [%expr t [@deprecated_]];
      test "absent" (M.make ~absent:() ()) [%expr t [@absent]];
      test "docs" (M.make ~docs:() ()) [%expr t [@docs]];
      test "docv" (M.make ~docv:() ()) [%expr t [@docv]];
      test "doc" (M.make ~doc:() ()) [%expr t [@doc]];
      test "env" (M.make ~env:() ()) [%expr t [@env]];
      test "env.deprecated"
        (M.make ~env_deprecated:() ())
        [%expr t [@env.deprecated]];
      test "env.docs" (M.make ~env_docs:() ()) [%expr t [@env.docs]];
      test "env.doc" (M.make ~env_doc:() ()) [%expr t [@env.doc]];
      test "names" (M.make ~names:() ()) [%expr t [@names]];
      test "opt_all" (M.make ~opt_all:() ()) [%expr t [@opt_all]];
      test "pos" (M.make ~pos:() ()) [%expr t [@pos]];
      test "pos_all" (M.make ~pos_all:() ()) [%expr t [@pos_all]];
      test "pos_left" (M.make ~pos_left:() ()) [%expr t [@pos_left]];
      test "pos_right" (M.make ~pos_right:() ()) [%expr t [@pos_right]];
      test "rev" (M.make ~rev:() ()) [%expr t [@rev]];
      test "non_empty" (M.make ~non_empty:() ()) [%expr t [@non_empty]];
      test "last" (M.make ~last:() ()) [%expr t [@last]];
      test "last.sep" (M.make ~last_sep:() ()) [%expr t [@last.sep]];
      test "default" (M.make ~default:() ()) [%expr t [@default]];
    ]
end

module Common = struct
  module M = Term.M

  let test = Term.test
  let test_raises = Term.test_raises
  let testf = Utils.testf (fun e -> e.pexp_attributes |> M.parse |> M.map snd)

  let test_set =
    [
      test "derived" (M.make ~doc:() ()) [%expr t [@ocaml.doc]];
      test "prefixed" (M.make ~doc:() ()) [%expr t [@subliner.doc]];
      (* level priority *)
      testf "priority_0"
        (fun { doc; _ } -> doc |> Option.get |> List.length |> ( = ) 1)
        [%expr t [@ocaml.doc] [@doc ""]];
      testf "priority_1"
        (fun { doc; _ } -> doc |> Option.get |> List.length |> ( = ) 1)
        [%expr t [@doc] [@subliner.doc ""]];
      testf "priority_2"
        (fun { doc; _ } -> doc |> Option.get |> List.length |> ( = ) 1)
        [%expr t [@ocaml.doc] [@subliner.doc ""]];
      testf "priority_3"
        (fun { doc; _ } -> doc |> Option.get |> List.length |> ( = ) 1)
        [%expr t [@doc] [@doc ""]];
      testf "priority_4"
        (fun { doc; _ } -> doc |> Option.get |> List.length |> ( = ) 1)
        [%expr t [@subliner.doc ""] [@doc]];
      (* expected failure *)
      test_raises "invalid_payload"
        ~exn:"payload of `attribute` must be an expression"
        [%expr t [@doc: int]];
      test_raises "invalid_attr" ~exn:"unexpected attribute name: irrelevant"
        [%expr t [@subliner.irrelevant]];
    ]
end

module String_conv = struct
  module M = Ap.String_conv

  let test =
    Utils.test_equal Utils.pp (fun e ->
        e.pexp_attributes |> M.parse |> M.map (fun _ -> ()))

  let test_set =
    [
      test "empty" (M.make ()) [%expr t [@irrelevant] [@ocaml.doc]];
      test "file" (M.make ~file:() ()) [%expr t [@file]];
      test "dir" (M.make ~dir:() ()) [%expr t [@dir]];
      test "non_dir_file"
        (M.make ~non_dir_file:() ())
        [%expr t [@non_dir_file]];
    ]
end

module Cmd_info = struct
  module M = Ap.Cmd_info

  let test =
    Utils.test_equal Utils.pp (fun e ->
        e.pexp_attributes |> M.parse |> M.map (fun _ -> ()))

  let test_set =
    [
      test "empty" (M.make ()) [%expr t [@irrelevant]];
      test "deprecated" (M.make ~deprecated:() ()) [%expr t [@deprecated]];
      test "deprecated_" (M.make ~deprecated:() ()) [%expr t [@deprecated_]];
      test "man_xrefs" (M.make ~man_xrefs:() ()) [%expr t [@man_xrefs]];
      test "man" (M.make ~man:() ()) [%expr t [@man]];
      test "envs" (M.make ~envs:() ()) [%expr t [@envs]];
      test "exits" (M.make ~exits:() ()) [%expr t [@exits]];
      test "sdocs" (M.make ~sdocs:() ()) [%expr t [@sdocs]];
      test "docs" (M.make ~docs:() ()) [%expr t [@docs]];
      test "doc" (M.make ~doc:() ()) [%expr t [@doc]];
      test "version" (M.make ~version:() ()) [%expr t [@version]];
      test "name" (M.make ~name:() ()) [%expr t [@name]];
    ]
end

module Single = struct
  let test f name =
    Utils.test_equal Utils.pp
      (fun e -> e.pexp_attributes |> f |> Option.map (fun _ -> ()))
      name

  let test_set =
    [
      test Ap.Conv.parse "conv.empty" None [%expr t [@ocaml.doc]];
      test Ap.Conv.parse "conv" (Some ()) [%expr t [@conv]];
      test Ap.Sep_conv.parse "sep.empty" None [%expr t [@ocaml.doc]];
      test Ap.Sep_conv.parse "sep" (Some ()) [%expr t [@sep]];
      test Ap.Enum.parse "enum.empty" None [%expr t [@ocaml.doc]];
      test Ap.Enum.parse "enum" (Some ()) [%expr t [@names]];
      test Ap.Default_term.parse "default.empty" None [%expr t [@ocaml.doc]];
      test Ap.Default_term.parse "default" (Some ()) [%expr t [@default]];
    ]
end
