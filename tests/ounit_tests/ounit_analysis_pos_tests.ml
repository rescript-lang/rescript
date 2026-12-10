let ( >:: ), ( >::: ) = OUnit.(( >:: ), ( >::: ))

let print_pos (line, character) = Printf.sprintf "(%d, %d)" line character

let print_starts starts =
  String.concat "; " (Array.to_list (Array.map string_of_int starts))

let suites =
  __FILE__
  >::: [
         ( "lines end where the scanner ends them" >:: fun _ ->
           OUnit.assert_equal ~printer:print_starts [|0; 2; 5; 7; 9|]
             (Analysis.Pos.line_starts "a\nb\r\nc\rd\r");
           OUnit.assert_equal ~printer:print_starts [|3; 5|]
             (Analysis.Pos.line_starts "\xEF\xBB\xBFa\nb") );
         ( "editor columns count UTF-16 units on every line" >:: fun _ ->
           (* [é] is 2 bytes and 1 UTF-16 unit, [🌏] 4 bytes and 2 units. *)
           List.iter
             (fun (text, byte_pos, editor_pos) ->
               OUnit.assert_equal ~printer:print_pos editor_pos
                 (Analysis.Pos.to_editor ~text byte_pos);
               OUnit.assert_equal ~printer:print_pos byte_pos
                 (Analysis.Pos.of_editor ~text editor_pos))
             [
               ("x\n\xC3\xA9 a", (1, 3), (1, 2));
               ("x\r\n\xC3\xA9 a", (1, 3), (1, 2));
               ("x\r\xC3\xA9 a", (1, 3), (1, 2));
               ("\xEF\xBB\xBF\xF0\x9F\x8C\x8F a", (0, 5), (0, 3));
             ] );
         ( "a stale position is found by its line number" >:: fun _ ->
           (* Built from "/* é */\n/* é */ x", then the first line grew by
              12 bytes. [x] is at byte 9 of line 2, UTF-16 column 8. *)
           Utf16_column.set_source ~file:"stale.res"
             "/* \xC3\xA9\xC3\xA9\xC3\xA9\xC3\xA9\xC3\xA9\xC3\xA9\xC3\xA9 */\n\
              /* \xC3\xA9 */ x";
           let pos : Lexing.position =
             {pos_fname = "stale.res"; pos_lnum = 2; pos_bol = 9; pos_cnum = 18}
           in
           OUnit.assert_equal ~printer:string_of_int 8
             (Utf16_column.of_position pos) );
       ]
