(* test.sml — tests for sml-connect4.
   Reference vectors (all hand-verified):
   - 7 legal columns on empty board
   - drop returns NONE on full column
   - vertical win (4 discs stacked)
   - horizontal win
   - diagonal win
   - draw (board full, no winner)
   - bestMove detects immediate win in 1
*)

structure Tests =
struct
  open Harness

  fun runAll () =
    let
      val () = section "empty board"
      val s0 = Connect4.empty
      val () = checkInt "7 legal cols" (7, List.length (Connect4.legalCols s0))
      val () = check "not terminal" (not (Connect4.terminal s0))
      val () = check "no winner" (Connect4.winner s0 = NONE)
      val () = check "not draw" (not (Connect4.isDraw s0))
      val () = checkInt "toMove = Red" (Connect4.Red, Connect4.toMove s0)
      val () = checkInt "ROWS=6" (6, Connect4.ROWS)
      val () = checkInt "COLS=7" (7, Connect4.COLS)

      val () = section "drop"
      val s1 = valOf (Connect4.drop s0 0)   (* Red drops col 0 *)
      val () = checkInt "height col 0 = 1" (1, Connect4.height s1 0)
      val () = checkInt "height col 1 = 0" (0, Connect4.height s1 1)
      val () = checkInt "get row0 col0 = Red" (Connect4.Red, Connect4.get s1 0 0)
      val () = checkInt "toMove = Yellow" (Connect4.Yellow, Connect4.toMove s1)
      val () = checkInt "6 legal cols still" (7, List.length (Connect4.legalCols s1))

      val () = section "full column"
      fun fillCol s c =
        case Connect4.drop s c of
          NONE => s
        | SOME s' => fillCol s' c
      val sfull = fillCol s0 0
      val () = checkInt "full height = ROWS" (Connect4.ROWS, Connect4.height sfull 0)
      val () = check "drop on full = NONE" (not (isSome (Connect4.drop sfull 0)))
      val () = checkInt "6 legal cols" (6, List.length (Connect4.legalCols sfull))

      val () = section "vertical win (4 in col)"
      (* Red plays col 0 four times, Yellow plays col 1 each time *)
      fun play (s, mvs) = List.foldl (fn (c, s') => valOf (Connect4.drop s' c)) s mvs
      val sv = play (s0, [0,1, 0,1, 0,1, 0])  (* Red wins col 0 *)
      val () = check "vertical win Red" (Connect4.winner sv = SOME Connect4.Red)
      val () = check "terminal after win" (Connect4.terminal sv)
      val () = check "no legal cols after win" (Connect4.legalCols sv = [])

      val () = section "horizontal win"
      (* Red plays cols 0,1,2,3; Yellow plays col 5 each time *)
      val sh = play (s0, [0,5, 1,5, 2,5, 3])
      val () = check "horizontal win Red" (Connect4.winner sh = SOME Connect4.Red)

      val () = section "diagonal win (/ direction)"
      (* Build: Red at (0,0)(1,1)(2,2)(3,3) — ascending diagonal *)
      (* R Y moves:
         col0: R  col0:Y  col1:R  col1:Y col1:R
         col2: R  col2:Y col2:Y col2:R  ... *)
      (* Simpler: staircase *)
      (* step-by-step to get Red on the main diagonal: *)
      (* After R:c0, Y:c1, R:c1, Y:c2, R:c2, Y:c2, R:c3, Y:c3, Y:c3, R:c3 *)
      (* heights: c0=1,c1=2,c2=3,c3=4? No... *)
      (* Use the known sequence: *)
      val sd = play (s0, [0, 1, 1, 2, 2, 3, 2, 3, 3, 5, 3])
      (* Let's verify: track heights
         c0:R1  c1:Y1  c1:R2  c2:Y1  c2:R2  c3:Y1  c2:R3  c3:Y2  c3:R3? wait
         Move 1: R c0  heights:[1,0,0,0,...] R at (0,0)
         Move 2: Y c1  heights:[1,1,0,0,...] Y at (0,1)
         Move 3: R c1  heights:[1,2,0,0,...] R at (1,1)
         Move 4: Y c2  heights:[1,2,1,0,...] Y at (0,2)
         Move 5: R c2  heights:[1,2,2,0,...] R at (1,2)
         Move 6: Y c3  heights:[1,2,2,1,...] Y at (0,3)
         Move 7: R c2  heights:[1,2,3,1,...] R at (2,2)
         Move 8: Y c3  heights:[1,2,3,2,...] Y at (1,3)
         Move 9: R c3  heights:[1,2,3,3,...] R at (2,3)
         Move 10: Y c5  heights:[1,2,3,3,0,1,...] Y at (0,5)
         Move 11: R c3  heights:[1,2,3,4,...] R at (3,3)
         Red pieces: (0,0)(1,1)(2,2)(3,3) => ascending diagonal WIN *)
      val () = check "diagonal win Red" (Connect4.winner sd = SOME Connect4.Red)

      val () = section "bestMove detects win-in-1"
      (* Red has 3 in a row horizontally; playing col 3 wins *)
      val sw1 = play (s0, [0,5, 1,5, 2,5])  (* Red: c0,c1,c2 row 0; Yellow: c5 *)
      val bm = Connect4.bestMove 4 sw1
      val () = check "bestMove = col 3 (win)" (bm = SOME 3)

      val () = section "bestMove takes the quickest win and delays a loss"
      fun atDepth s col d =
        check ("depth " ^ Int.toString d ^ " -> col " ^ Int.toString col)
              (Connect4.bestMove d s = SOME col)
      (* Yellow threatens row 4 of col 4: Red must block there even once the
         search sees that the position is lost anyway *)
      val sBlock = play (s0, [4,1,2,2,6,5,5,4,3,4,2,4])
      val () = List.app (atDepth sBlock 4) [2, 3, 4, 5]
      (* Yellow wins at once in col 2; a slower win in col 1 must not be chosen *)
      val sQuick = play (s0, [3,2,3,0,0,2,4,3,0,2,1,6,4])
      val () = List.app (atDepth sQuick 2) [1, 2, 3, 4, 5]
      val () = check "col 2 does win at once"
                 (Connect4.winner (play (sQuick, [2])) = SOME Connect4.Yellow)

      val () = section "drop after the game is over"
      val () = check "no drop after a win, any column"
                 (List.all (fn c => not (isSome (Connect4.drop sv c)))
                           (List.tabulate (Connect4.COLS, fn c => c)))
      val () = check "drop still NONE for a bad column"
                 (not (isSome (Connect4.drop s0 7)) andalso not (isSome (Connect4.drop s0 ~1)))

      val () = section "get / height bounds"
      fun subscript f = (ignore (f () : int); false) handle Subscript => true
      val () = check "get col 7" (subscript (fn () => Connect4.get s0 0 7))
      val () = check "get col -1" (subscript (fn () => Connect4.get s0 0 ~1))
      val () = check "get row 6" (subscript (fn () => Connect4.get s0 6 0))
      val () = check "get row 99" (subscript (fn () => Connect4.get s0 99 0))
      val () = check "get row -1" (subscript (fn () => Connect4.get s0 ~1 0))
      val () = check "height col 7" (subscript (fn () => Connect4.height s0 7))
      val () = check "height col -1" (subscript (fn () => Connect4.height s0 ~1))
      val () = checkInt "get top corner is on the board" (0, Connect4.get s0 5 6)

      val () = section "toString"
      val () = check "toString non-empty" (String.size (Connect4.toString s0) > 0)
      val () = check "toString has rows" (String.isSubstring "." (Connect4.toString s0))
    in
      Harness.run ()
    end

  val run = runAll
end
