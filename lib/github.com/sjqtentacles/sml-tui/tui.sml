(* tui.sml - implementation of the pure terminal UI toolkit.
 *
 * The buffer is a flat char/style array indexed row-major. All public drawing
 * functions copy-on-write so values are persistent. The only impure function is
 * App.run, which is isolated at the bottom of the file. *)
structure Tui :> TUI =
struct
  (* ---------------- colors / styles ---------------- *)
  datatype color =
      Default
    | Black | Red | Green | Yellow | Blue | Magenta | Cyan | White
    | Bright of color
    | Color256 of int

  type style = { fg : color, bg : color, bold : bool, underline : bool, reverse : bool }

  val defaultStyle : style =
    { fg = Default, bg = Default, bold = false, underline = false, reverse = false }

  fun fg c = { fg = c, bg = Default, bold = false, underline = false, reverse = false }
  fun withBg c (s:style) =
    { fg = #fg s, bg = c, bold = #bold s, underline = #underline s, reverse = #reverse s }
  fun bold (s:style) =
    { fg = #fg s, bg = #bg s, bold = true, underline = #underline s, reverse = #reverse s }

  (* base code: foreground offset 30, background offset 40 *)
  fun baseCode Black = SOME 0 | baseCode Red = SOME 1 | baseCode Green = SOME 2
    | baseCode Yellow = SOME 3 | baseCode Blue = SOME 4 | baseCode Magenta = SOME 5
    | baseCode Cyan = SOME 6 | baseCode White = SOME 7 | baseCode _ = NONE

  (* Palette indices outside 0..255 are clamped: a negative one would print as
   * "~1", and '~' ends a control sequence. *)
  fun palette n = Int.toString (Int.max (0, Int.min (255, n)))

  (* Produce SGR parameter fragments for a foreground color. `Bright` only means
   * something for the eight base colors; around anything else it is dropped. *)
  fun fgParams Default = []
    | fgParams (Color256 n) = ["38;5;" ^ palette n]
    | fgParams (Bright c) =
        (case baseCode c of SOME n => [Int.toString (90 + n)] | NONE => fgParams c)
    | fgParams c = (case baseCode c of SOME n => [Int.toString (30 + n)] | NONE => [])

  fun bgParams Default = []
    | bgParams (Color256 n) = ["48;5;" ^ palette n]
    | bgParams (Bright c) =
        (case baseCode c of SOME n => [Int.toString (100 + n)] | NONE => bgParams c)
    | bgParams c = (case baseCode c of SOME n => [Int.toString (40 + n)] | NONE => [])

  fun styleSgr (s:style) =
    let
      val parts =
          (if #bold s then ["1"] else [])
        @ (if #underline s then ["4"] else [])
        @ (if #reverse s then ["7"] else [])
        @ fgParams (#fg s)
        @ bgParams (#bg s)
    in
      case parts of [] => "0" | _ => String.concatWith ";" parts
    end

  (* ---------------- buffer ---------------- *)
  type cell = { ch : char, style : style }

  (* width, height, and a row-major array of cells *)
  type buffer = { w : int, h : int, cells : cell vector }

  val blank : cell = { ch = #" ", style = defaultStyle }

  fun make (w, h) =
    let val w = Int.max (0, w) and h = Int.max (0, h)
    in { w = w, h = h, cells = Vector.tabulate (w * h, fn _ => blank) } end

  fun width  (b:buffer) = #w b
  fun height (b:buffer) = #h b

  fun inBounds (b:buffer) (x, y) = x >= 0 andalso y >= 0 andalso x < #w b andalso y < #h b

  fun get (b:buffer) (x, y) =
    if inBounds b (x, y) then Vector.sub (#cells b, y * #w b + x) else blank

  (* A control byte in a cell would move the cursor or start an escape sequence
   * when the buffer is printed, so it is stored as a space. *)
  fun printable c = if Char.ord c < 0x20 orelse Char.ord c = 0x7F then #" " else c

  fun setChar (b:buffer) (x, y) ch style =
    if not (inBounds b (x, y)) then b
    else
      let val idx = y * #w b + x
          val cells' = Vector.update (#cells b, idx, { ch = printable ch, style = style })
      in { w = #w b, h = #h b, cells = cells' } end

  (* Drawing through a clip: `put` is setChar, or setChar restricted to a
   * rectangle. *)
  type put = buffer -> int * int -> char -> style -> buffer

  fun drawTextWith (put : put) b (x, y) style s =
    let
      val cs = String.explode s
      fun go _ [] acc = acc
        | go i (c::rest) acc = go (i+1) rest (put acc (x+i, y) c style)
    in go 0 cs b end

  val drawText = drawTextWith setChar

  fun fillRect b {x, y, w, h} ch style =
    let
      fun rows yy acc =
        if yy >= y + h then acc
        else
          let
            fun cols xx acc =
              if xx >= x + w then acc
              else cols (xx+1) (setChar acc (xx, yy) ch style)
          in rows (yy+1) (cols x acc) end
    in rows y b end

  (* ASCII single-line box characters (one byte each so they fit in a cell). *)
  fun drawBoxWith (put : put) b {x, y, w, h} style =
    if w <= 0 orelse h <= 0 then b
    else
      let
        val x2 = x + w - 1
        val y2 = y + h - 1
        (* corners *)
        val b = put b (x, y)   #"+" style
        val b = put b (x2, y)  #"+" style
        val b = put b (x, y2)  #"+" style
        val b = put b (x2, y2) #"+" style
        (* horizontal edges *)
        fun hline yy acc =
          let fun go xx acc = if xx >= x2 then acc else go (xx+1) (put acc (xx, yy) #"-" style)
          in go (x+1) acc end
        val b = hline y b
        val b = hline y2 b
        (* vertical edges *)
        fun vline xx acc =
          let fun go yy acc = if yy >= y2 then acc else go (yy+1) (put acc (xx, yy) #"|" style)
          in go (y+1) acc end
        val b = vline x b
        val b = vline x2 b
      in b end

  val drawBox = drawBoxWith setChar

  fun toText (b:buffer) =
    let
      fun row y = String.implode (List.tabulate (#w b, fn x => #ch (get b (x, y))))
    in String.concatWith "\n" (List.tabulate (#h b, row)) end

  (* SGR parameters accumulate, so every change of style starts from a reset
   * ("0;..."), and cells that keep the style of the cell before them emit
   * nothing. The first cell of the frame always sets its style. *)
  fun toAnsi (b:buffer) =
    let
      fun sgr st = if st = defaultStyle then "\027[0m" else "\027[0;" ^ styleSgr st ^ "m"
      fun row y =
        let
          fun go (x, prev, acc) =
            if x >= #w b then String.concat (List.rev ("\027[0m" :: acc))
            else
              let
                val { ch, style } = get b (x, y)
                val acc = if prev = SOME style then acc else sgr style :: acc
              in go (x + 1, SOME style, String.str ch :: acc) end
        in go (0, if y = 0 then NONE else SOME defaultStyle, []) end
      val body = String.concatWith "\n" (List.tabulate (#h b, row))
    in "\027[2J\027[H" ^ body ^ "\027[0m" end

  (* ---------------- widgets ---------------- *)
  datatype widget =
      Text of style * string
    | Lines of style * string list
    | VBox of widget list
    | HBox of widget list
    | Border of widget
    | Pad of int * widget
    | Fixed of int * int * widget

  fun measure (Text (_, s)) = (String.size s, 1)
    | measure (Lines (_, ls)) =
        let val w = List.foldl (fn (l, m) => Int.max (m, String.size l)) 0 ls
        in (w, List.length ls) end
    | measure (VBox ws) =
        List.foldl (fn (w, (mw, mh)) =>
          let val (cw, ch) = measure w in (Int.max (mw, cw), mh + ch) end) (0, 0) ws
    | measure (HBox ws) =
        List.foldl (fn (w, (mw, mh)) =>
          let val (cw, ch) = measure w in (mw + cw, Int.max (mh, ch)) end) (0, 0) ws
    | measure (Border w) =
        let val (cw, ch) = measure w in (cw + 2, ch + 2) end
    | measure (Pad (n, w)) =
        let val (cw, ch) = measure w
            val n = Int.max (0, n)
        in (cw + 2*n, ch + 2*n) end
    | measure (Fixed (w, h, _)) = (Int.max (0, w), Int.max (0, h))

  fun renderWith (put : put) b (x, y) (Text (st, s)) = drawTextWith put b (x, y) st s
    | renderWith put b (x, y) (Lines (st, ls)) =
        let
          fun go _ [] acc = acc
            | go i (l::rest) acc = go (i+1) rest (drawTextWith put acc (x, y+i) st l)
        in go 0 ls b end
    | renderWith put b (x, y) (VBox ws) =
        let
          fun go _ [] acc = acc
            | go yy (w::rest) acc =
                let val (_, ch) = measure w
                in go (yy + ch) rest (renderWith put acc (x, yy) w) end
        in go y ws b end
    | renderWith put b (x, y) (HBox ws) =
        let
          fun go _ [] acc = acc
            | go xx (w::rest) acc =
                let val (cw, _) = measure w
                in go (xx + cw) rest (renderWith put acc (xx, y) w) end
        in go x ws b end
    | renderWith put b (x, y) (Border w) =
        let
          val (cw, ch) = measure w
          val b = drawBoxWith put b {x = x, y = y, w = cw + 2, h = ch + 2} defaultStyle
        in renderWith put b (x+1, y+1) w end
    | renderWith put b (x, y) (Pad (n, w)) =
        let val n = Int.max (0, n) in renderWith put b (x+n, y+n) w end
    | renderWith put b (x, y) (Fixed (w, h, child)) =
        let
          fun clipped acc (cx, cy) c st =
            (* not cx < x + w: that sum overflows for a very large w *)
            if cx >= x andalso cx - x < w andalso cy >= y andalso cy - y < h
            then put acc (cx, cy) c st
            else acc
        in renderWith clipped b (x, y) child end

  val render = renderWith setChar

  fun draw w =
    let val (cw, ch) = measure w
    in render (make (cw, ch)) (0, 0) w end

  (* ---------------- input events ---------------- *)
  datatype key =
      Char of char
    | Enter | Escape | Tab | Backspace | Space
    | Up | Down | Left | Right
    | Home | End
    | FKey of int
    | Unknown of string

  datatype event = KeyEvent of key | Resize of int * int | Tick

  (* The end of the CSI sequence s = ESC [ ..., by the ECMA-48 grammar:
   * parameter bytes 0x30-0x3F, intermediate bytes 0x20-0x2F, then one final
   * byte 0x40-0x7E. Returns the length of the sequence and whether it is still
   * waiting for more bytes; a byte that cannot continue it is left unconsumed. *)
  fun scanCsi s =
    let
      val n = String.size s
      fun within (lo, hi) i =
        let val c = Char.ord (String.sub (s, i)) in lo <= c andalso c <= hi end
      fun skip range i =
        if i < n andalso within range i then skip range (i + 1) else i
      val i = skip (0x20, 0x2F) (skip (0x30, 0x3F) 2)
    in
      if i >= n then (n, true)
      else if within (0x40, 0x7E) i then (i + 1, false)
      else (i, false)
    end

  (* Parse the leading key. Handles single bytes and CSI/SS3 escape sequences. *)
  fun parseKey s =
    if String.size s = 0 then (Unknown "", 0)
    else
      let val c0 = String.sub (s, 0) in
        case c0 of
            #"\r" => (Enter, 1)
          | #"\n" => (Enter, 1)
          | #"\t" => (Tab, 1)
          | #" "  => (Space, 1)
          | #"\127" => (Backspace, 1)
          | #"\008" => (Backspace, 1)
          | #"\027" =>
              (* escape: maybe a CSI/SS3 sequence ESC [ ... X  or  ESC O X *)
              if String.size s >= 3
                 andalso (String.sub (s,1) = #"[" orelse String.sub (s,1) = #"O")
              then
                let
                  val len = if String.sub (s,1) = #"[" then #1 (scanCsi s) else 3
                  val whole = String.substring (s, 0, len)
                in
                  (case if len = 3 then String.sub (s, 2) else #"?" of
                      #"A" => Up
                    | #"B" => Down
                    | #"C" => Right
                    | #"D" => Left
                    | #"H" => Home
                    | #"F" => End
                    | _    => Unknown whole,
                   len)
                end
              else (Escape, 1)
          | _ => (Char c0, 1)
      end

  (* ---------------- Elm runtime ---------------- *)
  type ('model, 'msg) app =
    { init   : 'model
    , update : 'msg -> 'model -> 'model
    , view   : 'model -> widget
    , onKey  : key -> 'msg option
    , quit   : 'model -> bool }

  fun step (app:('model,'msg) app) ev model =
    case ev of
        KeyEvent k =>
          (case (#onKey app) k of
               SOME msg => (#update app) msg model
             | NONE => model)
      | _ => model

  fun frame (app:('model,'msg) app) model = toAnsi (draw ((#view app) model))

  (* ----- impure terminal loop (isolated) ----- *)
  (* Put the terminal in raw, no-echo mode, hide the cursor, render frames, and
   * read one keystroke at a time, dispatching through the pure `step`. Restores
   * the terminal on exit. Uses stty via OS.Process for portability.
   *
   * isig is off so that Ctrl-C arrives as byte 3 instead of killing the process
   * before the terminal is restored; it ends the loop unless `onKey` maps it. *)
  fun run (app:('model,'msg) app) =
    let
      fun sh cmd = ignore (OS.Process.system cmd)
      val () = sh "stty -echo -icanon -isig min 1 time 0 < /dev/tty"
      val () = print "\027[?25l"   (* hide cursor *)

      fun restore () =
        (print "\027[?25h";        (* show cursor *)
         print "\027[0m";
         sh "stty sane < /dev/tty")

      (* bytes read from the terminal but not yet consumed by a key *)
      val pending = ref ""

      fun readMore () =
        case TextIO.input1 TextIO.stdIn of
            NONE => false
          | SOME c => (pending := !pending ^ String.str c; true)

      (* true if a byte was already waiting, so this never blocks *)
      fun readWaiting () =
        case TextIO.canInput (TextIO.stdIn, 1) of
            SOME n => n > 0 andalso readMore ()
          | NONE => false

      (* Collect the rest of an escape sequence. ESC, ESC [ and ESC O may be
       * keys of their own, so they only take bytes that are already waiting;
       * once a CSI sequence has parameters, wait for its final byte. *)
      fun complete () =
        let val s = !pending in
          if s = "\027" orelse s = "\027[" orelse s = "\027O"
          then if readWaiting () then complete () else ()
          else if String.isPrefix "\027[" s andalso #2 (scanCsi s)
          then if readMore () then complete () else ()
          else ()
        end

      (* NONE at end of input *)
      fun readKey () =
        if !pending = "" andalso not (readMore ()) then NONE
        else
          let
            val () = complete ()
            val (k, n) = parseKey (!pending)
          in
            pending := String.extract (!pending, n, NONE);
            SOME k
          end

      fun loop model =
        if (#quit app) model then model
        else
          (print (frame app model);
           case readKey () of
               NONE => model
             | SOME k =>
                 if k = Char #"\003" andalso not (Option.isSome ((#onKey app) k))
                 then model
                 else loop (step app (KeyEvent k) model))

      val result = loop (#init app) handle e => (restore (); raise e)
      val () = restore ()
    in result end
end
