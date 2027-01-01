--  Named numbers, choices (RM 3.3.2 (3), 5.4 (5-10))
procedure Numbers is
   type Color is (Red, Green);
   function Next (C : Color) return Color is
     (if C = Red then Green else Red)
     with Static;
   function Plain return Integer is (3);

   V : Integer := 3;
   C : constant Integer := V;
   A : array (1 .. 4) of Integer;
   N_1 : constant := A'Length;                                     -- OK.
   N_2 : constant := 2 * V + 1;                                    -- ERROR:
   N_3 : constant := C;                                            -- ERROR:
   N_4 : constant := Plain;                                        -- ERROR:
   Hue : Color := Red;
begin
   case Hue is                                                     -- ERROR:
      when Next (Red) => null;
   end case;
   case Hue is
      when Next (Red) => null;
      when Next (Green) => null;
      when Green => null;                                          -- ERROR:
   end case;
end Numbers;
