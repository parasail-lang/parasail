--  There are no operators "+" and "-" for enumeration types (RM 4.5.3)

procedure Errors is

   type Color is (Red, Green, Blue);
   type Shade is new Color;
   subtype Warm is Color range Red .. Green;
   type Count is array (Color) of Integer;

   C : Color := Red;
   S : Shade := Red;
   W : Warm := Red;
   B : Boolean := False;
   K : Character := 'a';
   N : Integer := 1;
   V : Count := (others => 0);

   package Own is
      type Day is (Mon, Tue, Wed);
      function "+" (Left : Day; Right : Integer) return Day is
        (Day'Val (Day'Pos (Left) + Right));               -- OK.
   end Own;
   use Own;
   D : Day := Mon + 1;                                    -- OK.

   subtype Upper is Color range C + 1 .. Blue;            -- ERROR:

begin
   C := C + 1;                                            -- ERROR:
   C := 1 + C;                                            -- ERROR:
   C := C - 1;                                            -- ERROR:
   C := Red + N;                                          -- ERROR:
   N := Blue - C;                                         -- ERROR:
   S := S + 1;                                            -- ERROR:
   W := W + 1;                                            -- ERROR:
   B := B + 1;                                            -- ERROR:
   N := B - False;                                        -- ERROR:
   K := K + 1;                                            -- ERROR:
   V (C + 1) := 2;                                        -- ERROR:
   if C + 1 = Green then                                  -- ERROR:
      N := 2;
   end if;
   for I in C .. C + 1 loop                               -- ERROR:
      N := 3;
   end loop;
   D := D + 2;                                            -- OK.
   D := D - 1;                                            -- ERROR:
   C := Color'Val (Color'Pos (C) + 1);                    -- OK.
   C := Color'Succ (C);                                   -- OK.
   N := Color'Pos (C) - Color'Pos (Red);                  -- OK.
end Errors;
