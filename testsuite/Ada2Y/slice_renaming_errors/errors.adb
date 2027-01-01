--  Errors in the renaming of slices and named numbers (RM 8.5.1)
procedure Errors is

   N : constant := 3;
   K renames N;                                                     -- OK.
   I : Integer renames N;                                           -- ERROR:
   F : Float renames K;                                             -- ERROR:

   C : constant String := "abcde";
   V : String := "abcde";
   CS : String renames C (2 .. 4);                                  -- OK.
   VS : String renames V (2 .. 4);                                  -- OK.
   T1 : Integer renames V (2 .. 4);                                 -- ERROR:

   procedure Proc (P : String) is
      S : String renames P (P'First .. P'First);                    -- OK.
   begin
      S := "x";                                                     -- ERROR:
   end Proc;

begin
   VS := "xyz";                                                     -- OK.
   VS (3) := 'y';                                                   -- OK.
   CS := "xyz";                                                     -- ERROR:
   CS (3) := 'y';                                                   -- ERROR:
   CS (2 .. 3) := "yy";                                             -- ERROR:
   K := 4;                                                          -- ERROR:
   Proc (C);
end Errors;
