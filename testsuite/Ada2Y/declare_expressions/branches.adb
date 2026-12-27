with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;
--  The value of a conditional, case or declare expression is a new object in
--  some branches, and an existing one in others
procedure Branches is
   package P is
      type T is new Ada.Finalization.Controlled with record
         N : Integer := 0;
      end record;
      overriding procedure Adjust (X : in out T);
      overriding procedure Finalize (X : in out T);
      function Make (N : Integer) return T;
      function Val (X : T) return Integer is (X.N);
      Live : Integer := 0;
      --  The number of objects whose N is not zero
   end P;
   package body P is
      procedure Adjust (X : in out T) is
      begin
         if X.N /= 0 then
            Live := Live + 1;
         end if;
      end Adjust;
      procedure Finalize (X : in out T) is
      begin
         if X.N /= 0 then
            Live := Live - 1;
            X.N := 0;
         end if;
      end Finalize;
      function Make (N : Integer) return T is
      begin
         Live := Live + 1;
         return (Ada.Finalization.Controlled with N => N);
      end Make;
   end P;
   use P;

   type List is array (Positive range <>) of T;
   function Make (A, B : Integer) return List is
     (1 => Make (A), 2 => Make (B));
   function Sum (L : List) return Integer is
      Result : Integer := 0;
   begin
      for X of L loop
         Result := Result * 10 + X.N;
      end loop;
      return Result;
   end Sum;
   subtype Two is List (1 .. 2);
   function Sum_2 (L : Two) return Integer is (Sum (L));

   procedure Show (What : String; N : Integer) is
   begin
      Put_Line (What & N'Image & " live" & Live'Image);
   end Show;

   B : T := Make (5);
   L : List := Make (6, 7);
   N : Integer;
begin
   for I in 0 .. 2 loop
      N := Val ((if I = 0 then B elsif I = 1 then Make (1) else Make (2)));
      Show ("if", N);
      N := Val ((case I is
                   when 0 => B,
                   when 1 => Make (1),
                   when others => Make (2)));
      Show ("case", N);
      N := Val ((case I is
                   when 0 => (if N > 0 then Make (3) else B),
                   when 1 => (declare
                                 X : constant T := Make (3);
                              begin Make (Val (X) + 1)),
                   when others => (declare
                                      X : constant T := Make (8);
                                   begin X)));
      Show ("nested", N);
      if Val ((case I is when 0 => B, when others => Make (I))) = I then
         Show ("condition", I);
      end if;
      declare
         X : constant T :=
           (case I is
               when 0 => B,
               when 1 => Make (1),
               when others => (declare
                                  X : constant T := Make (4);
                               begin X));
         Y : T := (if I = 0 then B else Make (2));
         Z : constant Integer :=
           Val ((case I is when 0 => B, when others => Make (9)));
      begin
         Show ("objects", X.N * 100 + Y.N * 10 + Z);
         Y := (case I is when 0 => B, when others => Make (3));
         Show ("assignment", Y.N);
      end;
      Show ("array if", Sum ((if I = 0 then L else Make (1, 2))));
      Show ("array case",
            Sum ((case I is when 0 => L, when others => Make (1, 2))));
      Show ("subtype", Sum_2 ((if I = 0 then L else Make (3, 4))));
   end loop;
   Show ("end", 0);
end Branches;
