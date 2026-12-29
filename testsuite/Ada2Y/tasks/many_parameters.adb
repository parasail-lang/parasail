--  Accept statements, entries and access to subprogram with many parameters
with Ada.Text_IO; use Ada.Text_IO;
procedure Many_Parameters is
   type R is record A, B : Integer; end record;
   task T is
      entry E (A, B, C, D, F, G : Integer; X : in out R; Y : out Integer; S : String);
   end T;
   task body T is
   begin
      accept E (A, B, C, D, F, G : Integer; X : in out R; Y : out Integer; S : String) do
         Put_Line (S & A'Image & B'Image & C'Image & D'Image & F'Image & G'Image & X.A'Image);
         X.B := A + G; Y := B * 7;
      end E;
   end T;
   protected P is
      entry E (A, B, C, D, F, G, H : Integer; Y : out Integer);
   end P;
   protected body P is
      entry E (A, B, C, D, F, G, H : Integer; Y : out Integer) when True is
      begin
         Y := A + 10 * (B + 10 * (C + 10 * (D + 10 * (F + 10 * (G + 10 * H)))));
      end E;
   end P;
   type Fn is access function (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18 : Integer) return R;
   function Many (A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18 : Integer) return R is
     ((A1 + 2 * A2 + 3 * A3 + 4 * A4 + 5 * A5 + 6 * A6 + 7 * A7 + 8 * A8 + 9 * A9, A10 + 2 * A11 + 3 * A12 + 4 * A13 + 5 * A14 + 6 * A15 + 7 * A16 + 8 * A17 + 9 * A18));
   F : Fn := Many'Access;
   V : R := (5, 6);
   Y : Integer;
begin
   T.E (1, 2, 3, 4, 5, 6, V, Y, "in accept:");
   Put_Line (V.B'Image & Y'Image);
   P.E (1, 2, 3, 4, 5, 6, 7, Y);
   Put_Line (Y'Image);
   V := F (1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18);
   Put_Line (V.A'Image & V.B'Image);
end Many_Parameters;
