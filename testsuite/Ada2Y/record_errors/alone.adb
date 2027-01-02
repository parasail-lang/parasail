--  A discriminant has to appear alone in a constraint (RM 3.8 (12/3))
procedure Alone is
   subtype Small is Integer range 0 .. 20;
   type R0 (D : Integer) is null record;
   type Rec (D : Small := 1) is record
      A : String (1 .. D);
      B : String (1 .. D + 2);           --  ERROR:
      C : String (1 .. (D));             --  ERROR:
      E : R0 (D);
      F : R0 (D * 2);                    --  ERROR:
      G : Integer := D + 1;
      H : Integer range 0 .. D;          --  ERROR:
      I : String (1 .. Integer (D));     --  ERROR:
   end record;
   type Der (X : Small) is new R0 (X + 1);  --  ERROR:
begin
   null;
end Alone;
