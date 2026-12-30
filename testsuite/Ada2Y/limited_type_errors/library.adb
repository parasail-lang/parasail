--  Types derived from limited types of the library, and private extensions
with Ada.Finalization;
procedure Library is
   package P is
      type Root is tagged limited private;
      type Child is new Root with private;
   private
      type Root is tagged limited null record;
      type Child is new Root with null record;
   end P;
   type Handle is new Ada.Finalization.Limited_Controlled with null record;
   type Pair is record
      First, Second : Handle;
   end record;
   A, B : P.Child;
   C, D : Handle;
   E, F : Pair;
begin
   A := B;   --  ERROR:
   C := D;   --  ERROR:
   E := F;   --  ERROR:
   if A = B then   --  ERROR:
      null;
   elsif C = D then   --  ERROR:
      null;
   elsif E = F then   --  ERROR:
      null;
   end if;
end Library;
