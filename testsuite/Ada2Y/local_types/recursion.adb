--  Dispatching calls after a recursive call has returned
with Ada.Text_IO; use Ada.Text_IO;
procedure Recursion is
   package P is
      type Root is abstract tagged null record;
      procedure Show (X : Root) is abstract;
      procedure Call (X : Root'Class);
   end P;
   package body P is
      procedure Call (X : Root'Class) is
      begin
         Show (X);
      end Call;
   end P;
   procedure Rec (N : Integer) is
      Loc : Integer := N * 100;
      package Q is
         type T is new P.Root with record I : Integer; end record;
         procedure Show (X : T);
         procedure Direct (X : T);
      end Q;
      package body Q is
         procedure Show (X : T) is
         begin
            Put_Line ("Show" & N'Image & Loc'Image & X.I'Image);
         end Show;
         procedure Direct (X : T) is
         begin
            Put_Line ("Direct" & N'Image & Loc'Image & X.I'Image);
         end Direct;
      end Q;
      O : Q.T := (P.Root with I => N);
   begin
      P.Call (O);
      if N > 1 then
         Rec (N - 1);
      end if;
      P.Call (O);
      Q.Direct (O);
      Loc := Loc + 1;
      P.Call (P.Root'Class (O));
   end Rec;
begin
   Rec (3);
end Recursion;
