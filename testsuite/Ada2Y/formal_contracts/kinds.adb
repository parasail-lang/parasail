with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
--  Pre and Post of generic formal subprograms, RM 6.1.1 (1/5, 41/5), with
--  all kinds of actual subprograms.  These need not have contracts.
procedure Kinds is
   type Color is (Red, Green, Blue);

   protected Obj is
      procedure Set (N : Integer);
      entry Wait (N : in out Integer);
   private
      Value : Integer := 0;
   end Obj;

   protected body Obj is
      procedure Set (N : Integer) is
      begin
         Value := N;
      end Set;

      entry Wait (N : in out Integer) when True is
      begin
         N := N + Value;
      end Wait;
   end Obj;

   generic
      type T is (<>);
      with function F (X : T) return T
        with Pre => X /= T'Last, Post => F'Result > X;
      with function Img (X : T) return String
        with Post => Img'Result'Length < 5;
      with function Lit return T with Post => Lit'Result /= T'First;
      with procedure Upd (X : in out Integer)
        with Pre => X > 0, Post => X > X'Old;
      with procedure Put (X : Integer) with Pre => X < 100;
   procedure Try (X : T; N : Integer);

   procedure Try (X : T; N : Integer) is
      V : Integer := N;
      function Ren (Y : T) return T renames F;
   begin
      begin
         Put_Line (T'Image (F (X)));
      exception
         when Assertion_Error => Put_Line ("F is wrong");
      end;
      begin
         Put_Line (T'Image (Ren (X)));
      exception
         when Assertion_Error => Put_Line ("Ren is wrong");
      end;
      begin
         Put_Line (Img (X));
      exception
         when Assertion_Error => Put_Line ("Img is wrong");
      end;
      begin
         Put_Line (T'Image (Lit));
      exception
         when Assertion_Error => Put_Line ("Lit is wrong");
      end;
      begin
         Put (N);
      exception
         when Assertion_Error => Put_Line ("Put is wrong");
      end;
      begin
         Upd (V);
         Put_Line (V'Image);
      exception
         when Assertion_Error => Put_Line ("Upd is wrong" & V'Image);
      end;
   end Try;

   function Prev (C : Color) return Color is
     (if C = Red then Red else Color'Pred (C));

   procedure Try_Next is new Try
     (Color, Color'Succ, Color'Image, Green, Obj.Wait, Obj.Set);
begin
   Try_Next (Red, 5);
   Try_Next (Blue, 200);
   declare
      procedure Try_Prev is new Try
        (Color, Prev, Color'Image, Red, Obj.Wait, Obj.Set);
   begin
      Try_Prev (Blue, -5);
      Try_Prev (Red, 0);
   end;
end Kinds;
