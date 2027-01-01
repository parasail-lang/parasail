with Ada.Text_IO; use Ada.Text_IO;
procedure Access_To_Subprogram is
   Failure : exception;
   type Fn is access function (X : Integer) return Integer;
   type Rec is record
      F : Fn;
   end record;
   function Inc (X : Integer) return Integer is (X + 1);
   function Dec (X : Integer) return Integer is (X - 1);
   F : Fn := Inc'Access;
   R : Rec := (F => Inc'Access);
   procedure Sub (X : in out Fn; Fail : Boolean) is
   begin
      X := Dec'Access;
      Put_Line ("F" & F (10)'Image & X (10)'Image);
      if Fail then
         raise Failure;
      end if;
   end Sub;
   procedure Anon (X : in out Fn) is
   begin
      for I in 1 .. 20 loop
         if X = null then
            X := Inc'Access;
         else
            X := null;
         end if;
      end loop;
   end Anon;
   procedure Get (X : out Fn) is
   begin
      Put_Line (Boolean'Image (X = null));
      X := null;
   end Get;
begin
   begin
      Sub (F, True);
   exception
      when Failure => Put_Line ("F" & F (10)'Image);
   end;
   Sub (F, False);  Put_Line ("F" & F (10)'Image);
   Sub (R.F, False);  Put_Line ("F" & R.F (10)'Image);
   Anon (R.F);  Put_Line ("F" & R.F (10)'Image);
   for I in 1 .. 20 loop
      Anon (F);
   end loop;
   Put_Line ("F" & F (10)'Image);
   Get (F);  Put_Line (Boolean'Image (F = null));
   Get (F);
end Access_To_Subprogram;
