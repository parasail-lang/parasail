with Ada.Text_IO; use Ada.Text_IO;

package body Wide_Items is

   overriding procedure Finalize (X : in out Item) is
   begin
      if X.N > 0 then
         Put_Line ("  finalize" & X.N'Image);
      end if;
   end Finalize;

   overriding procedure Adjust (X : in out Copied) is
   begin
      if X.N > 0 then
         X.N := X.N + 100;
         Put_Line ("  adjust" & X.N'Image);
      end if;
   end Adjust;

   overriding procedure Finalize (X : in out Copied) is
   begin
      if X.N > 0 then
         Put_Line ("  finalize copied" & X.N'Image);
      end if;
   end Finalize;

   package body Makers is

      function Extended (N : Natural) return Shape'Class is
      begin
         return R : Item do
            R.N := N;
         end return;
      end Extended;

      function Aggregate (N : Natural) return Shape'Class is
      begin
         return Item'(Ada.Finalization.Limited_Controlled with N => N);
      end Aggregate;

      function Holding (N : Natural) return Shape'Class is
      begin
         return R : Holder do
            R.First.N := N;
            R.Second.N := N + 1;
         end return;
      end Holding;

      function Wide (N : Natural) return Plain'Class is
      begin
         return R : Holder do
            R.First.N := N;
            R.Second.N := N + 1;
         end return;
      end Wide;

      function Early (N : Natural) return Item'Class is
      begin
         return R : Item do
            R.N := N;
            if N mod 2 = 1 then
               return;
            end if;
            R.N := 10 * N;
         end return;
      end Early;

      function Failing (N : Natural) return Item'Class is
      begin
         return R : Item do
            R.N := N;
            raise Failure;
         end return;
      end Failing;

      function Handled (N : Natural) return Item'Class is
      begin
         return R : Item do
            begin
               R.N := N;
               raise Failure;
            exception
               when Failure =>
                  R.N := R.N + 1;
            end;
         end return;
      end Handled;

      function Nested (N : Natural) return Item'Class is
         Local : Item;
      begin
         Local.N := N + 1;
         declare
            Inner : Item;
         begin
            Inner.N := N + 2;
            return R : Item do
               R.N := N;
            end return;
         end;
      end Nested;

      function In_Loop (N : Natural) return Item'Class is
      begin
         for I in 1 .. 10 loop
            if I * I >= N then
               return R : Item do
                  R.N := I;
               end return;
            end if;
         end loop;
         return Item'(Ada.Finalization.Limited_Controlled with N => 11);
      end In_Loop;

      function Of_Copied (N : Natural) return Copied'Class is
      begin
         return R : Copied do
            R.N := N;
         end return;
      end Of_Copied;

      function Constant_Copied (X : Copied) return Copied'Class is
      begin
         return R : constant Copied := X;
      end Constant_Copied;

   end Makers;

end Wide_Items;
