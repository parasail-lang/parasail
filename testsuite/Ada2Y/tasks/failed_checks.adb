with Ada.Text_IO; use Ada.Text_IO;
procedure Failed_Checks is
   --  Checks that fail in entry bodies, barriers, accept statements and
   --  protected procedures

   Zero : Integer := 0;
   function Is_Bad return Boolean is (5 / Zero = 1);
   Blow_Up : Boolean := False;

   protected P is
      procedure Fail;
      entry Fail_In_Body (N : Integer);
      entry Fail_In_Barrier;
      function Count return Integer;
   private
      Num : Integer := 0;
   end P;

   protected body P is
      procedure Fail is
      begin
         Num := Num + 1;
         Num := Num / Zero;
      end Fail;
      entry Fail_In_Body (N : Integer) when True is
      begin
         Num := Num + 1;
         Num := N / Zero;
      end Fail_In_Body;
      entry Fail_In_Barrier when Blow_Up and then Is_Bad is
      begin
         null;
      end Fail_In_Barrier;
      function Count return Integer is (Num);
   end P;

   task Server is
      entry Divide (N : Integer; By : Integer);
   end Server;
   task body Server is
      Result : Integer := 0;
   begin
      loop
         begin
            select
               accept Divide (N : Integer; By : Integer) do
                  Result := N / By;
               end Divide;
            or
               terminate;
            end select;
         exception
            when Constraint_Error =>
               null;  --  The server has the exception, too
         end;
      end loop;
   end Server;
begin
   for I in 1 .. 2 loop
      begin
         P.Fail;
      exception
         when Constraint_Error => Put_Line ("Fail" & P.Count'Image);
      end;
      begin
         P.Fail_In_Body (I);
      exception
         when Constraint_Error => Put_Line ("Fail_In_Body" & P.Count'Image);
      end;
      begin
         Blow_Up := True;
         P.Fail_In_Barrier;
      exception
         when Program_Error => Put_Line ("Fail_In_Barrier");
      end;
      Blow_Up := False;
      begin
         Server.Divide (I, 0);
      exception
         when Constraint_Error => Put_Line ("Divide");
      end;
      Server.Divide (I, I);
   end loop;
end Failed_Checks;
