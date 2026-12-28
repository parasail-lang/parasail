--  Exceptions raised and passed on by handlers of nested blocks, in functions
--  that go on after the exception, and need their storage region for that.
with Ada.Text_IO; use Ada.Text_IO;
procedure Raise_In_Handler is
   Failure : exception;

   function Assigned return Integer is
      X : Integer;
   begin
      begin
         X := Integer'Value ("x");
         return X;
      exception
         when Constraint_Error => raise Failure;
      end;
   exception
      when Failure => Put_Line ("handler of Assigned"); return 1;
   end Assigned;

   function Returned return Integer is
   begin
      begin
         raise Failure;
      exception
         when Failure => return Integer'Value ("x");
      end;
   exception
      when Constraint_Error => Put_Line ("handler of Returned"); return 2;
   end Returned;

   function Replaced return Integer is
   begin
      begin
         raise Failure;
      exception
         when Failure => raise Constraint_Error;
      end;
   exception
      when Constraint_Error => Put_Line ("handler of Replaced"); return 3;
   end Replaced;

   function Passed return Integer is
   begin
      begin
         raise Failure;
      end;
   exception
      when Failure => Put_Line ("handler of Passed"); return 4;
   end Passed;

   generic
      with function F return Integer;
   procedure Try (Name : String);

   procedure Try (Name : String) is
   begin
      Put_Line (Name & F'Image);
   exception
      when others => Put_Line (Name & " wrong exception");
   end Try;

   procedure Try_Assigned is new Try (Assigned);
   procedure Try_Returned is new Try (Returned);
   procedure Try_Replaced is new Try (Replaced);
   procedure Try_Passed is new Try (Passed);
begin
   Try_Assigned ("Assigned");
   Try_Returned ("Returned");
   Try_Replaced ("Replaced");
   Try_Passed ("Passed");
end Raise_In_Handler;
