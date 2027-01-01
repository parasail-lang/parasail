--  Exception_Id is a polymorphic type of the core library; no tag is checked
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Exceptions; use Ada.Exceptions;
procedure Exception_Ids is
   Aa, Bb : exception;
   Id : Exception_Id := Null_Id;
begin
   Id := Aa'Identity;
   Put_Line (Exception_Name (Id));
   Put_Line (Exception_Name (Aa'Identity));
   Put_Line (Exception_Name (Bb'Identity));
   begin
      Raise_Exception (Id);
   exception
      when X : Aa =>
         begin
            Raise_Exception (Bb'Identity);
         exception
            when Y : others => Put_Line ("in " & Exception_Name (Y) & " " & Exception_Name (X));
         end;
         Put_Line (Exception_Name (X));
         begin
           Reraise_Occurrence (X);
         exception
            when Z : others => Put_Line (Exception_Name (Z));
         end;
      when W : others => Put_Line ("other " & Exception_Name (W));
   end;
end Exception_Ids;
