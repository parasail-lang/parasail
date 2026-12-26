package body Ada.Exceptions is

   package XT renames A2X.Core.Exception_Type;

   function To_Upper (C : Character) return Character is
     (if C in 'a' .. 'z' then
        Character'Val (Character'Pos (C) - 32) else C);

   function Engine_Name (X : Exception_Occurrence) return String is
     (Standard."from_univ" (XT.Exception_Name (X)));

   function Has_Prefix (Name, Prefix : String) return Boolean is
     (Name'Length > Prefix'Length
      and then Name (Name'First .. Name'First + Prefix'Length - 1) = Prefix);

   function Exception_Name (X : Exception_Occurrence) return String is
      Name : String := Engine_Name (X);
      First : Integer := Name'First;
      Last : Integer := Name'Last;
      Predefined : constant String := "A2X.CORE.EXCEPTIONS.";
      Local : constant String := "NULL TYPE.";
      --  The engine's prefix for names declared within a subprogram
   begin
      for I in First .. Last loop
         if Name (I) = '<' then
            --  Omit the engine's "<>"
            Last := I - 1;
            exit;
         end if;
         Name (I) := To_Upper (Name (I));
      end loop;
      if Has_Prefix (Name, Predefined) then
         First := First + Predefined'Length;
      elsif Has_Prefix (Name, Local) then
         First := First + Local'Length;
      end if;
      return Name (First .. Last);
   end Exception_Name;

   function Exception_Message (X : Exception_Occurrence) return String is
     (Standard."from_univ" (XT.Exception_Message (X)));

   function Exception_Information (X : Exception_Occurrence) return String is
      Message : constant String := Exception_Message (X);
   begin
      if Message'Length = 0 then
         return Exception_Name (X);
      end if;
      return Exception_Name (X) & ": " & Message;
   end Exception_Information;

   function Exception_Identity (X : Exception_Occurrence) return Exception_Id
     is (X);

   procedure Raise_Exception
     (E : in Exception_Id; Message : in String := "") is
      Occurrence : Exception_Occurrence := E;
   begin
      if E = Null_Id then
         raise Constraint_Error with "Null_Id raised";
      end if;
      XT.Set_Message (Occurrence, Standard."to_univ" (Message));
      XT.Raise_Occurrence (Occurrence);
   end Raise_Exception;

   procedure Reraise_Occurrence (X : in Exception_Occurrence) is
   begin
      if X /= Null_Occurrence then
         XT.Raise_Occurrence (X);
      end if;
   end Reraise_Occurrence;

   procedure Save_Occurrence
     (Target : out Exception_Occurrence;
      Source : in Exception_Occurrence) is
   begin
      Target := Source;
   end Save_Occurrence;

end Ada.Exceptions;
