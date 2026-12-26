with Ada.Characters.Conversions;

package body Ada.Tags is

   package Core renames A2X.Core.Tags;

   function Checked_Index (T : Tag) return Positive is
      Result : constant Integer := Core.To_Index (T);
   begin
      if Result = 0 then
         raise Tag_Error with "No_Tag";
      end if;
      return Result;
   end Checked_Index;

   function To_Upper (C : Character) return Character is
     (if C in 'a' .. 'z' then
        Character'Val (Character'Pos (C) - 32) else C);

   function Image (Index : Positive) return String is
   --  Return the full name of a type, in upper case
      Name   : constant String := Standard."from_univ" (Core.Name (Index));
      Result : String (1 .. Name'Length);
      Last   : Natural := 0;
      Local  : constant String := "NULL TYPE.";
      --  The engine's prefix for names declared within a subprogram
   begin
      for C of Name loop
         if C not in '<' | '>' then
            --  Omit the engine's "<>"
            Last := Last + 1;
            Result (Last) := To_Upper (C);
         end if;
      end loop;
      if Last > Local'Length and then Result (1 .. Local'Length) = Local then
         declare
            Short : constant String (1 .. Last - Local'Length) :=
              Result (Local'Length + 1 .. Last);
         begin
            return Short;
         end;
      end if;
      return Result (1 .. Last);
   end Image;

   function Expanded_Name (T : Tag) return String is
     (Image (Checked_Index (T)));

   function Wide_Expanded_Name (T : Tag) return Wide_String is
     (Ada.Characters.Conversions.To_Wide_String (Expanded_Name (T)));

   function Wide_Wide_Expanded_Name (T : Tag) return Wide_Wide_String is
     (Ada.Characters.Conversions.To_Wide_Wide_String (Expanded_Name (T)));

   function External_Tag (T : Tag) return String is (Expanded_Name (T));

   function Internal_Tag (External : String) return Tag is
      Wanted : String := External;
   begin
      for C of Wanted loop
         C := To_Upper (C);
      end loop;
      for I in 1 .. Core.Num_Types loop
         if Core.Is_Tag (I) and then Image (I) = Wanted then
            return Core.To_Tag (I);
         end if;
      end loop;
      raise Tag_Error with "No type has the external tag " & External;
   end Internal_Tag;

   function Is_Descendant (Index, Ancestor : Positive) return Boolean is
      Next : Natural := Index;
      N    : Positive := 1;
   begin
      while Next /= 0 loop
         if Next = Ancestor then
            return True;
         end if;
         Next := Core.Parent (Next);
      end loop;
      loop
         Next := Core.Nth_Interface (Index, N);
         exit when Next = 0;
         if Next = Ancestor then
            return True;
         end if;
         N := N + 1;
      end loop;
      return False;
   end Is_Descendant;

   function Descendant_Tag (External : String; Ancestor : Tag) return Tag is
      Result : constant Tag := Internal_Tag (External);
   begin
      if not Is_Descendant (Checked_Index (Result), Checked_Index (Ancestor))
      then
         raise Tag_Error with External & " is not a descendant";
      end if;
      return Result;
   end Descendant_Tag;

   function Is_Descendant_At_Same_Level
     (Descendant, Ancestor : Tag) return Boolean is
     (Is_Descendant (Checked_Index (Descendant), Checked_Index (Ancestor)));
   --  TBD: The levels are not compared

   function Parent_Tag (T : Tag) return Tag is
     (Core.To_Tag (Core.Parent (Checked_Index (T))));

   function Interface_Ancestor_Tags (T : Tag) return Tag_Array is
      Index : constant Positive := Checked_Index (T);
      Count : Natural := 0;
   begin
      while Core.Nth_Interface (Index, Count + 1) /= 0 loop
         Count := Count + 1;
      end loop;
      declare
         Result : Tag_Array (1 .. Count);
      begin
         for I in Result'Range loop
            Result (I) := Core.To_Tag (Core.Nth_Interface (Index, I));
         end loop;
         return Result;
      end;
   end Interface_Ancestor_Tags;

   function Is_Abstract (T : Tag) return Boolean is
     (Core.Is_Abstract (Checked_Index (T)));

end Ada.Tags;
