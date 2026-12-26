package body Interfaces.C is

   function To_C (Item : Character) return char is
     (char'Val (Character'Pos (Item)));

   function To_Ada (Item : char) return Character is
     (Character'Val (char'Pos (Item)));

   function Is_Nul_Terminated (Item : char_array) return Boolean is
   begin
      for I in Item'Range loop
         if Item (I) = nul then
            return True;
         end if;
      end loop;
      return False;
   end Is_Nul_Terminated;

   function To_C
     (Item : String; Append_Nul : Boolean := True) return char_array is
   begin
      if Append_Nul then
         declare
            Result : char_array (0 .. size_t (Item'Length));
         begin
            for I in 1 .. Item'Length loop
               Result (size_t (I - 1)) := To_C (Item (Item'First + I - 1));
            end loop;
            Result (size_t (Item'Length)) := nul;
            return Result;
         end;
      elsif Item'Length = 0 then
         raise Constraint_Error;
      else
         declare
            Result : char_array (0 .. size_t (Item'Length - 1));
         begin
            for I in 1 .. Item'Length loop
               Result (size_t (I - 1)) := To_C (Item (Item'First + I - 1));
            end loop;
            return Result;
         end;
      end if;
   end To_C;

   function Length_Of (Item : char_array; Trim_Nul : Boolean)
     return Natural is
      Count : Natural := 0;
   begin
      if not Trim_Nul then
         return Item'Length;
      end if;
      for I in Item'Range loop
         if Item (I) = nul then
            return Count;
         end if;
         Count := Count + 1;
      end loop;
      raise Terminator_Error;
   end Length_Of;

   function To_Ada
     (Item : char_array; Trim_Nul : Boolean := True) return String is
      Count  : constant Natural := Length_Of (Item, Trim_Nul);
      Result : String (1 .. Count);
   begin
      for I in 1 .. Count loop
         Result (I) := To_Ada (Item (Item'First + size_t (I - 1)));
      end loop;
      return Result;
   end To_Ada;

   procedure To_C
     (Item       : String;
      Target     : out char_array;
      Count      : out size_t;
      Append_Nul : Boolean := True) is
      Needed : constant Natural :=
        Item'Length + (if Append_Nul then 1 else 0);
   begin
      if Target'Length < Needed then
         raise Constraint_Error;
      end if;
      for I in 1 .. Item'Length loop
         Target (Target'First + size_t (I - 1)) :=
           To_C (Item (Item'First + I - 1));
      end loop;
      if Append_Nul then
         Target (Target'First + size_t (Item'Length)) := nul;
      end if;
      Count := size_t (Needed);
   end To_C;

   procedure To_Ada
     (Item     : char_array;
      Target   : out String;
      Count    : out Natural;
      Trim_Nul : Boolean := True) is
      Needed : constant Natural := Length_Of (Item, Trim_Nul);
   begin
      if Needed > Target'Length then
         raise Constraint_Error;
      end if;
      for I in 1 .. Needed loop
         Target (Target'First + I - 1) :=
           To_Ada (Item (Item'First + size_t (I - 1)));
      end loop;
      Count := Needed;
   end To_Ada;

   function To_C (Item : Wide_Character) return wchar_t is
     (wchar_t'Val (Wide_Character'Pos (Item)));

   function To_Ada (Item : wchar_t) return Wide_Character is
     (Wide_Character'Val (wchar_t'Pos (Item)));

   function Is_Nul_Terminated (Item : wchar_array) return Boolean is
   begin
      for I in Item'Range loop
         if Item (I) = wide_nul then
            return True;
         end if;
      end loop;
      return False;
   end Is_Nul_Terminated;

   function To_C
     (Item : Wide_String; Append_Nul : Boolean := True) return wchar_array is
   begin
      if Append_Nul then
         declare
            Result : wchar_array (0 .. size_t (Item'Length));
         begin
            for I in 1 .. Item'Length loop
               Result (size_t (I - 1)) := To_C (Item (Item'First + I - 1));
            end loop;
            Result (size_t (Item'Length)) := wide_nul;
            return Result;
         end;
      elsif Item'Length = 0 then
         raise Constraint_Error;
      else
         declare
            Result : wchar_array (0 .. size_t (Item'Length - 1));
         begin
            for I in 1 .. Item'Length loop
               Result (size_t (I - 1)) := To_C (Item (Item'First + I - 1));
            end loop;
            return Result;
         end;
      end if;
   end To_C;

   function Length_Of (Item : wchar_array; Trim_Nul : Boolean)
     return Natural is
      Count : Natural := 0;
   begin
      if not Trim_Nul then
         return Item'Length;
      end if;
      for I in Item'Range loop
         if Item (I) = wide_nul then
            return Count;
         end if;
         Count := Count + 1;
      end loop;
      raise Terminator_Error;
   end Length_Of;

   function To_Ada
     (Item : wchar_array; Trim_Nul : Boolean := True) return Wide_String is
      Count  : constant Natural := Length_Of (Item, Trim_Nul);
      Result : Wide_String (1 .. Count);
   begin
      for I in 1 .. Count loop
         Result (I) := To_Ada (Item (Item'First + size_t (I - 1)));
      end loop;
      return Result;
   end To_Ada;

   procedure To_C
     (Item       : Wide_String;
      Target     : out wchar_array;
      Count      : out size_t;
      Append_Nul : Boolean := True) is
      Needed : constant Natural :=
        Item'Length + (if Append_Nul then 1 else 0);
   begin
      if Target'Length < Needed then
         raise Constraint_Error;
      end if;
      for I in 1 .. Item'Length loop
         Target (Target'First + size_t (I - 1)) :=
           To_C (Item (Item'First + I - 1));
      end loop;
      if Append_Nul then
         Target (Target'First + size_t (Item'Length)) := wide_nul;
      end if;
      Count := size_t (Needed);
   end To_C;

   procedure To_Ada
     (Item     : wchar_array;
      Target   : out Wide_String;
      Count    : out Natural;
      Trim_Nul : Boolean := True) is
      Needed : constant Natural := Length_Of (Item, Trim_Nul);
   begin
      if Needed > Target'Length then
         raise Constraint_Error;
      end if;
      for I in 1 .. Needed loop
         Target (Target'First + I - 1) :=
           To_Ada (Item (Item'First + size_t (I - 1)));
      end loop;
      Count := Needed;
   end To_Ada;

   function To_C (Item : Wide_Character) return char16_t is
     (char16_t'Val (Wide_Character'Pos (Item)));

   function To_Ada (Item : char16_t) return Wide_Character is
     (Wide_Character'Val (char16_t'Pos (Item)));

   function Is_Nul_Terminated (Item : char16_array) return Boolean is
   begin
      for I in Item'Range loop
         if Item (I) = char16_nul then
            return True;
         end if;
      end loop;
      return False;
   end Is_Nul_Terminated;

   function To_C
     (Item : Wide_String; Append_Nul : Boolean := True) return char16_array is
   begin
      if Append_Nul then
         declare
            Result : char16_array (0 .. size_t (Item'Length));
         begin
            for I in 1 .. Item'Length loop
               Result (size_t (I - 1)) := To_C (Item (Item'First + I - 1));
            end loop;
            Result (size_t (Item'Length)) := char16_nul;
            return Result;
         end;
      elsif Item'Length = 0 then
         raise Constraint_Error;
      else
         declare
            Result : char16_array (0 .. size_t (Item'Length - 1));
         begin
            for I in 1 .. Item'Length loop
               Result (size_t (I - 1)) := To_C (Item (Item'First + I - 1));
            end loop;
            return Result;
         end;
      end if;
   end To_C;

   function Length_Of (Item : char16_array; Trim_Nul : Boolean)
     return Natural is
      Count : Natural := 0;
   begin
      if not Trim_Nul then
         return Item'Length;
      end if;
      for I in Item'Range loop
         if Item (I) = char16_nul then
            return Count;
         end if;
         Count := Count + 1;
      end loop;
      raise Terminator_Error;
   end Length_Of;

   function To_Ada
     (Item : char16_array; Trim_Nul : Boolean := True) return Wide_String is
      Count  : constant Natural := Length_Of (Item, Trim_Nul);
      Result : Wide_String (1 .. Count);
   begin
      for I in 1 .. Count loop
         Result (I) := To_Ada (Item (Item'First + size_t (I - 1)));
      end loop;
      return Result;
   end To_Ada;

   procedure To_C
     (Item       : Wide_String;
      Target     : out char16_array;
      Count      : out size_t;
      Append_Nul : Boolean := True) is
      Needed : constant Natural :=
        Item'Length + (if Append_Nul then 1 else 0);
   begin
      if Target'Length < Needed then
         raise Constraint_Error;
      end if;
      for I in 1 .. Item'Length loop
         Target (Target'First + size_t (I - 1)) :=
           To_C (Item (Item'First + I - 1));
      end loop;
      if Append_Nul then
         Target (Target'First + size_t (Item'Length)) := char16_nul;
      end if;
      Count := size_t (Needed);
   end To_C;

   procedure To_Ada
     (Item     : char16_array;
      Target   : out Wide_String;
      Count    : out Natural;
      Trim_Nul : Boolean := True) is
      Needed : constant Natural := Length_Of (Item, Trim_Nul);
   begin
      if Needed > Target'Length then
         raise Constraint_Error;
      end if;
      for I in 1 .. Needed loop
         Target (Target'First + I - 1) :=
           To_Ada (Item (Item'First + size_t (I - 1)));
      end loop;
      Count := Needed;
   end To_Ada;

   function To_C (Item : Wide_Wide_Character) return char32_t is
     (char32_t'Val (Wide_Wide_Character'Pos (Item)));

   function To_Ada (Item : char32_t) return Wide_Wide_Character is
     (Wide_Wide_Character'Val (char32_t'Pos (Item)));

   function Is_Nul_Terminated (Item : char32_array) return Boolean is
   begin
      for I in Item'Range loop
         if Item (I) = char32_nul then
            return True;
         end if;
      end loop;
      return False;
   end Is_Nul_Terminated;

   function To_C
     (Item : Wide_Wide_String; Append_Nul : Boolean := True) return char32_array is
   begin
      if Append_Nul then
         declare
            Result : char32_array (0 .. size_t (Item'Length));
         begin
            for I in 1 .. Item'Length loop
               Result (size_t (I - 1)) := To_C (Item (Item'First + I - 1));
            end loop;
            Result (size_t (Item'Length)) := char32_nul;
            return Result;
         end;
      elsif Item'Length = 0 then
         raise Constraint_Error;
      else
         declare
            Result : char32_array (0 .. size_t (Item'Length - 1));
         begin
            for I in 1 .. Item'Length loop
               Result (size_t (I - 1)) := To_C (Item (Item'First + I - 1));
            end loop;
            return Result;
         end;
      end if;
   end To_C;

   function Length_Of (Item : char32_array; Trim_Nul : Boolean)
     return Natural is
      Count : Natural := 0;
   begin
      if not Trim_Nul then
         return Item'Length;
      end if;
      for I in Item'Range loop
         if Item (I) = char32_nul then
            return Count;
         end if;
         Count := Count + 1;
      end loop;
      raise Terminator_Error;
   end Length_Of;

   function To_Ada
     (Item : char32_array; Trim_Nul : Boolean := True) return Wide_Wide_String is
      Count  : constant Natural := Length_Of (Item, Trim_Nul);
      Result : Wide_Wide_String (1 .. Count);
   begin
      for I in 1 .. Count loop
         Result (I) := To_Ada (Item (Item'First + size_t (I - 1)));
      end loop;
      return Result;
   end To_Ada;

   procedure To_C
     (Item       : Wide_Wide_String;
      Target     : out char32_array;
      Count      : out size_t;
      Append_Nul : Boolean := True) is
      Needed : constant Natural :=
        Item'Length + (if Append_Nul then 1 else 0);
   begin
      if Target'Length < Needed then
         raise Constraint_Error;
      end if;
      for I in 1 .. Item'Length loop
         Target (Target'First + size_t (I - 1)) :=
           To_C (Item (Item'First + I - 1));
      end loop;
      if Append_Nul then
         Target (Target'First + size_t (Item'Length)) := char32_nul;
      end if;
      Count := size_t (Needed);
   end To_C;

   procedure To_Ada
     (Item     : char32_array;
      Target   : out Wide_Wide_String;
      Count    : out Natural;
      Trim_Nul : Boolean := True) is
      Needed : constant Natural := Length_Of (Item, Trim_Nul);
   begin
      if Needed > Target'Length then
         raise Constraint_Error;
      end if;
      for I in 1 .. Needed loop
         Target (Target'First + I - 1) :=
           To_Ada (Item (Item'First + size_t (I - 1)));
      end loop;
      Count := Needed;
   end To_Ada;
end Interfaces.C;
