package body Interfaces.C.Strings is

   function To_Chars_Ptr
     (Item : char_array_access; Nul_Check : Boolean := False)
      return chars_ptr is
   begin
      if Item = null then
         return Null_Ptr;
      elsif Nul_Check and then not Is_Nul_Terminated (Item.all) then
         raise Terminator_Error;
      end if;
      return (Data => Item);
   end To_Chars_Ptr;

   function New_Char_Array (Chars : char_array) return chars_ptr is
      Count : size_t := 0;
   begin
      for I in Chars'Range loop
         exit when Chars (I) = nul;
         Count := Count + 1;
      end loop;
      declare
         Copy : char_array (0 .. Count);
      begin
         for I in 1 .. Count loop
            Copy (I - 1) := Chars (Chars'First + (I - 1));
         end loop;
         Copy (Count) := nul;
         return (Data => new char_array'(Copy));
      end;
   end New_Char_Array;

   function New_String (Str : String) return chars_ptr is
     (New_Char_Array (To_C (Str)));

   procedure Free (Item : in out chars_ptr) is
   begin
      --  The storage goes away with the access type
      Item := Null_Ptr;
   end Free;

   function Strlen (Item : chars_ptr) return size_t is
      Count : size_t := 0;
   begin
      if Item.Data = null then
         raise Dereference_Error;
      end if;
      for I in Item.Data'Range loop
         exit when Item.Data (I) = nul;
         Count := Count + 1;
      end loop;
      return Count;
   end Strlen;

   function Value (Item : chars_ptr) return char_array is
      Count  : constant size_t := Strlen (Item);
      Result : char_array (0 .. Count);
   begin
      for I in 1 .. Count loop
         Result (I - 1) := Item.Data (Item.Data'First + (I - 1));
      end loop;
      Result (Count) := nul;
      return Result;
   end Value;

   function Value (Item : chars_ptr; Length : size_t) return char_array is
      Count : size_t;
   begin
      if Item.Data = null then
         raise Dereference_Error;
      elsif Length = 0 then
         raise Constraint_Error;
      end if;
      Count := Strlen (Item) + 1;
      if Length < Count then
         Count := Length;
      end if;
      declare
         Result : char_array (0 .. Count - 1);
      begin
         for I in 1 .. Count loop
            Result (I - 1) := Item.Data (Item.Data'First + (I - 1));
         end loop;
         return Result;
      end;
   end Value;

   function Value (Item : chars_ptr) return String is
      Chars : constant char_array := Value (Item);
   begin
      return To_Ada (Chars);
   end Value;

   function Value (Item : chars_ptr; Length : size_t) return String is
      Count : size_t := Strlen (Item);
   begin
      if Length < Count then
         Count := Length;
      end if;
      declare
         Result : String (1 .. Natural (Count));
      begin
         for I in Result'Range loop
            Result (I) :=
              To_Ada (Item.Data (Item.Data'First + size_t (I - 1)));
         end loop;
         return Result;
      end;
   end Value;

   procedure Update
     (Item   : chars_ptr;
      Offset : size_t;
      Chars  : char_array;
      Check  : Boolean := True) is
      Target : size_t := Offset;
   begin
      if Item.Data = null then
         raise Dereference_Error;
      elsif Check and then Offset + Chars'Length > Strlen (Item) then
         raise Update_Error;
      end if;
      for I in Chars'Range loop
         Item.Data (Item.Data'First + Target) := Chars (I);
         Target := Target + 1;
      end loop;
   end Update;

   procedure Update
     (Item   : chars_ptr;
      Offset : size_t;
      Str    : String;
      Check  : Boolean := True) is
   begin
      if Item.Data = null then
         raise Dereference_Error;
      elsif Str'Length > 0 then
         Update (Item, Offset, To_C (Str, Append_Nul => False), Check);
      end if;
   end Update;

end Interfaces.C.Strings;
