--  Ada.Strings.Text_Buffers.Bounded (RM A.4.12)

with Ada.Characters.Conversions;
with Ada.Strings.UTF_Encoding.Wide_Wide_Strings;

package body Ada.Strings.Text_Buffers.Bounded is

   function Text_Truncated (Buffer : in Buffer_Type) return Boolean is
     (Buffer.Truncated);

   procedure Add
     (Buffer : in out Buffer_Type; Item : in Wide_Wide_String)
   is
      Room : constant Text_Buffer_Count :=
        Buffer.Max_Characters - Buffer.Length;
      Size : constant Text_Buffer_Count :=
        Text_Buffer_Count'Min (Item'Length, Room);
   begin
      Buffer.Data (Buffer.Length + 1 .. Buffer.Length + Size) :=
        Character_Array
          (Item (Item'First .. Item'First + (Natural (Size) - 1)));
      Buffer.Length := Buffer.Length + Size;
      if Item'Length > Room then
         Buffer.Truncated := True;
      end if;
   end Add;

   procedure Store
     (Buffer : in out Buffer_Type; Item : in Wide_Wide_String) is
   --  Add Item, after the indentation if it starts a line
   begin
      if Item'Length > 0 then
         if not Buffer.In_Line then
            if Buffer.Indent > 0 then
               Add (Buffer, (1 .. Natural (Buffer.Indent) => ' '));
            end if;
            Buffer.In_Line := True;
         end if;
         Add (Buffer, Item);
      end if;
   end Store;

   function Take (Buffer : in out Buffer_Type) return Wide_Wide_String is
   --  Return the text, and make Buffer empty
      Result : constant Wide_Wide_String :=
        Wide_Wide_String (Buffer.Data (1 .. Buffer.Length));
   begin
      Buffer.Length := 0;
      Buffer.Truncated := False;
      Buffer.Indent := 0;
      Buffer.In_Line := False;
      return Result;
   end Take;

   function Get (Buffer : in out Buffer_Type) return String is
   begin
      return Characters.Conversions.To_String (Take (Buffer), Substitute => '?');
   end Get;

   function Wide_Get (Buffer : in out Buffer_Type) return Wide_String is
   begin
      return Characters.Conversions.To_Wide_String
        (Take (Buffer), Substitute => '?');
   end Wide_Get;

   function Wide_Wide_Get (Buffer : in out Buffer_Type) return Wide_Wide_String is
   begin
      return Take (Buffer);
   end Wide_Wide_Get;

   function Get_UTF_8 (Buffer : in out Buffer_Type) return UTF_Encoding.UTF_8_String is
   begin
      return UTF_Encoding.Wide_Wide_Strings.Encode (Take (Buffer));
   end Get_UTF_8;

   function Wide_Get_UTF_16 (Buffer : in out Buffer_Type) return UTF_Encoding.UTF_16_Wide_String is
   begin
      return UTF_Encoding.Wide_Wide_Strings.Encode (Take (Buffer));
   end Wide_Get_UTF_16;

   overriding procedure Put
     (Buffer : in out Buffer_Type; Item : in String) is
   begin
      Store (Buffer, Characters.Conversions.To_Wide_Wide_String (Item));
   end Put;

   overriding procedure Wide_Put
     (Buffer : in out Buffer_Type; Item : in Wide_String) is
   begin
      Store (Buffer, Characters.Conversions.To_Wide_Wide_String (Item));
   end Wide_Put;

   overriding procedure Wide_Wide_Put
     (Buffer : in out Buffer_Type; Item : in Wide_Wide_String) is
   begin
      Store (Buffer, Item);
   end Wide_Wide_Put;

   overriding procedure Put_UTF_8
     (Buffer : in out Buffer_Type; Item : in UTF_Encoding.UTF_8_String) is
   begin
      Store (Buffer, UTF_Encoding.Wide_Wide_Strings.Decode (Item));
   end Put_UTF_8;

   overriding procedure Wide_Put_UTF_16
     (Buffer : in out Buffer_Type; Item : in UTF_Encoding.UTF_16_Wide_String) is
   begin
      Store (Buffer, UTF_Encoding.Wide_Wide_Strings.Decode (Item));
   end Wide_Put_UTF_16;

   overriding procedure New_Line (Buffer : in out Buffer_Type) is
   begin
      Add (Buffer, (1 => Wide_Wide_Character'Val (10)));
      Buffer.In_Line := False;
   end New_Line;

end Ada.Strings.Text_Buffers.Bounded;
