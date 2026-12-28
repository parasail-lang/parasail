--  Ada.Strings.Text_Buffers (RM A.4.12)

with Ada.Strings.UTF_Encoding.Wide_Wide_Strings;
package body Ada.Strings.Text_Buffers is

   function Current_Indent
     (Buffer : Root_Buffer_Type) return Text_Buffer_Count is (Buffer.Indent);

   procedure Increase_Indent
     (Buffer : in out Root_Buffer_Type;
      Amount : in Text_Buffer_Count := Standard_Indent) is
   begin
      Buffer.Indent := Buffer.Indent + Amount;
   end Increase_Indent;

   procedure Decrease_Indent
     (Buffer : in out Root_Buffer_Type;
      Amount : in Text_Buffer_Count := Standard_Indent) is
   begin
      Buffer.Indent := Buffer.Indent - Amount;
   end Decrease_Indent;

   procedure Store
     (Buffer : in out Image_Buffer; Item : in Univ_String;
      Length : in Natural) is
   --  Add Item, after the indentation if it starts a line
   begin
      if Length > 0 then
         if not Buffer.In_Line and then Buffer.Indent > 0 then
            Buffer.Text := Buffer.Text & Standard."to_univ"
              (String'(1 .. Natural (Buffer.Indent) => ' '));
         end if;
         Buffer.In_Line := True;
         Buffer.Text := Buffer.Text & Item;
      end if;
   end Store;

   overriding procedure Put
     (Buffer : in out Image_Buffer; Item : in String) is
   begin
      Store (Buffer, Standard."to_univ" (Item), Item'Length);
   end Put;

   overriding procedure Wide_Put
     (Buffer : in out Image_Buffer; Item : in Wide_String) is
   begin
      Store (Buffer, Standard."to_univ" (Item), Item'Length);
   end Wide_Put;

   overriding procedure Wide_Wide_Put
     (Buffer : in out Image_Buffer; Item : in Wide_Wide_String) is
   begin
      Store (Buffer, Standard."to_univ" (Item), Item'Length);
   end Wide_Wide_Put;

   overriding procedure Put_UTF_8
     (Buffer : in out Image_Buffer; Item : in UTF_Encoding.UTF_8_String) is
   begin
      Wide_Wide_Put (Buffer, UTF_Encoding.Wide_Wide_Strings.Decode (Item));
   end Put_UTF_8;

   overriding procedure Wide_Put_UTF_16
     (Buffer : in out Image_Buffer;
      Item   : in UTF_Encoding.UTF_16_Wide_String) is
   begin
      Wide_Wide_Put (Buffer, UTF_Encoding.Wide_Wide_Strings.Decode (Item));
   end Wide_Put_UTF_16;

   overriding procedure New_Line (Buffer : in out Image_Buffer) is
   begin
      Buffer.Text := Buffer.Text
        & Standard."to_univ" (String'(1 => Character'Val (10)));
      Buffer.In_Line := False;
   end New_Line;

end Ada.Strings.Text_Buffers;
