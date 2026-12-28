--  Ada.Strings.Text_Buffers (RM A.4.12)
--
--  The characters are kept as they are, not encoded.  A line ends with one
--  line feed.
--
--  TBD: The aspect Default_Initial_Condition is ignored.

with Ada.Strings.UTF_Encoding;
package Ada.Strings.Text_Buffers is
   pragma Pure;

   type Text_Buffer_Count is range 0 .. 2**31 - 1;

   New_Line_Count : constant Text_Buffer_Count := 1;

   type Root_Buffer_Type is abstract tagged private;

   procedure Put
     (Buffer : in out Root_Buffer_Type; Item : in String) is abstract;
   procedure Wide_Put
     (Buffer : in out Root_Buffer_Type; Item : in Wide_String) is abstract;
   procedure Wide_Wide_Put
     (Buffer : in out Root_Buffer_Type;
      Item   : in Wide_Wide_String) is abstract;
   procedure Put_UTF_8
     (Buffer : in out Root_Buffer_Type;
      Item   : in UTF_Encoding.UTF_8_String) is abstract;
   procedure Wide_Put_UTF_16
     (Buffer : in out Root_Buffer_Type;
      Item   : in UTF_Encoding.UTF_16_Wide_String) is abstract;
   procedure New_Line (Buffer : in out Root_Buffer_Type) is abstract;

   Standard_Indent : constant Text_Buffer_Count := 3;

   function Current_Indent
     (Buffer : Root_Buffer_Type) return Text_Buffer_Count;

   procedure Increase_Indent
     (Buffer : in out Root_Buffer_Type;
      Amount : in Text_Buffer_Count := Standard_Indent)
     with Post'Class =>
       Current_Indent (Buffer) = Current_Indent (Buffer)'Old + Amount;

   procedure Decrease_Indent
     (Buffer : in out Root_Buffer_Type;
      Amount : in Text_Buffer_Count := Standard_Indent)
     with Pre'Class =>
       Current_Indent (Buffer) >= Amount or else raise Constraint_Error,
          Post'Class =>
       Current_Indent (Buffer) = Current_Indent (Buffer)'Old - Amount;

private

   type Root_Buffer_Type is abstract tagged record
      Indent  : Text_Buffer_Count := 0;
      In_Line : Boolean := False;
      --  True if there is a character on the current line
   end record;

end Ada.Strings.Text_Buffers;
