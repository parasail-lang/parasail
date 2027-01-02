--  Ada.Strings.Text_Buffers.Bounded (RM A.4.12)
--
--  The aspect Default_Initial_Condition is left out on purpose: it can never
--  be False, and would cost a call for each buffer.

package Ada.Strings.Text_Buffers.Bounded
  with Nonblocking, Global => null
is
   pragma Pure;

   type Buffer_Type (Max_Characters : Text_Buffer_Count) is
     new Root_Buffer_Type with private;

   function Text_Truncated (Buffer : in Buffer_Type) return Boolean;

   function Get (Buffer : in out Buffer_Type) return String
     with Post'Class =>
       Get'Result'First = 1 and then Current_Indent (Buffer) = 0;
   function Wide_Get (Buffer : in out Buffer_Type) return Wide_String
     with Post'Class =>
       Wide_Get'Result'First = 1 and then Current_Indent (Buffer) = 0;
   function Wide_Wide_Get (Buffer : in out Buffer_Type) return Wide_Wide_String
     with Post'Class =>
       Wide_Wide_Get'Result'First = 1 and then Current_Indent (Buffer) = 0;
   function Get_UTF_8 (Buffer : in out Buffer_Type) return UTF_Encoding.UTF_8_String
     with Post'Class =>
       Get_UTF_8'Result'First = 1 and then Current_Indent (Buffer) = 0;
   function Wide_Get_UTF_16 (Buffer : in out Buffer_Type) return UTF_Encoding.UTF_16_Wide_String
     with Post'Class =>
       Wide_Get_UTF_16'Result'First = 1 and then Current_Indent (Buffer) = 0;

private

   type Character_Array is
     array (Text_Buffer_Count range <>) of Wide_Wide_Character;

   type Buffer_Type (Max_Characters : Text_Buffer_Count) is
     new Root_Buffer_Type with
   record
      Length    : Text_Buffer_Count := 0;
      Truncated : Boolean := False;
      Data      : Character_Array (1 .. Max_Characters);
   end record;

   overriding procedure Put
     (Buffer : in out Buffer_Type; Item : in String);
   overriding procedure Wide_Put
     (Buffer : in out Buffer_Type; Item : in Wide_String);
   overriding procedure Wide_Wide_Put
     (Buffer : in out Buffer_Type; Item : in Wide_Wide_String);
   overriding procedure Put_UTF_8
     (Buffer : in out Buffer_Type; Item : in UTF_Encoding.UTF_8_String);
   overriding procedure Wide_Put_UTF_16
     (Buffer : in out Buffer_Type; Item : in UTF_Encoding.UTF_16_Wide_String);
   overriding procedure New_Line (Buffer : in out Buffer_Type);

end Ada.Strings.Text_Buffers.Bounded;
