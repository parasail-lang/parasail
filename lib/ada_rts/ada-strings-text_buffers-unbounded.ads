--  Ada.Strings.Text_Buffers.Unbounded (RM A.4.12)

with Ada.Strings.Wide_Wide_Unbounded;
package Ada.Strings.Text_Buffers.Unbounded
  with Nonblocking, Global => in out synchronized
is
   pragma Preelaborate;

   type Buffer_Type is new Root_Buffer_Type with private;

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

   type Buffer_Type is new Root_Buffer_Type with record
      Data : Wide_Wide_Unbounded.Unbounded_Wide_Wide_String;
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

end Ada.Strings.Text_Buffers.Unbounded;
