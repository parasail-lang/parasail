--  Ada.Strings.Text_Buffers and Ada.Strings.UTF_Encoding

with Ada.Strings.Text_Buffers.Bounded;
with Ada.Strings.Text_Buffers.Unbounded;
with Ada.Strings.UTF_Encoding.Conversions;
with Ada.Strings.UTF_Encoding.Strings;
with Ada.Strings.UTF_Encoding.Wide_Strings;
with Ada.Strings.UTF_Encoding.Wide_Wide_Strings;
with Ada.Text_IO; use Ada.Text_IO;
procedure Buffers is
   use Ada.Strings.UTF_Encoding;
   package Buffers renames Ada.Strings.Text_Buffers;

   procedure Show (Title : String; Bytes : String) is
   begin
      Put (Title & ":");
      for C of Bytes loop
         Put (Integer'Image (Character'Pos (C)));
      end loop;
      New_Line;
   end Show;

   procedure Try (Title : String; Item : String; Scheme : Encoding_Scheme) is
   begin
      Put (Title & ":");
      for C of Wide_Strings.Decode (Item, Scheme) loop
         Put (Integer'Image (Wide_Character'Pos (C)));
      end loop;
      New_Line;
   exception
      when Encoding_Error => Put_Line (" Encoding_Error");
   end Try;

   procedure Fill (Buffer : in out Buffers.Root_Buffer_Type'Class) is
   begin
      Buffer.Put ("begin");
      Buffer.New_Line;
      Buffer.Increase_Indent;
      Buffer.Wide_Put ("null");
      Buffer.Wide_Wide_Put (";");
      Buffer.New_Line;
      Buffer.New_Line;
      Buffer.Decrease_Indent;
      Buffer.Put ("end;");
   end Fill;

   Sample : constant Wide_Wide_String :=
     (Wide_Wide_Character'Val (16#41#), Wide_Wide_Character'Val (16#E9#),
      Wide_Wide_Character'Val (16#20AC#), Wide_Wide_Character'Val (16#1F600#));
   U : Buffers.Unbounded.Buffer_Type;
   B : Buffers.Bounded.Buffer_Type (12);
begin
   Fill (U);
   Put_Line (U.Get);
   Fill (B);
   Put_Line (B.Text_Truncated'Image);
   Put_Line (B.Get);
   U.Wide_Wide_Put (Sample);
   Show ("UTF-8", U.Get_UTF_8);
   for Scheme in Encoding_Scheme loop
      Show (Scheme'Image,
            Wide_Wide_Strings.Encode (Sample, Scheme, Output_BOM => True));
      Put_Line (Encoding (Wide_Wide_Strings.Encode (Sample, Scheme, True))'Image);
      if Wide_Wide_Strings.Decode
        (Wide_Wide_Strings.Encode (Sample, Scheme, True), Scheme) /= Sample
      then
         Put_Line ("Decode failed");
      end if;
   end loop;
   Show ("Convert", Conversions.Convert
     (Wide_Wide_Strings.Encode (Sample, UTF_16LE), UTF_16LE, UTF_16BE));
   Show ("Strings", Strings.Encode ("a" & Character'Val (255)));
   Try ("euro", Character'Val (16#E2#) & Character'Val (16#82#)
          & Character'Val (16#AC#), UTF_8);
   Try ("cut", Character'Val (16#E2#) & Character'Val (16#82#), UTF_8);
   Try ("bad", "a" & Character'Val (16#80#), UTF_8);
   Try ("too big", Wide_Wide_Strings.Encode (Sample), UTF_8);
   Try ("odd", "abc", UTF_16BE);
   Try ("other mark", BOM_16LE & "ab", UTF_16BE);
   Try ("empty", "", UTF_16LE);
end Buffers;
