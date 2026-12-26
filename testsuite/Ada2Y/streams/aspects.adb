--  Stream attributes given by aspects, which name subprograms that are
--  declared later

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Text_IO.Text_Streams;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Streams;
procedure Aspects is
   package P is
      type Small is range 0 .. 100 with Stream_Size => 32, Size => 16;
      type R is record N : Integer := 0; end record
        with Write => Put_R, Read => Get_R;
      procedure Put_R (S : not null access Ada.Streams.Root_Stream_Type'Class; X : R);
      procedure Get_R (S : not null access Ada.Streams.Root_Stream_Type'Class; X : out R);
   end P;
   package body P is
      procedure Put_R (S : not null access Ada.Streams.Root_Stream_Type'Class; X : R) is
      begin String'Output (S, X.N'Image); end Put_R;
      procedure Get_R (S : not null access Ada.Streams.Root_Stream_Type'Class; X : out R) is
      begin X.N := Integer'Value (String'Input (S)); end Get_R;
   end P;
   type Ua is array (1 .. 3) of Unbounded_String;
   type Sa is array (1 .. 2) of String (1 .. 4);
   A : constant Ua := (To_Unbounded_String ("cat"), To_Unbounded_String ("testing"), To_Unbounded_String ("ACVC"));
   B : Ua := (others => Null_Unbounded_String);
   C : Sa := ("abcd", "wxyz");
   F : File_Type;
   X : P.R := (N => 42); Y : P.R;
begin
   Put_Line (P.Small'Stream_Size'Image & P.Small'Size'Image);
   Create (F, Out_File, "aspects.tmp");
   for I in A'Range loop Unbounded_String'Write (Text_Streams.Stream (F), A (I)); end loop;
   Sa'Output (Text_Streams.Stream (F), C);
   Ua'Output (Text_Streams.Stream (F), A);
   P.R'Write (Text_Streams.Stream (F), X);
   Reset (F, In_File);
   for I in A'Range loop Unbounded_String'Read (Text_Streams.Stream (F), B (I)); end loop;
   Put_Line (Boolean'Image (A = B) & " " & To_String (B (2)));
   C := Sa'Input (Text_Streams.Stream (F)); Put_Line (C (2));
   B := (others => Null_Unbounded_String);
   B := Ua'Input (Text_Streams.Stream (F)); Put_Line (Boolean'Image (A = B));
   P.R'Read (Text_Streams.Stream (F), Y); Put_Line (Y.N'Image);
   Delete (F);
end Aspects;
