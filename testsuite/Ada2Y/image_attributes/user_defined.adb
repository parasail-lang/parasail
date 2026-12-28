--  Specified Put_Image, and calls of T'Put_Image

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Strings.Text_Buffers.Unbounded; use Ada.Strings.Text_Buffers;
procedure User_Defined is

   package Things is
      type Id is record
         Code : Integer := 1;
      end record with Put_Image => Put_Id;
      procedure Put_Id (Buffer : in out Root_Buffer_Type'Class; Arg : Id);

      type Grams is range -1000 .. 1000;
      procedure Put_Grams
        (Buffer : in out Root_Buffer_Type'Class; Arg : Grams'Base);
      for Grams'Put_Image use Put_Grams;

      type Mood is (Good, Bad) with Put_Image => Put_Mood;
      procedure Put_Mood (Buffer : in out Root_Buffer_Type'Class; Arg : Mood);

      --  The aspect is given in the private part, before the procedure
      type Secret is private;
      function Make (Value : Integer) return Secret;
   private
      type Secret is record
         Value : Integer := 0;
      end record with Put_Image => Put_Secret;
      procedure Put_Secret
        (Buffer : in out Root_Buffer_Type'Class; Arg : Secret);
   end Things;

   package body Things is
      procedure Put_Id (Buffer : in out Root_Buffer_Type'Class; Arg : Id) is
      begin
         Buffer.Put ("<");
         Integer'Put_Image (Buffer, Arg.Code);
         Buffer.Put (">");
      end Put_Id;

      procedure Put_Grams
        (Buffer : in out Root_Buffer_Type'Class; Arg : Grams'Base) is
      begin
         Buffer.Put (Integer (Arg)'Image & "g");
      end Put_Grams;

      procedure Put_Mood
        (Buffer : in out Root_Buffer_Type'Class; Arg : Mood) is
      begin
         Buffer.Put (case Arg is when Good => ":-)", when Bad => ":-(");
      end Put_Mood;

      function Make (Value : Integer) return Secret is ((Value => Value));

      procedure Put_Secret
        (Buffer : in out Root_Buffer_Type'Class; Arg : Secret) is
      begin
         Buffer.Put ("***");
      end Put_Secret;
   end Things;
   use Things;

   type Rec is record
      Name   : Id;
      Weight : Grams := 5;
      Hidden : Secret;
      Feels  : Mood := Bad;
   end record;
   type Ids is array (Grams range <>) of Id;
   type New_Id is new Id;

   generic
      type Item is private;
   function Bracketed (X : Item) return String;
   function Bracketed (X : Item) return String is ("{" & X'Image & "}");

   function Image_Of is new Bracketed (Id);
   function Image_Of is new Bracketed (Integer);
   function Image_Of is new Bracketed (Rec);

   I : Id;
   R : Rec;
   A : Ids (1 .. 2);
   N : New_Id := (Code => 6);
   Buffer : Ada.Strings.Text_Buffers.Unbounded.Buffer_Type;
begin
   Put_Line (I'Image);
   Put_Line (Id'Image ((Code => 8)));
   Put_Line (Good'Image & Mood'Image (Bad) & Grams'Image (3));
   Put_Line (Make (3)'Image);
   Put_Line (R'Image);
   Put_Line (A'Image);
   Put_Line (N'Image);
   Put_Line (Image_Of (I) & Image_Of (42) & Image_Of (R));

   Id'Put_Image (Buffer, I);
   New_Id'Put_Image (Buffer, (Code => 5));
   Rec'Put_Image (Buffer, R);
   Ids'Put_Image (Buffer, (2 => (Code => 3)));
   Boolean'Put_Image (Buffer, False);
   Put_Line (Buffer.Get);

   Buffer.Increase_Indent;
   Buffer.New_Line;
   Grams'Put_Image (Buffer, -7);
   Put_Line (Buffer.Get);
end User_Defined;
