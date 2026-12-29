--  The attribute Definite (RM 12.5.1 (22..25))
with Ada.Text_IO; use Ada.Text_IO;

procedure Definite is

   generic
      type Item (<>) is private;
   package Inner is
      function Is_Definite return Boolean is (Item'Definite);
   end Inner;

   generic
      Name : String;
      type Item (<>) is private;
   procedure Show;

   procedure Show is
      package Nested is new Inner (Item);
   begin
      Put_Line (Name & ": " & Item'Definite'Image & " "
                & Nested.Is_Definite'Image);
   end Show;

   type With_Default (N : Integer := 0) is null record;
   type No_Default (N : Integer) is null record;
   subtype Constrained is No_Default (3);
   subtype Text is String (1 .. 10);
   type Root is tagged null record;
   subtype Wide is Root'Class;
   type Matrix is array (1 .. 2, 1 .. 3) of Integer;
   type Open_Matrix is
     array (Integer range <>, Integer range <>) of Integer;
   type Color is (Red, Green);
   type Pointer is access String;

   procedure Show_1 is new Show ("Integer", Integer);
   procedure Show_2 is new Show ("Color", Color);
   procedure Show_3 is new Show ("Pointer", Pointer);
   procedure Show_4 is new Show ("String", String);
   procedure Show_5 is new Show ("Text", Text);
   procedure Show_6 is new Show ("Matrix", Matrix);
   procedure Show_7 is new Show ("Open_Matrix", Open_Matrix);
   procedure Show_8 is new Show ("With_Default", With_Default);
   procedure Show_9 is new Show ("No_Default", No_Default);
   procedure Show_10 is new Show ("Constrained", Constrained);
   procedure Show_11 is new Show ("Root", Root);
   procedure Show_12 is new Show ("Root'Class", Root'Class);
   procedure Show_13 is new Show ("Wide", Wide);

begin
   Show_1; Show_2; Show_3; Show_4; Show_5; Show_6; Show_7;
   Show_8; Show_9; Show_10; Show_11; Show_12; Show_13;
end Definite;
