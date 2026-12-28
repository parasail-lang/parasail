with Ada.Strings.Text_Buffers;
procedure Profiles is
   package Buffers renames Ada.Strings.Text_Buffers;

   type Good is range 1 .. 10;
   procedure Put_Good
     (Buffer : in out Buffers.Root_Buffer_Type'Class; Arg : Good'Base) is null;
   for Good'Put_Image use Put_Good;

   type Mode_Out is null record;
   procedure Put_1
     (Buffer : in out Buffers.Root_Buffer_Type'Class;
      Arg    : in out Mode_Out) is null;
   for Mode_Out'Put_Image use Put_1;            -- mode "in out"

   type Mode_In is null record;
   procedure Put_2
     (Buffer : Buffers.Root_Buffer_Type'Class; Arg : Mode_In) is null;
   for Mode_In'Put_Image use Put_2;             -- mode "in"

   type Func is null record;
   function Put_3
     (Buffer : in out Buffers.Root_Buffer_Type'Class; Arg : Func)
     return Boolean is (True);
   for Func'Put_Image use Put_3;                -- a function

   package Interfaces is
      type Printable is interface
        with Put_Image => Put_4;                -- interface type
      procedure Put_4
        (Buffer : in out Buffers.Root_Buffer_Type'Class;
         Arg    : Printable) is null;
   end Interfaces;

   Rate : constant := 2.5;
   S    : constant String := Rate'Image;        -- universal real
begin
   null;
end Profiles;
