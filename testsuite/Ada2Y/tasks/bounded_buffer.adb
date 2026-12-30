--  The discriminant of a protected type in its private part
with Ada.Text_IO; use Ada.Text_IO;
procedure Bounded_Buffer is
   type Store is array (Positive range <>) of Integer;
   type Pair (Size : Natural) is record
      Name : String (1 .. Size);
   end record;

   package Interfaces is
      type Buffer_Interface is synchronized interface;
      procedure Put_Item (B : in out Buffer_Interface; Item : Integer)
        is abstract;
   end Interfaces;

   protected type Buffer (Capacity : Positive; Start : Integer) is
     new Interfaces.Buffer_Interface with
      overriding entry Put_Item (Item : Integer);
      entry Get_Item (Item : out Integer);
      function Room return Natural;
      function Image return String;
   private
      Data, Copy : Store (1 .. Capacity) := (others => Start);
      Plain      : Store (Capacity .. 10);
      Label      : Pair (Capacity) := (Capacity, (1 .. Capacity => '*'));
      Free       : Integer range 0 .. Integer'Last := Capacity;
      Next       : Positive := 1;
   end Buffer;

   protected body Buffer is
      entry Put_Item (Item : Integer) when Free > 0 is
      begin
         Copy (Next) := Data (Next);
         Data (Next) := Item;
         Next := Next mod Capacity + 1;
         Free := Free - 1;
      end Put_Item;

      entry Get_Item (Item : out Integer) when Free < Capacity is
      begin
         Item := Data ((Next + Free - 1) mod Capacity + 1);
         Free := Free + 1;
      end Get_Item;

      function Room return Natural is (Free);

      function Image return String is
        (Integer'Image (Data'Length) & Copy'Last'Image & Copy (1)'Image
         & Plain'First'Image & Plain'Last'Image & " " & Label.Name);
   end Buffer;

   Small : Buffer (3, 7);
   Large : Buffer (Capacity => 5, Start => -1);
   Item  : Integer;
begin
   for I in 1 .. 3 loop
      Small.Put_Item (I * 11);
   end loop;
   select
      Small.Put_Item (4);
   else
      Put_Line ("full");
   end select;
   Small.Get_Item (Item);
   Put_Line (Item'Image & Small.Room'Image & Small.Image);
   Small.Put_Item (44);
   for I in 1 .. 3 loop
      Small.Get_Item (Item);
      Put (Item'Image);
   end loop;
   New_Line;
   Put_Line (Large.Room'Image & Large.Image);
end Bounded_Buffer;
