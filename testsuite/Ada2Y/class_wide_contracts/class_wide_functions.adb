--  Class-wide functions and abstract functions in class-wide contracts,
--  and parameters of an abstract type for class-wide ones

with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Class_Wide_Functions is

   package Plants is
      type Plant is abstract tagged record
         Height : Integer := 1;
      end record;
      function Limit (P : Plant) return Integer is abstract;
      function Has_Room (P : Plant'Class) return Boolean is
        (P.Height <= P.Limit);

      --  A class-wide function in contracts that are inherited
      procedure Grow (P : in out Plant; By : Integer) is abstract
        with Pre'Class => Has_Room (P), Post'Class => Has_Room (P);

      procedure Water (P : in out Plant)
        with Post'Class => Has_Room (P);
   end Plants;

   package body Plants is
      procedure Water (P : in out Plant) is
      begin
         P.Height := P.Height + 1;
      end Water;
   end Plants;

   package Trees is
      type Tree is abstract new Plants.Plant with null record;
      procedure Grow (P : in out Tree; By : Integer);
      procedure Show (P : Tree);
   end Trees;

   package body Trees is
      procedure Grow (P : in out Tree; By : Integer) is
      begin
         P.Height := P.Height + By;
      end Grow;

      procedure Show (P : Tree) is
      begin
         --  P is of an abstract type
         Put_Line ("Height" & P.Height'Image & ", has room: "
                   & Plants.Has_Room (P)'Image);
      end Show;
   end Trees;

   package Fruit_Trees is
      type Apple is new Trees.Tree with null record;
      function Limit (P : Apple) return Integer is (4);
      type Pear is new Trees.Tree with null record;
      function Limit (P : Pear) return Integer is (6);
   end Fruit_Trees;

   procedure Test (P : in out Trees.Tree'Class) is
   begin
      for I in 1 .. 4 loop
         P.Show;
         if I mod 2 = 1 then
            Put_Line ("Grow");
            P.Grow (2);
         else
            Put_Line ("Water");
            P.Water;
         end if;
      end loop;
      P.Show;
   exception
      when Assertion_Error =>
         Put_Line ("Assertion_Error");
         P.Show;
   end Test;

   A : Fruit_Trees.Apple;
   P : Fruit_Trees.Pear;
begin
   Test (A);
   Test (P);
end Class_Wide_Functions;
