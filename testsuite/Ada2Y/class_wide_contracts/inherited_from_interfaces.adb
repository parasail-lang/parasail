--  Contracts of operations that are inherited from interfaces, and from more
--  than one ancestor
with Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Inherited_From_Interfaces is
   package Devices is
      type Device is limited interface;
      function Capacity (D : Device) return Natural is abstract;
      function Used (D : Device) return Natural is abstract;
      procedure Store (D : in out Device; N : Natural) is abstract
        with Pre'Class  => Used (D) + N <= Capacity (D),
             Post'Class => Used (D) = Used (D)'Old + N;

      type Careful is limited interface;
      procedure Store (D : in out Careful; N : Natural) is abstract
        with Pre'Class => N = 77, Post'Class => N /= 3;
   end Devices;

   package Disks is
      type Disk is limited new Devices.Device with record
         Level : Natural := 0;
         Lost  : Natural := 0;
      end record;
      overriding function Capacity (D : Disk) return Natural is (10);
      overriding function Used (D : Disk) return Natural is (D.Level);
      overriding procedure Store (D : in out Disk; N : Natural);

      type Large_Disk is limited new Disk and Devices.Careful with null record;
      overriding function Capacity (D : Large_Disk) return Natural is (20);
      overriding procedure Store (D : in out Large_Disk; N : Natural);
   end Disks;

   package body Disks is
      overriding procedure Store (D : in out Disk; N : Natural) is
      begin
         D.Level := D.Level + N - D.Lost;
      end Store;

      overriding procedure Store (D : in out Large_Disk; N : Natural) is
      begin
         D.Level := D.Level + N - D.Lost;
      end Store;
   end Disks;

   procedure Test_Disk (N, Lost : Natural) is
      D : Disks.Disk;
   begin
      D.Lost := Lost;
      D.Store (N);
      D.Store (N);
      Put_Line ("disk" & D.Level'Image);
   exception
      when Ada.Assertions.Assertion_Error =>
         Put_Line ("disk" & N'Image & Lost'Image & " fails at"
                   & D.Level'Image);
   end Test_Disk;

   procedure Test_Large (N, Lost : Natural) is
      D : Disks.Large_Disk;
   begin
      D.Lost := Lost;
      D.Store (N);
      D.Store (N);
      Put_Line ("large disk" & D.Level'Image);
   exception
      when Ada.Assertions.Assertion_Error =>
         Put_Line ("large disk" & N'Image & Lost'Image & " fails at"
                   & D.Level'Image);
   end Test_Large;
begin
   Test_Disk (5, 0);
   Test_Disk (6, 0);
   Test_Disk (4, 1);
   Test_Large (5, 0);
   Test_Large (10, 0);
   Test_Large (11, 0);
   Test_Large (77, 0);
   Test_Large (3, 0);
end Inherited_From_Interfaces;
