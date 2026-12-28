--  The class-wide precondition of a dispatching call is that of the operation
--  denoted by the call, although it uses the functions that belong to the tag.
--  The postconditions are those of the body.
with Ada.Assertions;
with Ada.Tags;
with Ada.Text_IO; use Ada.Text_IO;
procedure Dispatching_Calls is

   package Tanks is
      type Tank is tagged private;

      function Size (T : Tank) return Natural is (10);
      function Level (T : Tank) return Natural;

      procedure Fill (T : in out Tank; By : Natural; Times : Positive := 1)
        with Pre'Class  => T.Level + By * Times <= T.Size,
             Post'Class => Level (T) = Level (T)'Old + By * Times;

      function Filled (T : Tank; By : Natural) return Tank
        with Pre'Class => By + Level (T) <= Size (T);

      function Can_Pour (From, To : Tank) return Boolean
        with Pre'Class => Level (From) > 0;

      procedure Empty (T : in out Tank)
        with Post => Old_Level (T'Old) >= Level (T);

      function Old_Level (T : Tank'Class) return Natural;
   private
      type Tank is tagged record
         Contents : Natural := 0;
      end record;
   end Tanks;

   package body Tanks is
      function Level (T : Tank) return Natural is (T.Contents);

      procedure Fill (T : in out Tank; By : Natural; Times : Positive := 1) is
      begin
         T.Contents := T.Contents + By * Times;
      end Fill;

      function Filled (T : Tank; By : Natural) return Tank is
        (Contents => T.Contents + By);

      function Can_Pour (From, To : Tank) return Boolean is
        (To.Contents + From.Contents <= 10);

      procedure Empty (T : in out Tank) is
      begin
         T.Contents := 0;
      end Empty;

      function Old_Level (T : Tank'Class) return Natural is
      begin
         Put_Line ("  the tag is that of Large: "
                   & Boolean'Image
                       (Ada.Tags.Expanded_Name (T'Tag)'Length > 28));
         return T.Level;
      end Old_Level;
   end Tanks;

   package Large_Tanks is
      type Large_Tank is new Tanks.Tank with null record;
      overriding function Size (T : Large_Tank) return Natural is (20);

      --  It accepts more than the operation of Tank
      overriding procedure Fill
        (T : in out Large_Tank; By : Natural; Times : Positive := 1)
        with Pre'Class => By = 99;

      overriding function Filled (T : Large_Tank; By : Natural)
        return Large_Tank;
   end Large_Tanks;

   package body Large_Tanks is
      overriding procedure Fill
        (T : in out Large_Tank; By : Natural; Times : Positive := 1) is
      begin
         if By = 13 then
            return;  --  This violates the inherited postcondition
         end if;
         Tanks.Tank (T).Fill (By mod 10, Times);
         Tanks.Tank (T).Fill (By / 10 * 10, Times);
      end Fill;

      overriding function Filled (T : Large_Tank; By : Natural)
        return Large_Tank is
        (Tanks.Filled (Tanks.Tank (T), By) with null record);
   end Large_Tanks;

   function New_Tank (Is_Large : Boolean) return Tanks.Tank'Class is
      T : Tanks.Tank;
      L : Large_Tanks.Large_Tank;
   begin
      if Is_Large then
         return L;
      else
         return T;
      end if;
   end New_Tank;

   procedure Test (Is_Large : Boolean; By : Natural) is
      T : Tanks.Tank'Class := New_Tank (Is_Large);
   begin
      begin
         T.Fill (By);
         Put_Line (Is_Large'Image & By'Image & " gives" & T.Level'Image);
      exception
         when Ada.Assertions.Assertion_Error =>
            Put_Line (Is_Large'Image & By'Image & " fails"
                      & T.Level'Image);
      end;
      begin
         Put_Line (" Filled" & Tanks.Level (Tanks.Filled (T, By))'Image);
      exception
         when Ada.Assertions.Assertion_Error =>
            Put_Line (" Filled fails");
      end;
      Tanks.Empty (T);
   end Test;

   procedure Test_Specific (By : Natural) is
      T : Large_Tanks.Large_Tank;
   begin
      T.Fill (By);
      Put_Line ("Large" & By'Image & " gives" & T.Level'Image);
   exception
      when Ada.Assertions.Assertion_Error =>
         Put_Line ("Large" & By'Image & " fails");
   end Test_Specific;

   procedure Test_Class (T : in out Tanks.Tank'Class) is
   begin
      Tanks.Fill (Times => 2, T => T, By => 3);
      Put_Line ("named" & T.Level'Image);
      Tanks.Fill (T, Times => 7, By => 1);
      Put_Line ("named" & T.Level'Image);
      T.Fill (1, Times => 8);
      Put_Line ("named" & T.Level'Image);
   exception
      when Ada.Assertions.Assertion_Error =>
         Put_Line ("named fails");
   end Test_Class;

   procedure Test_Two (X, Y : Tanks.Tank'Class) is
   begin
      Put_Line ("two operands " & Boolean'Image (Tanks.Can_Pour (X, Y)));
   exception
      when Ada.Assertions.Assertion_Error =>
         Put_Line ("two operands fail");
   end Test_Two;

   T : Tanks.Tank;
   L : Large_Tanks.Large_Tank;
begin
   Test (False, 4);
   Test (False, 11);
   Test (True, 11);
   Test (True, 13);
   Test (True, 21);
   Test (True, 99);
   Test_Specific (13);
   Test_Specific (21);
   Test_Specific (99);
   Test_Class (T);
   Test_Class (L);
   Test_Two (T, T);
   T.Empty;
   Test_Two (T, T);
end Dispatching_Calls;
