--  Dispatching calls of abstract operations with class-wide contracts
with Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Dispatching_To_Interfaces is
   package Stacks is
      type Stack is interface;
      function Depth (S : Stack) return Natural is abstract;
      function Top (S : Stack) return Integer is abstract
        with Pre'Class => S.Depth > 0;
      procedure Push (S : in out Stack; Item : Integer) is abstract
        with Pre'Class  => Item /= 0,
             Post'Class => S.Depth = S.Depth'Old + 1 and then S.Top = Item;
      procedure Pop (S : in out Stack) is abstract
        with Pre'Class  => Depth (S) > 0,
             Post'Class => Depth (S) = Depth (S)'Old - 1;
   end Stacks;

   generic
      Limit : Positive;
   package Bounded is
      type Items is array (1 .. Limit) of Integer;
      type Bounded_Stack is new Stacks.Stack with record
         Count : Natural := 0;
         Data  : Items := (others => 0);
      end record;
      overriding function Depth (S : Bounded_Stack) return Natural is
        (S.Count);
      overriding function Top (S : Bounded_Stack) return Integer is
        (if S.Count = 0 then -1 else S.Data (S.Count));
      --  It also accepts 0
      overriding procedure Push (S : in out Bounded_Stack; Item : Integer)
        with Pre       => S.Count < Limit,
             Pre'Class => Item = 0;
      overriding procedure Pop (S : in out Bounded_Stack);
   end Bounded;

   package body Bounded is
      overriding procedure Push (S : in out Bounded_Stack; Item : Integer) is
      begin
         S.Count := S.Count + 1;
         S.Data (S.Count) := (if Item = 666 then 0 else Item);
      end Push;

      overriding procedure Pop (S : in out Bounded_Stack) is
      begin
         S.Count := Integer'Max (S.Count, 1) - 1;
      end Pop;
   end Bounded;

   package Small is new Bounded (Limit => 2);

   procedure Try (S : in out Stacks.Stack'Class; Item : Integer) is
   begin
      S.Push (Item);
      Put_Line ("pushed" & S.Top'Image);
   exception
      when Ada.Assertions.Assertion_Error =>
         Put_Line ("push fails" & Item'Image & S.Depth'Image);
   end Try;

   procedure Clear (S : in out Stacks.Stack'Class) is
   begin
      loop
         S.Pop;
         Put_Line ("popped");
      end loop;
   exception
      when Ada.Assertions.Assertion_Error =>
         Put_Line ("pop fails" & S.Depth'Image);
   end Clear;

   S : Small.Bounded_Stack;
begin
   Try (S, 0);
   Try (S, 1);
   Try (S, 2);
   Try (S, 3);
   Clear (S);
   Try (S, 666);
   Clear (S);
   S.Push (0);
   Put_Line (S.Top'Image);
   S.Pop;
   Put_Line (Integer'Image (S.Top));
exception
   when Ada.Assertions.Assertion_Error =>
      Put_Line ("no top");
end Dispatching_To_Interfaces;
