------------------------------------------------------------------------------
--                              P A R A S A I L                             --
--                                                                          --
--                     Copyright (C) 2012-2026, AdaCore                     --
--                                                                          --
-- This is free software;  you can redistribute it  and/or modify it  under --
-- terms of the  GNU General Public License as published  by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  This software is distributed in the hope  that it will be useful, --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE.                            --
--                                                                          --
-- As a special exception under Section 7 of GPL version 3, you are granted --
-- additional permissions described in the GCC Runtime Library Exception,   --
-- version 3.1, as published by the Free Software Foundation. See           --
-- documentation/COPYING3 and documentation/GCC_RUNTIME3_1 for details.     --
--                                                                          --
-- In particular,  you can freely  distribute your programs  built with     --
-- the ParaSail, Sparkel, Javallel, or Parython compiler, including any     --
-- required library run-time units written in Ada or in any of the above    --
-- languages, using any licensing terms  of your choosing.                  --
--                                                                          --
-- The ParaSail language and implementation were originally developed by    --
-- S. Tucker Taft.                                                          --
------------------------------------------------------------------------------

with Ada.Containers.Hashed_Maps;
with Ada.Unchecked_Deallocation;
with System.Storage_Elements;

with PSC.Interpreter.Tasking;

package body PSC.Interpreter.Elaborations is

   type Node;
   type Node_Ptr is access Node;
   type Node is record
      Routine : Routine_RW_Ptr;
      Frame   : Word_Ptr;
      Server  : Thread_Server_Index;
      Serial  : Serial_Number;
      Older   : Node_Ptr;
      Newer   : Node_Ptr;
      --  Others for the same routine
      Below   : Node_Ptr;
      --  The one before this for the same server
   end record;

   procedure Free is new Ada.Unchecked_Deallocation (Node, Node_Ptr);

   Tops : array (Thread_Server_Index) of Node_Ptr;
   --  The last elaboration of each server.  Each server uses its own element
   --  only.

   Several_Object : aliased Word_Type := 0;
   Several_Frames : constant Word_Ptr := Several_Object'Unchecked_Access;

   type Key is record
      Routine : Routine_RW_Ptr;
      Frame   : Word_Ptr;
      --  This is null in the key for the last elaboration of the routine
   end record;

   function Hash (Item : Key) return Ada.Containers.Hash_Type;

   function Hash (Item : Key) return Ada.Containers.Hash_Type is
      use System.Storage_Elements;
      use type Ada.Containers.Hash_Type;
      function To_Hash (Address : Integer_Address)
        return Ada.Containers.Hash_Type is
        (Ada.Containers.Hash_Type
           ((Address / 8) mod Integer_Address (2 ** 31 - 1)));
   begin
      return To_Hash (To_Integer (Item.Routine.all'Address)) * 31
        + (if Item.Frame = null then 0
           else To_Hash (To_Integer (Item.Frame.all'Address)));
   end Hash;

   package Node_Maps is new Ada.Containers.Hashed_Maps
     (Key, Node_Ptr, Hash, "=");

   protected Table is
      procedure Add (Item : Node_Ptr);
      procedure Remove (Item : Node_Ptr);
      function Find_In_Chain
        (Routine : Routine_RW_Ptr; Local_Area : Word_Ptr) return Elaboration;
      --  Look at the given local area and those that enclose it
      function Find_Last
        (Routine : Routine_RW_Ptr;
         Server  : Thread_Server_Index;
         After   : Serial_Number := 0;
         Before  : Serial_Number := Serial_Number'Last) return Elaboration;
      --  Return the last one of the server with a number greater than After,
      --  and not greater than Before
      function Find_Any (Routine : Routine_RW_Ptr) return Elaboration;
   private
      Nodes : Node_Maps.Map;
   end Table;

   protected body Table is
      procedure Add (Item : Node_Ptr) is
         Last : Node_Maps.Cursor := Nodes.Find ((Item.Routine, null));
      begin
         Serial_Counter := Serial_Counter + 1;
         Item.Serial := Serial_Counter;
         if Node_Maps.Has_Element (Last) then
            Item.Older := Node_Maps.Element (Last);
            Item.Older.Newer := Item;
            Nodes.Replace_Element (Last, Item);
            Item.Routine.Enclosing_Frame := Several_Frames;
         else
            Nodes.Insert ((Item.Routine, null), Item);
            Item.Routine.Enclosing_Frame := Item.Frame;
         end if;
         Nodes.Include ((Item.Routine, Item.Frame), Item);
      end Add;

      procedure Remove (Item : Node_Ptr) is
         Last : Node_Maps.Cursor := Nodes.Find ((Item.Routine, null));
         Only : Node_Ptr;
      begin
         Nodes.Exclude ((Item.Routine, Item.Frame));
         if Item.Older /= null then
            Item.Older.Newer := Item.Newer;
         end if;
         if Item.Newer /= null then
            Item.Newer.Older := Item.Older;
         elsif Item.Older /= null then
            Nodes.Replace_Element (Last, Item.Older);
         else
            Nodes.Delete (Last);
            Item.Routine.Enclosing_Frame := null;
            return;
         end if;
         Only := Nodes.Element ((Item.Routine, null));
         if Only.Older = null then
            Item.Routine.Enclosing_Frame := Only.Frame;
         end if;
      end Remove;

      function Find_In_Chain
        (Routine : Routine_RW_Ptr; Local_Area : Word_Ptr) return Elaboration
      is
         Area : Word_Ptr := Local_Area;
         Next : Word_Type;
         Pos  : Node_Maps.Cursor;
      begin
         while Area /= null loop
            Next := Fetch_Word (Area, 0);
            exit when Next = Type_Indicator;
            --  This is not a local area, but a type descriptor
            Pos := Nodes.Find ((Routine, Area));
            if Node_Maps.Has_Element (Pos) then
               return (Area, Node_Maps.Element (Pos).Serial);
            end if;
            exit when Next = 0;
            Area := Word_To_Word_Ptr (Next);
         end loop;
         return No_Elaboration;
      end Find_In_Chain;

      function Find_Last
        (Routine : Routine_RW_Ptr;
         Server  : Thread_Server_Index;
         After   : Serial_Number := 0;
         Before  : Serial_Number := Serial_Number'Last) return Elaboration
      is
         Pos  : constant Node_Maps.Cursor := Nodes.Find ((Routine, null));
         Item : Node_Ptr :=
           (if Node_Maps.Has_Element (Pos) then Node_Maps.Element (Pos)
            else null);
      begin
         while Item /= null and then Item.Serial > After loop
            if Item.Server = Server and then Item.Serial <= Before then
               return (Item.Frame, Item.Serial);
            end if;
            Item := Item.Older;
         end loop;
         return No_Elaboration;
      end Find_Last;

      function Find_Any (Routine : Routine_RW_Ptr) return Elaboration is
         Pos : constant Node_Maps.Cursor := Nodes.Find ((Routine, null));
      begin
         if Node_Maps.Has_Element (Pos) then
            return (Node_Maps.Element (Pos).Frame,
                    Node_Maps.Element (Pos).Serial);
         else
            return No_Elaboration;
         end if;
      end Find_Any;
   end Table;

   procedure Add
     (Server  : Thread_Server_Index;
      Routine : Routine_RW_Ptr;
      Frame   : Word_Ptr)
   is
      Item : Node_Ptr := Tops (Server);
   begin
      while Item /= null and then Item.Frame = Frame loop
         if Item.Routine = Routine then
            return;
         end if;
         Item := Item.Below;
      end loop;
      Tops (Server) := new Node'
        (Routine, Frame, Server, Serial => 0, Below => Tops (Server),
         others => null);
      Table.Add (Tops (Server));
   end Add;

   function Is_Innermost
     (Server : Thread_Server_Index; Frame : Word_Ptr) return Boolean is
     (Tops (Server) /= null and then Tops (Server).Frame = Frame);

   procedure Remove (Server : Thread_Server_Index; Frame : Word_Ptr) is
   begin
      while Is_Innermost (Server, Frame) loop
         declare
            Item : Node_Ptr := Tops (Server);
         begin
            Tops (Server) := Item.Below;
            Table.Remove (Item);
            Free (Item);
         end;
      end loop;
   end Remove;

   function Find
     (Context    : Exec_Context;
      Routine    : Routine_Ptr;
      Local_Area : Word_Ptr := null) return Elaboration
   is
      function To_RW is new Ada.Unchecked_Conversion
        (Routine_Ptr, Routine_RW_Ptr);
      Me     : constant Thread_Server_Index := Context.Server_Index;
      Key    : constant Routine_RW_Ptr := To_RW (Routine);
      Result : Elaboration;
   begin
      if Routine.Enclosing_Frame = null then
         return No_Elaboration;
      end if;

      Result := Table.Find_In_Chain (Key, Local_Area);
      if Result /= No_Elaboration then
         return Result;
      end if;

      --  If this server executes an accept body, then it does so for another
      --  task, which has its own frames.
      declare
         Meetings : constant Tasking.Origin_Array := Tasking.Meetings (Me);
         Server   : Thread_Server_Index := Me;
      begin
         for Meeting of Meetings loop
            Result := Table.Find_Last (Key, Server, After => Meeting.Serial);
            if Result /= No_Elaboration then
               return Result;
            end if;
            Server := Meeting.Server;
         end loop;
         Result := Table.Find_Last (Key, Server);
         if Result = No_Elaboration and then Server /= Me then
            Result := Table.Find_Last (Key, Me);
         end if;
         if Result /= No_Elaboration then
            return Result;
         end if;
      end;

      for Creation of Tasking.Creations (Me) loop
         Result := Table.Find_Last
           (Key, Creation.Server, Before => Creation.Serial);
         if Result /= No_Elaboration then
            return Result;
         end if;
      end loop;
      return Table.Find_Any (Key);
   end Find;

end PSC.Interpreter.Elaborations;
