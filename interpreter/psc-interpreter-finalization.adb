------------------------------------------------------------------------------
--                              P A R A S A I L                             --
--                                                                          --
--                     Copyright (C) 2012-2021, AdaCore                     --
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

with Ada.Characters.Handling;
with Ada.Containers.Ordered_Maps;
with Ada.Containers.Vectors;
with System.Storage_Elements;

with PSC.Interpreter.Elaborations;
with PSC.Interpreter.Tasking;

package body PSC.Interpreter.Finalization is

   type Entry_Kind is
     (Complete,
      Part,
      --  It is being initialized or will be part of another object.  This
      --  entry will be removed by Release_Object.
      Result,
      --  To be finalized only if an exception leaves the function
      Collection);
      --  The word identifies the collection of a local access type

   type Stack_Entry is record
      Address : Word_Type;
      --  Address of the word that holds the object
      Value   : Word_Type;
      --  The object itself, if it is a temporary, else Null_Value.  The word
      --  for a temporary can be reused before the temporary is finalized.
      Frame   : Word_Type;
      --  Address of the local area that the object belongs to
      Scope   : Scope_Number;
      --  Never less than that of an entry of the same frame below this one
      Skip    : Natural := 0;
      --  The number of controlled objects within the object, including itself,
      --  that are not to be finalized, since their initialization was not
      --  completed.  They are the first ones that Walk would finalize.
      Kind    : Entry_Kind := Complete;
   end record;

   package Entry_Vectors is new Ada.Containers.Vectors (Positive, Stack_Entry);

   type Server_Stack is record
      Height  : Natural := 0;
      Entries : Entry_Vectors.Vector;
   end record;

   Stacks : array (Thread_Server_Index) of Server_Stack;
   --  Each server uses its own element only

   type Permanent_Object is record
      Object : Word_Ptr;
      Owner  : Word_Ptr;
      --  The collection that the object belongs to, if its access type is
      --  local, else the frame that a Finalize operation of the object belongs
      --  to, or null
   end record;

   package Object_Maps is new Ada.Containers.Ordered_Maps
     (Positive, Permanent_Object);
   package Named_Vectors is new Ada.Containers.Vectors
     (Positive, Named_Object);

   package Number_Maps is new Ada.Containers.Ordered_Maps
     (Word_Type, Positive);

   protected Permanent is
      procedure Add
        (Object : Word_Ptr; Named : Named_Object; Owner : Word_Ptr);
      procedure Add_Name (Object : Word_Ptr; Named : Named_Object);
      --  Only remember the name
      procedure Remove (Object : Word_Ptr);
      function Nth_Named (Index : Positive) return Named_Object;
      function Contains (Object : Word_Ptr) return Boolean;
      procedure Remove_Last (Object : out Word_Ptr);
      --  Object is null if there are no objects left
      procedure Get_Previous
        (Owner  : Word_Ptr;
         Number : in out Natural;
         Object : out Word_Ptr);
      --  Get the last object with the given owner whose number is less than
      --  the given one, or null
   private
      procedure Disown (Owner : Word_Ptr);
      --  The owner, if it is not null, has one object less

      Last    : Natural := 0;
      --  Objects are numbered in the order in which they are added
      Owners  : Number_Maps.Map;
      --  How many objects each frame or collection owns, if any
      Objects : Object_Maps.Map;
      Numbers : Number_Maps.Map;
      Names   : Named_Vectors.Vector;
      Others_Named : Number_Maps.Map;
      --  The addresses given to Add_Name
   end Permanent;

   function To_Address (Ptr : Word_Ptr) return Word_Type is
     (Word_Type (System.Storage_Elements.To_Integer (Ptr.all'Address)));

   protected body Permanent is
      procedure Disown (Owner : Word_Ptr) is
      begin
         if Owner = null then
            return;
         elsif Owners (To_Address (Owner)) = 1 then
            Owners.Delete (To_Address (Owner));
         else
            Owners (To_Address (Owner)) := Owners (To_Address (Owner)) - 1;
         end if;
      end Disown;

      procedure Add
        (Object : Word_Ptr; Named : Named_Object; Owner : Word_Ptr)
      is
         use type Strings.U_String;
      begin
         if not Numbers.Contains (To_Address (Object)) then
            Last := Last + 1;
            Objects.Insert (Last, (Object, Owner));
            if Owner /= null then
               if Owners.Contains (To_Address (Owner)) then
                  Owners (To_Address (Owner)) :=
                    Owners (To_Address (Owner)) + 1;
               else
                  Owners.Insert (To_Address (Owner), 1);
               end if;
            end if;
            Numbers.Insert (To_Address (Object), Last);
            if Named.Name /= Strings.Null_U_String then
               Names.Append (Named);
            end if;
         end if;
      end Add;

      procedure Add_Name (Object : Word_Ptr; Named : Named_Object) is
      begin
         if not Others_Named.Contains (To_Address (Object)) then
            Others_Named.Insert (To_Address (Object), 1);
            Names.Append (Named);
         end if;
      end Add_Name;

      function Nth_Named (Index : Positive) return Named_Object is
        (if Index <= Names.Last_Index then Names (Index) else (others => <>));

      function Contains (Object : Word_Ptr) return Boolean is
        (Numbers.Contains (To_Address (Object))
         or else Others_Named.Contains (To_Address (Object)));

      procedure Remove (Object : Word_Ptr) is
         Pos : Number_Maps.Cursor := Numbers.Find (To_Address (Object));
      begin
         if Number_Maps.Has_Element (Pos) then
            Disown (Objects (Number_Maps.Element (Pos)).Owner);
            Objects.Delete (Number_Maps.Element (Pos));
            Numbers.Delete (Pos);
         end if;
      end Remove;

      procedure Remove_Last (Object : out Word_Ptr) is
      begin
         Object := null;
         if not Objects.Is_Empty then
            Object := Objects.Last_Element.Object;
            Disown (Objects.Last_Element.Owner);
            Objects.Delete_Last;
            Numbers.Delete (To_Address (Object));
         end if;
      end Remove_Last;

      procedure Get_Previous
        (Owner  : Word_Ptr;
         Number : in out Natural;
         Object : out Word_Ptr)
      is
         Pos : Object_Maps.Cursor;
      begin
         Object := null;
         if not Owners.Contains (To_Address (Owner)) or else Number <= 1 then
            return;
         end if;
         Pos := Objects.Floor (Number - 1);
         while Object_Maps.Has_Element (Pos) loop
            if Object_Maps.Element (Pos).Owner = Owner then
               Number := Object_Maps.Key (Pos);
               Object := Object_Maps.Element (Pos).Object;
               return;
            end if;
            Pos := Object_Maps.Previous (Pos);
         end loop;
      end Get_Previous;
   end Permanent;

   Has_Finalize_Frames : Boolean := False;
   pragma Atomic (Has_Finalize_Frames);
   --  True once a Finalize operation of a local type has been elaborated.
   --  There are none in most programs.

   function Is_Finalize (Name : Strings.U_String) return Boolean;
   --  Return True if this is the name of a Finalize operation.  The name of a
   --  compiled one can be followed by a dot and a number, if it is overloaded.

   function Is_Finalize (Name : Strings.U_String) return Boolean is
      Prefix : constant String := "finalize";
      Image  : constant String := Strings.To_String (Name);
      Next   : constant Integer := Image'First + Prefix'Length;
   begin
      return Image'Length >= Prefix'Length
        and then Ada.Characters.Handling.To_Lower
          (Image (Image'First .. Next - 1)) = Prefix
        and then
          (Next > Image'Last
           or else not
             (Ada.Characters.Handling.Is_Alphanumeric (Image (Next))
              or else Image (Next) = '_'));
   end Is_Finalize;

   procedure Note_Enclosing_Frame
     (Context : Exec_Context; Routine : Routine_RW_Ptr; Frame : Word_Ptr) is
   begin
      if Frame /= null then
         if not Has_Finalize_Frames and then Is_Finalize (Routine.Name) then
            Has_Finalize_Frames := True;
         end if;
         Elaborations.Add (Context.Server_Index, Routine, Frame);
      end if;
   end Note_Enclosing_Frame;

   function To_Type_Desc is new Ada.Unchecked_Conversion
     (Non_Op_Map_Type_Ptr, Type_Descriptor_Ptr);

   type Type_Link;
   type Type_Link_Ptr is access constant Type_Link;
   type Type_Link is record
      Type_Desc : Non_Op_Map_Type_Ptr;
      Next      : Type_Link_Ptr;
   end record;
   --  A list of types that are being checked

   function Has_Finalization
     (Type_Desc : Type_Descriptor_Ptr; Outer : Type_Link_Ptr := null)
      return Boolean;
   --  Return True if objects of the type might have controlled parts.  Outer
   --  is used to handle recursive types, like the vectors in lib/aaa.a2i.

   function Has_Finalization
     (Type_Desc : Type_Descriptor_Ptr; Outer : Type_Link_Ptr := null)
      return Boolean
   is
      Actual : Non_Op_Map_Type_Ptr;
      Link   : aliased Type_Link;
      Next   : Type_Link_Ptr := Outer;
      Result : Boolean := False;
   begin
      if Type_Desc = null or else Is_Small (Type_Desc) then
         return False;
      end if;
      Actual := Type_Descriptor_Ops.Skip_Over_Op_Map (Type_Desc);
      if Actual.Is_Polymorphic then
         return True;
      elsif Actual.Controlled_Parts /= Unknown then
         return Actual.Controlled_Parts = Present;
      end if;
      while Next /= null loop
         if Next.Type_Desc = Actual then
            return False;
         end if;
         Next := Next.Next;
      end loop;

      Link := (Actual, Outer);
      if (for some Op of Actual.Controlled_Ops => Op /= 0) then
         Result := True;
      elsif Actual.Type_Kind = Basic_Array_Kind then
         Result := Has_Finalization
           (Basic_Array_Comp_Type (Actual), Link'Unchecked_Access);
      elsif Actual.Type_Kind = Normal_Kind and then Actual.Components /= null
      then
         Result := (for some Comp of Actual.Components.all =>
                      not Comp.Is_By_Ref
                        and then Has_Finalization
                          (Comp.Type_Desc, Link'Unchecked_Access));
      end if;
      if Result then
         Actual.Controlled_Parts := Present;
      elsif Outer = null then
         --  Otherwise the answer might depend on one of the outer types
         Actual.Controlled_Parts := Absent;
      end if;
      return Result;
   end Has_Finalization;

   function Value_Has_Finalization (Value : Word_Type) return Boolean;
   --  Return True if the large object Value, which is not null, might have
   --  controlled parts.  If it is a class-wide object, then this looks at the
   --  type of the object within it, which can even be a small type.

   function Value_Has_Finalization (Value : Word_Type) return Boolean is
      Type_Desc : constant Non_Op_Map_Type_Ptr :=
        Type_Descriptor_Ops.Skip_Over_Op_Map (Large_Obj_Type_Desc (Value));
   begin
      if Type_Desc.Is_Polymorphic and then Type_Desc.Num_Components = 1 then
         --  Root_Type_Desc could be that of an interface
         return Has_Finalization (Type_Desc.Components (1).Type_Desc);
      else
         return Has_Finalization (To_Type_Desc (Type_Desc));
      end if;
   end Value_Has_Finalization;

   type Walk_State is record
      Failed  : Boolean := False;
      --  True if a call raised an exception
      Keep_On : Boolean := True;
      --  Go on after a failure
      Skip    : Natural := 0;
      --  Leave out this number of controlled objects
      Count   : Natural := 0;
      --  The number of controlled objects that are done or were left out
      Is_Search : Boolean := False;
      --  Do not call anything, but set Owner
      Local_Area : Word_Ptr := null;
      Owner   : Elaborations.Elaboration;
      --  The innermost one of the frames in which the Finalize operations are
      --  declared.  Local_Area is that of the caller, if known.
   end record;

   procedure Call
     (Context   : in out Exec_Context;
      Type_Desc : Non_Op_Map_Type_Ptr;
      Op        : Controlled_Op;
      Object    : Word_Ptr);
   --  Call the operation of the type on the object, if it has one

   procedure Call
     (Context   : in out Exec_Context;
      Type_Desc : Non_Op_Map_Type_Ptr;
      Op        : Controlled_Op;
      Object    : Word_Ptr)
   is
      Params : array (0 .. 1) of aliased Word_Type :=
        (To_Address (Object), Boolean'Pos (True));
      --  The second one is a hidden parameter in strict Ada, for
      --  Object'Constrained, which is True for tagged types
   begin
      if Type_Desc.Controlled_Ops (Op) /= 0 then
         Execute_Compiled_Nth_Op_Of_Type
           (Context,
            Params      => Params (0)'Unchecked_Access,
            Static_Link => To_Type_Desc (Type_Desc),
            Target_Base => Type_Area,
            Op_Index    => Type_Desc.Controlled_Ops (Op));
      end if;
   end Call;

   procedure Walk
     (Context : in out Exec_Context;
      Object  : Word_Ptr;
      Op      : Controlled_Op;
      State   : in out Walk_State);
   --  Call Op for the object and its components.  For Finalize, the object
   --  comes first, and its components are finalized in reverse order.  This is
   --  exactly the opposite of the order for Adjust.  If a call fails, set
   --  State.Failed to True, rather than propagate the exception.

   procedure Walk
     (Context : in out Exec_Context;
      Object  : Word_Ptr;
      Op      : Controlled_Op;
      Failed  : in out Boolean);
   --  The same, without a special state

   function Is_Controlled (Type_Desc : Non_Op_Map_Type_Ptr) return Boolean is
     (for some Op of Type_Desc.Controlled_Ops => Op /= 0);

   procedure Walk
     (Context : in out Exec_Context;
      Object  : Word_Ptr;
      Op      : Controlled_Op;
      Failed  : in out Boolean)
   is
      State : Walk_State := (Failed => Failed, others => <>);
   begin
      Walk (Context, Object, Op, State);
      Failed := State.Failed;
   end Walk;

   procedure Walk
     (Context : in out Exec_Context;
      Object  : Word_Ptr;
      Op      : Controlled_Op;
      State   : in out Walk_State)
   is
      Value     : constant Word_Type := Object.all;
      Type_Desc : Non_Op_Map_Type_Ptr;

      procedure Call_For_Self;

      procedure Call_For_Self is
         Excep : constant Word_Type := Current_Exception (Context.Server_Index);
         --  The exception being propagated, if any
      begin
         if not Is_Controlled (Type_Desc) then
            return;
         elsif State.Is_Search then
            if Type_Desc.Controlled_Ops (Finalize_Op) /= 0 then
               declare
                  use type Elaborations.Serial_Number;
                  Found : constant Elaborations.Elaboration :=
                    Elaborations.Find
                      (Context,
                       Nth_Routine
                         (Type_Desc.Operations
                            (Type_Desc.Controlled_Ops (Finalize_Op)).Index),
                       Local_Area => State.Local_Area);
               begin
                  if Found.Serial > State.Owner.Serial then
                     State.Owner := Found;
                  end if;
               end;
            end if;
         elsif State.Skip > 0 then
            State.Skip := State.Skip - 1;
         else
            Call (Context, Type_Desc, Op, Object);
         end if;
         State.Count := State.Count + 1;
      exception
         when others =>
            State.Failed := True;
            Set_Current_Exception (Context.Server_Index, Excep);
      end Call_For_Self;

      Num_Parts  : Natural := 0;
      First_Part : Offset_Within_Area := Large_Obj_Header_Size;
   begin
      if Value = 0 or else Is_Special_Large_Value (Value)
        or else Is_Large_Null (Value)
        or else not Value_Has_Finalization (Value)
      then
         return;
      end if;
      Type_Desc := Type_Descriptor_Ops.Skip_Over_Op_Map
        (Large_Obj_Type_Desc (Value));

      if Op = Finalize_Op then
         Call_For_Self;
      end if;

      if Type_Desc.Type_Kind = Basic_Array_Kind then
         Num_Parts := Natural (Virtual_To_Physical_Address
           (Object.all + Large_Obj_Header_Size).all);
         First_Part := First_Part + 1;
      elsif Type_Desc.Is_Polymorphic then
         Num_Parts := 1;
      else
         Num_Parts := Type_Desc.Num_Components;
      end if;

      for I in 1 .. Num_Parts loop
         declare
            Part : constant Positive :=
              (if Op = Finalize_Op then Num_Parts + 1 - I else I);
         begin
            if Type_Desc.Type_Kind = Basic_Array_Kind
              or else Type_Desc.Is_Polymorphic
              or else
                (not Type_Desc.Components (Part).Is_By_Ref
                 and then Has_Finalization
                   (Type_Desc.Components (Part).Type_Desc))
            then
               Walk
                 (Context,
                  Virtual_To_Physical_Address
                    (Object.all
                     + (First_Part + Offset_Within_Area (Part) - 1)),
                  Op, State);
               if State.Failed and then not State.Keep_On then
                  return;
               end if;
            end if;
         end;
      end loop;

      if Op /= Finalize_Op then
         Call_For_Self;
      end if;
   end Walk;

   procedure Finalize_Object
     (Context : in out Exec_Context; Object : Word_Ptr)
   is
      Failed : Boolean := False;
   begin
      Walk (Context, Object, Finalize_Op, Failed);
      if Failed then
         raise Program_Error with "Finalize raised an exception";
      end if;
   end Finalize_Object;

   Replace_Failure : array (Thread_Server_Index) of Boolean :=
     (others => False);
   --  See Take_Failure

   procedure Take_Failure
     (Server_Index : Thread_Server_Index; Has_Failed : out Boolean) is
   begin
      Has_Failed := Replace_Failure (Server_Index);
      Replace_Failure (Server_Index) := False;
   end Take_Failure;

   procedure Clean_Up
     (Context : in out Exec_Context;
      Object  : Word_Ptr := null;
      Skip    : Natural := 0;
      Frame   : Word_Ptr := null;
      Has_Failed : access Boolean := null)
   is
      Me           : constant Thread_Server_Index := Context.Server_Index;
      Excep        : constant Word_Type := Current_Exception (Me);
      Was_Aborting : constant Boolean := Is_Aborting (Me);
      Was_Pending  : constant Boolean := Abort_Pending (Me);
      State        : Walk_State := (Skip => Skip, others => <>);
      Failed       : aliased Boolean := False;
      Replace      : Boolean;
      --  An inner frame has failed already
   begin
      --  The finalization can handle failed checks of its own
      Take_Failure (Me, Replace);
      --  Finalization is not aborted, and can use handlers
      if Was_Aborting then
         Is_Aborting (Me) := False;
         Abort_Pending (Me) := False;
      end if;
      if Object = null then
         Finalize_Frame
           (Context, Has_Failed => Failed'Access, Frame => Frame);
      else
         Walk (Context, Object, Finalize_Op, State);
         Failed := State.Failed;
      end if;
      Set_Current_Exception (Me, Excep);
      Replace_Failure (Me) := Replace;
      if not Failed then
         null;
      elsif Has_Failed /= null then
         Has_Failed.all := True;
      elsif Excep /= Null_Virtual_Address and then not Was_Aborting then
         begin
            Raise_Predefined_Exception
              (Context, Program_Failure, "Finalize raised an exception");
         exception
            when Raised_In_Program =>
               --  The caller goes on with the propagation
               null;
         end;
      elsif not Was_Aborting then
         Replace_Failure (Me) := True;
      end if;
      if Was_Aborting then
         Is_Aborting (Me) := True;
         Abort_Pending (Me) := Was_Pending;
      end if;
   end Clean_Up;

   function Height (Server_Index : Thread_Server_Index) return Natural is
     (Stacks (Server_Index).Height);

   procedure Forget_Above
     (Server_Index : Thread_Server_Index; Height : Natural)
   is
      Stack : Server_Stack renames Stacks (Server_Index);
   begin
      if Stack.Height > Height then
         Stack.Entries.Delete_Last
           (Ada.Containers.Count_Type (Stack.Height - Height));
         Stack.Height := Height;
      end if;
   end Forget_Above;

   function Frame_Of
     (Context : Exec_Context; Frame : Word_Ptr) return Word_Type is
     (To_Address (if Frame = null then Context.Local_Area else Frame));

   function Has_Objects
     (Context : Exec_Context; Frame : Word_Ptr := null) return Boolean
   is
      Stack : Server_Stack renames Stacks (Context.Server_Index);
   begin
      return
        (Stack.Height > 0
         and then
           Stack.Entries (Stack.Height).Frame = Frame_Of (Context, Frame))
        or else Elaborations.Is_Innermost
          (Context.Server_Index,
           (if Frame = null then Context.Local_Area else Frame));
   end Has_Objects;

   procedure Push (Server_Index : Thread_Server_Index; Item : Stack_Entry);
   --  Add an entry, but below those of the scopes within its scope

   procedure Adjust_New
     (Context : in out Exec_Context; Object : Word_Ptr);
   --  Adjust the object and its components.  If this fails, finalize those
   --  that were adjusted, and raise Program_Error.

   procedure Release
     (Server_Index : Thread_Server_Index;
      Object       : Word_Ptr;
      Frame        : Word_Type);
   --  Remove the entry of kind Part for the object, if there is one

   procedure Push (Server_Index : Thread_Server_Index; Item : Stack_Entry) is
      Stack : Server_Stack renames Stacks (Server_Index);
      Pos   : Natural := Stack.Height;
   begin
      while Pos > 0 and then Stack.Entries (Pos).Frame = Item.Frame
        and then Stack.Entries (Pos).Scope > Item.Scope
      loop
         Pos := Pos - 1;
      end loop;
      Stack.Entries.Insert (Before => Pos + 1, New_Item => Item);
      Stack.Height := Stack.Height + 1;
   end Push;

   procedure Adjust_New
     (Context : in out Exec_Context; Object : Word_Ptr)
   is
      State : Walk_State := (Keep_On => False, others => <>);
      All_Objects : Walk_State := (Skip => Natural'Last, others => <>);
   begin
      Walk (Context, Object, Adjust_Op, State);
      if State.Failed then
         --  See how many have not been adjusted
         Walk (Context, Object, Finalize_Op, All_Objects);
         Clean_Up (Context, Object, All_Objects.Count - State.Count);
         if Is_Aborting (Context.Server_Index) then
            raise Raised_In_Program;
         end if;
         raise Program_Error with "Adjust raised an exception";
      end if;
   end Adjust_New;

   procedure Release
     (Server_Index : Thread_Server_Index;
      Object       : Word_Ptr;
      Frame        : Word_Type)
   is
      Stack : Server_Stack renames Stacks (Server_Index);
      Pos   : Natural := Stack.Height;
   begin
      while Pos > 0 and then Stack.Entries (Pos).Frame = Frame loop
         if Stack.Entries (Pos).Kind = Part
           and then Stack.Entries (Pos).Address = To_Address (Object)
         then
            Stack.Entries.Delete (Pos);
            Stack.Height := Stack.Height - 1;
            return;
         end if;
         Pos := Pos - 1;
      end loop;
   end Release;

   type Collection_Info is record
      Server : Thread_Server_Index;
      Frame  : Word_Type;
      Scope  : Scope_Number;
   end record;

   package Collection_Maps is new Ada.Containers.Ordered_Maps
     (Word_Type, Collection_Info);

   protected Collections is
      procedure Add (Owner : Word_Ptr; Info : Collection_Info);
      procedure Remove (Owner : Word_Ptr);
      function Info_Of (Owner : Word_Ptr) return Collection_Info;
   private
      Map : Collection_Maps.Map;
   end Collections;
   --  The scope that the access type of each collection belongs to

   protected body Collections is
      procedure Add (Owner : Word_Ptr; Info : Collection_Info) is
      begin
         Map.Include (To_Address (Owner), Info);
      end Add;

      procedure Remove (Owner : Word_Ptr) is
      begin
         Map.Exclude (To_Address (Owner));
      end Remove;

      function Info_Of (Owner : Word_Ptr) return Collection_Info is
        (Map.Element (To_Address (Owner)));
   end Collections;

   procedure Finalize_Owned
     (Context : in out Exec_Context;
      Owner   : Word_Ptr;
      Failed  : in out Boolean);
   --  Finalize the allocated objects that belong to the given frame or
   --  collection, last one first

   procedure Finalize_Owned
     (Context : in out Exec_Context;
      Owner   : Word_Ptr;
      Failed  : in out Boolean)
   is
      Number   : Natural := Natural'Last;
      Object   : Word_Ptr;
      This_One : Boolean;
   begin
      loop
         Permanent.Get_Previous (Owner, Number, Object);
         exit when Object = null;
         Permanent.Remove (Object);
         This_One := False;
         Walk (Context, Object, Finalize_Op, This_One);
         Failed := Failed or else This_One;
      end loop;
   end Finalize_Owned;

   procedure Finalize_Scope
     (Context    : in out Exec_Context;
      Scope      : Scope_Number := 0;
      Has_Failed : access Boolean := null;
      Frame      : Word_Ptr := null)
   is
      Stack  : Server_Stack renames Stacks (Context.Server_Index);
      Owner  : constant Word_Type := Frame_Of (Context, Frame);
      Failed : Boolean := False;
      Result_Address : Word_Type := 0;
      --  Address of the result of the function, if it is not finalized yet

      function Is_Left return Boolean is
        (Stack.Height > 0
         and then Stack.Entries (Stack.Height).Frame = Owner
         and then Stack.Entries (Stack.Height).Scope >= Scope);
      --  Return True if the last entry belongs to the scope
   begin
      if Tasking.In_Use and then Is_Left then
         --  First wait for the tasks that belong to the scope
         Tasking.Await (Context, Owner, Scope);
      end if;

      while Is_Left loop
         declare
            Item : constant Stack_Entry := Stack.Entries.Last_Element;
            Temp : aliased Word_Type := Item.Value;
            State : Walk_State := (Skip => Item.Skip, others => <>);
         begin
            Stack.Entries.Delete_Last;
            Stack.Height := Stack.Height - 1;
            if Item.Kind = Result and then Has_Failed = null then
               --  Finalize it only if something else fails
               Result_Address := Item.Address;
            elsif Item.Kind = Collection then
               Finalize_Owned
                 (Context, Virtual_To_Physical_Address (Item.Address), Failed);
               Collections.Remove (Virtual_To_Physical_Address (Item.Address));
            elsif Item.Value = Null_Value then
               Walk
                 (Context, Virtual_To_Physical_Address (Item.Address),
                  Finalize_Op, State);
            else
               Walk
                 (Context, Temp'Unchecked_Access, Finalize_Op, State);
            end if;
            Failed := Failed or else State.Failed;
         end;
      end loop;
      if Failed and then Has_Failed /= null then
         Has_Failed.all := True;
      elsif Failed then
         if Result_Address /= 0 then
            Walk
              (Context, Virtual_To_Physical_Address (Result_Address),
               Finalize_Op, Failed);
         end if;
         raise Program_Error with "Finalize raised an exception";
      end if;
   end Finalize_Scope;

   procedure Finalize_Frame
     (Context    : in out Exec_Context;
      Has_Failed : access Boolean := null;
      Frame      : Word_Ptr := null)
   is
      Owner  : constant Word_Ptr :=
        (if Frame = null then Context.Local_Area else Frame);
      Failed : Boolean := False;
   begin
      Finalize_Scope (Context, Has_Failed => Has_Failed, Frame => Frame);
      if not Elaborations.Is_Innermost (Context.Server_Index, Owner) then
         return;
      end if;
      if Has_Finalize_Frames then
         Finalize_Owned (Context, Owner, Failed);
      end if;
      Elaborations.Remove (Context.Server_Index, Owner);
      if Failed and then Has_Failed /= null then
         Has_Failed.all := True;
      elsif Failed then
         raise Program_Error with "Finalize raised an exception";
      end if;
   end Finalize_Frame;

   function Finalize_Owner
     (Context : in out Exec_Context;
      Object  : Word_Ptr;
      Frame   : Word_Ptr) return Word_Ptr;
   --  Return the innermost frame that has a Finalize operation of the object
   --  or its components, or null if there is none

   function Finalize_Owner
     (Context : in out Exec_Context;
      Object  : Word_Ptr;
      Frame   : Word_Ptr) return Word_Ptr
   is
      State : Walk_State :=
        (Is_Search  => True,
         Local_Area => Frame,
         others     => <>);
   begin
      Walk (Context, Object, Finalize_Op, State);
      return State.Owner.Frame;
   end Finalize_Owner;

   Noted_Tag : array (Thread_Server_Index) of Non_Op_Map_Type_Ptr;
   --  The type given by the last Note_Tag.  Check_Tag follows it at once, on
   --  the same server.

   Noted_Collection : array (Thread_Server_Index) of Word_Ptr;
   --  The collection given by the last Note_Collection, if the object has not
   --  been created yet, else null

   function Tag_Of (Object : Word_Ptr) return Non_Op_Map_Type_Ptr;
   --  Return the specific type of a class-wide object, or null if the object
   --  is null or not class-wide

   function Tag_Of (Object : Word_Ptr) return Non_Op_Map_Type_Ptr is
      Object_Type : Non_Op_Map_Type_Ptr;
   begin
      if Object.all = 0 or else Is_Special_Large_Value (Object.all)
        or else Is_Large_Null (Object.all)
      then
         return null;
      end if;
      Object_Type := Type_Descriptor_Ops.Skip_Over_Op_Map
        (Large_Obj_Type_Desc (Object.all));
      return
        (if not Object_Type.Is_Polymorphic then null
         else Type_Descriptor_Ops.Skip_Over_Op_Map
           (Object_Type.Components (1).Type_Desc));
   end Tag_Of;

   function Has_Deeper_Tag
     (Value : Word_Type; Level : Scope_Number) return Boolean is
   --  Return True if Value is class-wide, or an array with such an element,
   --  and has the tag of a type with a level deeper than Level
      Type_Desc : Non_Op_Map_Type_Ptr;

      function Is_Deeper_Part
        (Offset : Offset_Within_Area) return Boolean is
        (Has_Deeper_Tag
           (Virtual_To_Physical_Address (Value + Offset).all, Level));
   begin
      if Value = 0 or else Is_Special_Large_Value (Value)
        or else Is_Large_Null (Value)
      then
         return False;
      end if;
      Type_Desc := Type_Descriptor_Ops.Skip_Over_Op_Map
        (Large_Obj_Type_Desc (Value));
      if Type_Desc.Is_Polymorphic then
         return Scope_Number (Type_Descriptor_Ops.Skip_Over_Op_Map
           (Type_Desc.Components (1).Type_Desc).Master_Level) > Level;
      elsif Type_Desc.Type_Kind = Basic_Array_Kind then
         return
           (for some I in 1 .. Offset_Within_Area
              (Virtual_To_Physical_Address
                 (Value + Large_Obj_Header_Size).all) =>
              Is_Deeper_Part (Large_Obj_Header_Size + I));
      end if;
      --  The array itself is in a component
      return not Type_Desc.Is_Tagged
        and then
          (for some I in 1 .. Type_Desc.Num_Components =>
             not Type_Desc.Components (I).Is_By_Ref
             and then not Is_Small (Type_Desc.Components (I).Type_Desc)
             and then Is_Deeper_Part
               (Large_Obj_Header_Size + Offset_Within_Area (I) - 1));
   end Has_Deeper_Tag;

   procedure Mark_Constrained (Value : Word_Type) is
   begin
      if not Is_Special_Large_Value (Value)
        and then not Is_Large_Null (Value)
        and then Large_Obj_Header_Ops.Large_Obj_Lock_Obj (Value) = 0
      then
         Set_Large_Obj_Lock_Obj (Value, Constrained_Mark);
      end if;
   end Mark_Constrained;

   procedure Perform
     (Context : in out Exec_Context;
      Action  : Lifetime_Action;
      Object  : Word_Ptr;
      Scope   : Scope_Number := 0;
      Frame   : Word_Ptr := null)
   is
      Owner  : constant Word_Type := Frame_Of (Context, Frame);
      Failed : Boolean := False;
   begin
      case Action is
         when Initialize_Object =>
            --  Its components have been initialized already
            if not Is_Large_Null (Object.all) then
               begin
                  Call
                    (Context,
                     Type_Descriptor_Ops.Skip_Over_Op_Map
                       (Large_Obj_Type_Desc (Object.all)),
                     Initialize_Op, Object);
               exception
                  when others =>
                     Clean_Up (Context, Object, Skip => 1);
                     raise;
               end;
            end if;
         when Adjust_Object =>
            Adjust_New (Context, Object);
         when Adjust_Target =>
            Walk (Context, Object, Adjust_Op, Failed);
            if Failed then
               raise Program_Error with "Adjust raised an exception";
            end if;
         when Finalize_Object =>
            Finalize_Object (Context, Object);
         when Register_Object =>
            Push
              (Context.Server_Index,
               (To_Address (Object), Null_Value, Owner, Scope,
                others => <>));
            Tasking.Bind (Context.Server_Index, Owner, Scope);
         when Register_Temp | Register_Part =>
            if not Is_Large_Null (Object.all) then
               Push
                 (Context.Server_Index,
                  (To_Address (Object), Object.all, Owner,
                   Scope, Skip => 0,
                   Kind =>
                     (if Action = Register_Part then Part else Complete)));
               if Action = Register_Temp then
                  Tasking.Bind_Parts
                    (Context, Object, Owner, Scope, Context.Server_Index);
               end if;
            end if;
         when Start_Object =>
            if Object.all /= 0
              and then not Is_Special_Large_Value (Object.all)
              and then not Is_Large_Null (Object.all)
              and then Value_Has_Finalization (Object.all)
            then
               Push
                 (Context.Server_Index,
                  (To_Address (Object), Null_Value, Owner,
                   Scope,
                   Skip => Boolean'Pos
                     (Is_Controlled (Type_Descriptor_Ops.Skip_Over_Op_Map
                        (Large_Obj_Type_Desc (Object.all)))),
                   Kind => Part));
            end if;
         when Register_Result =>
            if not Is_Large_Null (Object.all) then
               Push
                 (Context.Server_Index,
                  (To_Address (Object), Null_Value, Owner,
                   Scope, Skip => 0, Kind => Result));
            end if;
         when Release_Object =>
            Release (Context.Server_Index, Object, Owner);
         when Register_Global =>
            Register_Allocated (Context, Object, Frame);
            Tasking.Bind (Context.Server_Index, Frame => 0, Scope => 0);
         when Finalize_Scope =>
            Finalize_Scope (Context, Scope, Frame => Frame);
         when Mark_Constrained =>
            Mark_Constrained (Object.all);
         when Fetch_Constrained =>
            declare
               Designated : constant Word_Type :=
                 Fetch_Word (Fetch_Word_Ptr (Object, 0), 0);
            begin
               Object.all := Boolean'Pos
                 (not Is_Special_Large_Value (Designated)
                  and then Large_Obj_Header_Ops.Large_Obj_Lock_Obj
                    (Designated) = Constrained_Mark);
            end;
         when Register_Collection =>
            Push
              (Context.Server_Index,
               (To_Address (Object), Null_Value, Owner, Scope,
                Skip => 0, Kind => Collection));
            Collections.Add (Object, (Context.Server_Index, Owner, Scope));
         when Note_Collection =>
            Noted_Collection (Context.Server_Index) := Object;
         when Note_Tag =>
            Noted_Tag (Context.Server_Index) := Tag_Of (Object);
         when Check_Level =>
            if Has_Deeper_Tag (Object.all, Scope) then
               Raise_Predefined_Exception
                 (Context, Program_Failure, "accessibility check failed");
            end if;
         when Check_Tag | Check_Tag_Or_Level =>
            declare
               Target : constant Non_Op_Map_Type_Ptr := Tag_Of (Object);
               Value  : Non_Op_Map_Type_Ptr renames
                 Noted_Tag (Context.Server_Index);
            begin
               if Target /= null and then Value /= null
                 and then Target /= Value
                 and then
                   (Action = Check_Tag
                    or else Scope_Number (Value.Master_Level) > Scope)
               then
                  if Action = Check_Tag_Or_Level then
                     Raise_Predefined_Exception
                       (Context, Program_Failure,
                        "accessibility check failed");
                  end if;
                  Raise_Predefined_Exception
                    (Context, Constraint_Failure, "tag check failed");
               end if;
            end;
      end case;
   end Perform;

   procedure Register_Permanent
     (Object : Word_Ptr;
      Name   : Strings.U_String := Strings.Null_U_String;
      Module : Type_Descriptor_Ptr := null;
      Owner  : Word_Ptr := null)
   is
      use type Strings.U_String;
      Value : constant Word_Type := Object.all;
   begin
      if Value = 0 or else Is_Special_Large_Value (Value)
        or else Is_Large_Null (Value)
      then
         null;
      elsif Value_Has_Finalization (Value) then
         Permanent.Add (Object, (Name, Module), Owner);
      elsif Name /= Strings.Null_U_String and then Tasking.Has_Parts (Value)
      then
         Permanent.Add_Name (Object, (Name, Module));
      end if;
   end Register_Permanent;

   procedure Register_Allocated
     (Context : in out Exec_Context;
      Object  : Word_Ptr;
      Frame   : Word_Ptr := null)
   is
      Noted : constant Word_Ptr := Noted_Collection (Context.Server_Index);
   begin
      Noted_Collection (Context.Server_Index) := null;
      Register_Permanent
        (Object,
         Owner => (if Noted /= null then Noted
                   elsif Has_Finalize_Frames
                   then Finalize_Owner (Context, Object, Frame) else null));
      if Noted /= null and then Tasking.In_Use then
         declare
            Info : constant Collection_Info := Collections.Info_Of (Noted);
         begin
            Tasking.Bind_Parts
              (Context, Object, Info.Frame, Info.Scope, Info.Server);
         end;
      end if;
   end Register_Allocated;

   function Nth_Named (Index : Positive) return Named_Object is
     (Permanent.Nth_Named (Index));

   function Is_Permanent (Object : Word_Ptr) return Boolean is
     (Permanent.Contains (Object));

   procedure Unregister (Object : Word_Ptr) is
   begin
      Permanent.Remove (Object);
   end Unregister;

   procedure Finalize_Permanent (Context : in out Exec_Context) is
      Object : Word_Ptr;
      Failed : Boolean := False;
   begin
      loop
         Permanent.Remove_Last (Object);
         exit when Object = null;
         Walk (Context, Object, Finalize_Op, Failed);
      end loop;
      if Failed then
         raise Program_Error with "Finalize raised an exception";
      end if;
   end Finalize_Permanent;

end PSC.Interpreter.Finalization;
