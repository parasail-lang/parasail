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

with Ada.Containers.Ordered_Maps;
with Ada.Containers.Vectors;
with Ada.Real_Time;
with System.Storage_Elements;

with PSC.Strings;
pragma Elaborate (PSC.Strings);

package body PSC.Interpreter.Tasking is

   use Ada.Real_Time;

   Server_Stack_Size : constant := 10_000_000;

   ---------- Waiting and mutual exclusion ----------

   protected Monitor is
      --  Protects all of the data below, except that the current server's
      --  element of Info can be read, and the parts that concern only that
      --  server can be updated, without it.  It is never held while code of
      --  the program is being executed.
      entry Seize;
      procedure Release;
   private
      Held : Boolean := False;
   end Monitor;

   protected body Monitor is
      entry Seize when not Held is
      begin
         Held := True;
      end Seize;

      procedure Release is
      begin
         Held := False;
      end Release;
   end Monitor;

   protected type Wakeup is
      --  Each server waits on its own Wakeup.  A signal means only that the
      --  condition waited for should be checked again.
      procedure Signal;
      entry Wait;
   private
      Signaled : Boolean := False;
   end Wakeup;

   protected body Wakeup is
      procedure Signal is
      begin
         Signaled := True;
      end Signal;

      entry Wait when Signaled is
      begin
         Signaled := False;
      end Wait;
   end Wakeup;

   Wakeups : array (Thread_Server_Index) of Wakeup;

   subtype Server_Or_None is Thread_Server_Index_Base
     range 0 .. Thread_Server_Index'Last;

   ---------- Tasks, protected objects and calls ----------

   type Object_Info;
   type Object_Ptr is access Object_Info;

   type Region_Info;
   type Region_Ptr is access Region_Info;
   type Region_Info is record
      --  An asynchronous select statement being executed
      Server       : Thread_Server_Index;
      Is_Waiting   : Boolean := False;
      --  True once the triggering statement has started to wait
      Is_Finished  : Boolean := False;
      --  True once it is finished, or cancelled
      Is_Triggered : Boolean := False;
      Excep        : Word_Type := Null_Virtual_Address;
      Excep_Raised : Boolean := False;
      Defer        : Natural := 0;
      --  The value of Defer while the abortable part is being executed.  It
      --  is not zero if the statement is within an accept body.
      Outer        : Region_Ptr;
   end record;

   type Call_Info;
   type Call_Ptr is access Call_Info;

   package Call_Vectors is new Ada.Containers.Vectors (Positive, Call_Ptr);
   package Server_Vectors is new Ada.Containers.Vectors
     (Positive, Server_Or_None);

   type Alternative is record
      Number : Word_Type;
      --  Number of the select alternative
      Index  : Word_Type;
      Family : Word_Type;
      Code   : Word_Type;
      --  Operation descriptor of the accept body
   end record;

   package Alternative_Vectors is new Ada.Containers.Vectors
     (Positive, Alternative);

   type Selection is record
      --  The open alternatives of a select statement
      Accepts      : Alternative_Vectors.Vector;
      Has_Delay    : Boolean := False;
      Delay_Number : Word_Type := 0;
      Deadline     : Time := Time_Last;
      Terminates   : Boolean := False;
   end record;

   type Call_State is (Queued, Selected, Failed);

   type Rendezvous_Info is record
      Server       : Thread_Server_Index;
      --  The server that waits for the end of the rendezvous
      Serial       : Elaborations.Serial_Number := Elaborations.Last_Serial;
      Is_Done      : Boolean := False;
      Excep        : Word_Type := Null_Virtual_Address;
      Excep_Raised : Boolean := False;
      Caller       : Server_Or_None := 0;
      --  The server that executes the accept body, once it has started
      Defer        : Natural := 0;
      --  The value of Defer while the accept body is being executed
      Is_Aborted   : Boolean := False with Atomic;
      --  True if the accepting task has been aborted
   end record;
   type Rendezvous_Ptr is access Rendezvous_Info;

   type Accept_Info is record
      --  An accept or select statement being executed
      Server  : Thread_Server_Index;
      --  Normally that of the task.  It is another one if the statement is
      --  nested in an accept statement.
      Choices : Selection;
      Meeting : Rendezvous_Ptr;
      --  Null until a call has been selected
      Number  : Word_Type := 0;
      --  The number of its alternative
   end record;
   type Accept_Ptr is access all Accept_Info;

   type Call_Info is record
      Caller       : Object_Ptr;
      Server       : Thread_Server_Index;
      --  The server that waits, and will execute the entry body
      Object       : Object_Ptr;
      Index        : Word_Type := 0;
      Family       : Word_Type := 0;
      Code         : Word_Type := 0;
      --  Entry body, or the accept body once the call has been selected
      Barrier      : Word_Type := 0;
      Self         : Word_Type := 0;
      --  Address of the protected object, or the value of the task object
      State        : Call_State := Queued;
      Is_Requeued  : Boolean := False;
      --  True if the entry body has requeued the call
      Can_Abort    : Boolean := True;
      --  False if requeued without abort
      Rendezvous   : Rendezvous_Ptr;
      Outer        : Call_Ptr;
      --  The call that the server was executing before this one
   end record;

   type Task_State is
     (Created, Activating, Running, Completed, Terminated);

   type Object_Info (Is_Task : Boolean) is record
      Id     : Word_Type := 0;
      Calls  : Call_Vectors.Vector;
      --  The queued calls, the oldest first
      case Is_Task is
         when False =>
            Locked_By : Server_Or_None := 0;
            Waiting   : Server_Vectors.Vector;
            --  Servers that wait for the lock
         when True =>
            State          : Task_State := Created;
            Code           : Word_Type := 0;
            Self           : aliased Word_Type := 0;
            Server         : Server_Or_None := 0;
            --  The server that executes the task body
            Number         : Word_Type := 0;
            --  Counts the tasks in the order of their creation
            Priority       : Word_Type := 15;
            Creator        : Object_Ptr;
            Creator_Server : Server_Or_None := 0;
            Serial         : Elaborations.Serial_Number :=
                               Elaborations.Last_Serial;
            Activator      : Server_Or_None := 0;
            Is_Bound       : Boolean := False;
            Master_Server  : Server_Or_None := 0;
            Frame          : Word_Type := 0;
            Scope          : Scope_Number := 0;
            --  The scope of the object that the task belongs to, and the
            --  address of the local area it is in, which is part of the stack
            --  of Master_Server.  Frame is 0 for library level.
            Failed         : Boolean := False;
            --  True if the activation failed
            Is_Aborted     : Boolean := False with Atomic;
            Accepting      : Accept_Ptr;
            --  Not null if the task waits for a call, and none has been
            --  selected yet.  What comes after the selection is only in the
            --  Accept_Info, since the caller can execute another accept
            --  statement of the task, or be requeued, before this one goes on.
            Must_Terminate : Boolean := False;
            Region         : Region_Ptr;
            --  Not null if this is not a task, but the triggering statement
            --  of an asynchronous select
      end case;
   end record;

   package Object_Vectors is new Ada.Containers.Vectors
     (Positive, Object_Ptr);

   Objects : Object_Vectors.Vector;
   --  Indexed by Id

   Tasks : Object_Vectors.Vector;
   --  The tasks that are not terminated

   type Master_Info is record
      Server : Thread_Server_Index;
      Frame  : Word_Type;
      Scope  : Scope_Number;
   end record;
   package Master_Vectors is new Ada.Containers.Vectors
     (Positive, Master_Info);
   Masters : Master_Vectors.Vector;
   --  The T@Master objects (see ada_strict.y), which mark the scopes that
   --  tasks created by allocators belong to

   type Call_Mode is (Simple, Conditional, Timed);

   type Server_Tasking_Info is record
      Acting       : Object_Ptr;
      --  The task on behalf of which the server executes
      Helper       : Object_Ptr;
      --  Set if the server executes a triggering statement
      Has_New      : Boolean := False;
      --  Whether there are tasks to be bound
      Has_Master   : Boolean := False;
      --  Whether there is a T@Master to be bound
      Is_Awaiting  : Boolean := False;
      Defer        : Natural := 0;
      --  Abort is deferred if this is not zero
      Aborted      : Boolean := False;
      --  The task executed by the server has been aborted
      Current_Call : Call_Ptr;
      --  The call whose entry body is being executed
      Meeting      : Rendezvous_Ptr;
      --  The rendezvous whose accept body is being executed
      Building     : Selection;
      --  The select statement being evaluated
      Mode         : Call_Mode := Simple;
      Deadline     : Time := Time_Last;
      Was_Selected : Boolean := True;
      --  These concern timed and conditional entry calls
      Region       : Region_Ptr;
      --  The innermost asynchronous select statement
   end record;

   Info : array (Thread_Server_Index) of Server_Tasking_Info;

   Env_Task : constant Object_Ptr := new Object_Info'
     (Is_Task => True, State => Running, Server => Main_Thread_Server_Index,
      others => <>);

   Num_Created : Word_Type := 0;
   Is_In_Use : Boolean := False;
   pragma Atomic (Is_In_Use);

   function In_Use return Boolean is (Is_In_Use);

   procedure Note_Use;
   --  Note that the program has tasks.  The front end has set Tasks_Are_Used
   --  already in the interpreter, but nobody has in a compiled program.

   procedure Note_Use is
   begin
      Is_In_Use := True;
      Tasks_Are_Used := True;
   end Note_Use;

   function Acting (Server : Thread_Server_Index) return Object_Ptr is
     (if Info (Server).Acting = null then Env_Task
      else Info (Server).Acting);

   function Meetings (Server_Index : Thread_Server_Index) return Origin_Array
   is
      --  The accepting servers wait, so this does not change
      Meeting : constant Rendezvous_Ptr := Info (Server_Index).Meeting;
   begin
      if Meeting = null then
         return (1 .. 0 => <>);
      else
         return Origin'(Meeting.Server, Meeting.Serial)
           & Meetings (Meeting.Server);
      end if;
   end Meetings;

   function Creations (Server_Index : Thread_Server_Index) return Origin_Array
   is
      function Creations_Of (T : Object_Ptr) return Origin_Array;

      function Creations_Of (T : Object_Ptr) return Origin_Array is
         Server : constant Server_Or_None :=
           (if T = null then 0
            elsif T.Region /= null then T.Region.Server
            else T.Creator_Server);
      begin
         if Server = 0 then
            return (1 .. 0 => <>);
         else
            return Origin'(Server, T.Serial) & Creations_Of (T.Creator);
         end if;
      end Creations_Of;
   begin
      return Creations_Of
        (if Info (Server_Index).Helper /= null then Info (Server_Index).Helper
         else Acting (Server_Index));
   end Creations;

   function Helper_Region (Server : Thread_Server_Index) return Region_Ptr is
     (if Info (Server).Helper = null then null
      else Info (Server).Helper.Region);
   --  Return the select statement if the server executes its triggering
   --  statement

   function Is_For_Program (Object : Object_Ptr) return Boolean is
     (Is_Compiling and then Object.Is_Task and then Object.State = Created
      and then Object.Frame = 0);
   --  Return True if this is a library-level task that the compiler has
   --  created while it elaborated a library package.  The program will create
   --  it again and activate it; see Recreate_Parts.

   procedure Check_Not_For_Program
     (Context : in out Exec_Context; Object : Object_Ptr);
   --  Raise Program_Error if Is_For_Program (Object).  The compiler would wait
   --  forever for the task to accept a call.

   procedure Signal (Server : Server_Or_None);

   procedure Signal (Server : Server_Or_None) is
   begin
      if Server /= 0 then
         Wakeups (Server).Signal;
      end if;
   end Signal;

   function Address_To_Word (Ptr : Word_Ptr) return Word_Type is
     (Word_Type (System.Storage_Elements.To_Integer (Ptr.all'Address)));

   function New_Id (Object : Object_Ptr) return Word_Type;

   function New_Id (Object : Object_Ptr) return Word_Type is
   begin
      Objects.Append (Object);
      Object.Id := Word_Type (Objects.Length);
      return Object.Id;
   end New_Id;

   function To_Object
     (Context : in out Exec_Context; Id : Word_Type) return Object_Ptr;

   function To_Object
     (Context : in out Exec_Context; Id : Word_Type) return Object_Ptr
   is
      Result : Object_Ptr;
   begin
      Monitor.Seize;
      if Id in 1 .. Word_Type (Objects.Length) then
         Result := Objects (Positive (Id));
      end if;
      Monitor.Release;
      if Result = null then
         Raise_Predefined_Exception
           (Context, Program_Failure, "null task or protected object");
      end if;
      return Result;
   end To_Object;

   procedure Raise_Tasking_Error
     (Context : in out Exec_Context; Msg : String);
   pragma No_Return (Raise_Tasking_Error);

   procedure Raise_Tasking_Error
     (Context : in out Exec_Context; Msg : String) is
   begin
      Raise_Predefined_Exception (Context, Tasking_Failure, Msg);
   end Raise_Tasking_Error;

   procedure Check_Not_For_Program
     (Context : in out Exec_Context; Object : Object_Ptr) is
   begin
      if Is_For_Program (Object) then
         Raise_Predefined_Exception
           (Context, Program_Failure,
            "the compiler elaborates library packages, and cannot call an "
            & "entry of a library-level task");
      end if;
   end Check_Not_For_Program;

   ---------- Abort ----------

   procedure Update_Pending (Server : Thread_Server_Index);
   --  Set Abort_Pending

   procedure Update_Pending (Server : Thread_Server_Index) is
      Region : Region_Ptr := Info (Server).Region;
      Pending : Boolean := Info (Server).Aborted;
   begin
      while Region /= null and then not Pending loop
         Pending := Region.Is_Triggered;
         Region := Region.Outer;
      end loop;
      Abort_Pending (Server) := Pending
        or else (Info (Server).Meeting /= null
                 and then Info (Server).Meeting.Is_Aborted);
   end Update_Pending;

   function Task_Is_Aborted (Server : Thread_Server_Index) return Boolean is
     ((Info (Server).Aborted and then Info (Server).Defer = 0)
      or else
        --  The caller executes the accept body for the aborted task
        (Info (Server).Meeting /= null
         and then Info (Server).Meeting.Is_Aborted
         and then Info (Server).Defer = Info (Server).Meeting.Defer));
   --  Return True if the task has been aborted, and abort is not deferred

   function Must_Abort (Server : Thread_Server_Index) return Boolean;
   --  Return True if what the server executes has to be aborted now

   function Must_Abort (Server : Thread_Server_Index) return Boolean is
      Region : Region_Ptr;
   begin
      if not Abort_Pending (Server) or else Is_Aborting (Server) then
         return False;
      elsif Task_Is_Aborted (Server) then
         return True;
      end if;
      Region := Info (Server).Region;
      while Region /= null loop
         if Region.Is_Triggered and then Region.Defer = Info (Server).Defer
         then
            return True;
         end if;
         Region := Region.Outer;
      end loop;
      return False;
   end Must_Abort;

   procedure Check_Abort (Context : in out Exec_Context) is
   begin
      if Must_Abort (Context.Server_Index) then
         Is_Aborting (Context.Server_Index) := True;
         Raise_Abort (Context);
      end if;
   end Check_Abort;

   procedure Seize_Or_Abort (Context : in out Exec_Context);
   --  Seize the monitor, unless the task has been aborted

   procedure Seize_Or_Abort (Context : in out Exec_Context) is
   begin
      Check_Abort (Context);
      Monitor.Seize;
   end Seize_Or_Abort;

   procedure Wait_For_Signal
     (Server : Thread_Server_Index; Deadline : Time := Time_Last);
   --  Release the monitor, wait for a signal, and seize the monitor again.
   --  The caller has to check whether the deadline has passed.

   procedure Wait_For_Signal
     (Server : Thread_Server_Index; Deadline : Time := Time_Last) is
   begin
      Monitor.Release;
      if Deadline = Time_Last then
         Wakeups (Server).Wait;
      else
         select
            Wakeups (Server).Wait;
         or
            delay until Deadline;
         end select;
      end if;
      Monitor.Seize;
   end Wait_For_Signal;

   ---------- Executing code of the program ----------

   procedure Run
     (Context : in out Exec_Context; Code : Word_Type;
      Args : in out Word_Array);
   --  Call the operation with the given descriptor.  Any exception is
   --  propagated as Raised_In_Program.

   procedure Run
     (Context : in out Exec_Context; Code : Word_Type;
      Args : in out Word_Array)
   is
      Copy : aliased Word_Array := Args & Word_Array'(1 .. 1 => 0);
      --  There is at least one element
      Shifted : Exec_Context := Context;
   begin
      --  Leave the parameters of the built-in alone
      Shifted.Start_Callee_Locals := 100;
      Call_Through_Operation_Desc_Exported
        (Shifted, Code, Copy (Copy'First)'Unchecked_Access);
      Args := Copy (Copy'First .. Copy'Last - 1);
   exception
      when Raised_In_Program =>
         raise;
      when E : others =>
         --  A check of compiled code failed.  The callers have to release locks
         --  and to end rendezvous, for which they handle Raised_In_Program.
         Raise_Failure_In_Program (Context, E);
   end Run;

   procedure Fail_Calls (Object : Object_Ptr);
   --  All callers of the entries get Tasking_Error or Program_Error

   procedure Fail_Calls (Object : Object_Ptr) is
   begin
      for Call of Object.Calls loop
         Call.State := Failed;
         Signal (Call.Server);
      end loop;
      Object.Calls.Clear;
   end Fail_Calls;

   ---------- Termination ----------

   function Belongs_To
     (T      : Object_Ptr;
      Server : Server_Or_None;
      Frame  : Word_Type := 0;
      Scope  : Scope_Number := 0)
      return Boolean is
   --  Return True if T belongs to an object of the server that is in the given
   --  scope or within it, or in any frame if Frame is 0.  If Server is 0,
   --  return True if T belongs to library level.
     (T.State not in Created | Terminated
      and then
        (if Server = 0 then T.Frame = 0
         else T.Frame /= 0 and then T.Master_Server = Server
           and then
             (Frame = 0
              or else (T.Frame = Frame and then T.Scope >= Scope))));

   function All_Quiet
     (Server : Server_Or_None;
      Frame  : Word_Type := 0;
      Scope  : Scope_Number := 0)
      return Boolean;
   --  Return True if all tasks that belong there could terminate

   function All_Quiet
     (Server : Server_Or_None;
      Frame  : Word_Type := 0;
      Scope  : Scope_Number := 0)
      return Boolean is
   begin
      return
        (for all T of Tasks =>
           not Belongs_To (T, Server, Frame, Scope)
           or else
             ((T.State = Completed
               or else (T.Accepting /= null
                        and then T.Accepting.Choices.Terminates))
              and then All_Quiet (T.Server)));
   end All_Quiet;

   procedure Terminate_All
     (Server : Server_Or_None;
      Frame  : Word_Type := 0;
      Scope  : Scope_Number := 0);

   procedure Terminate_All
     (Server : Server_Or_None;
      Frame  : Word_Type := 0;
      Scope  : Scope_Number := 0) is
   begin
      for T of Tasks loop
         if Belongs_To (T, Server, Frame, Scope)
           and then not T.Must_Terminate
         then
            T.Must_Terminate := True;
            Terminate_All (T.Server);
            if T.Accepting /= null then
               Signal (T.Accepting.Server);
            end if;
         end if;
      end loop;
   end Terminate_All;

   procedure Wake_Masters;
   --  Have the servers that wait for the termination of tasks check again

   procedure Wake_Masters is
   begin
      for S in Info'Range loop
         if Info (S).Is_Awaiting then
            Signal (S);
         end if;
      end loop;
   end Wake_Masters;

   procedure Await_Tasks
     (Me     : Thread_Server_Index;
      Server : Server_Or_None;
      Frame  : Word_Type := 0;
      Scope  : Scope_Number := 0);

   procedure Await_Tasks
     (Me     : Thread_Server_Index;
      Server : Server_Or_None;
      Frame  : Word_Type := 0;
      Scope  : Scope_Number := 0)
   is
      Outer : constant Boolean := Info (Me).Is_Awaiting;
      I : Natural := Tasks.First_Index;
   begin
      Monitor.Seize;
      --  Forget the tasks that have not been activated
      while I <= Tasks.Last_Index loop
         declare
            T : constant Object_Ptr := Tasks (I);
         begin
            if T.State = Created and then Server /= 0
              and then T.Creator_Server = Server
              and then T.Is_Bound
              and then
                (Frame = 0
                 or else (T.Frame = Frame and then T.Scope >= Scope))
            then
               T.State := Terminated;
               Fail_Calls (T);
               Tasks.Delete (I);
            else
               I := I + 1;
            end if;
         end;
      end loop;

      Info (Me).Is_Awaiting := True;
      while (for some T of Tasks => Belongs_To (T, Server, Frame, Scope)) loop
         if All_Quiet (Server, Frame, Scope) then
            Terminate_All (Server, Frame, Scope);
         end if;
         Wait_For_Signal (Me);
      end loop;
      Info (Me).Is_Awaiting := Outer;
      Monitor.Release;
   end Await_Tasks;

   procedure Await
     (Context : in out Exec_Context;
      Frame   : Word_Type;
      Scope   : Scope_Number)
   is
      Me : constant Thread_Server_Index := Context.Server_Index;
      I : Natural;
   begin
      if Is_In_Use then
         Await_Tasks (Me, Me, Frame, Scope);
         Monitor.Seize;
         I := Masters.Last_Index;
         while I > 0 loop
            if Masters (I).Server = Me and then Masters (I).Frame = Frame
              and then Masters (I).Scope >= Scope
            then
               Masters.Delete (I);
            end if;
            I := I - 1;
         end loop;
         Monitor.Release;
      end if;
   end Await;

   procedure Finish_Main (Context : in out Exec_Context) is
   begin
      if Is_In_Use then
         Await_Tasks (Context.Server_Index, 0);
      end if;
   end Finish_Main;

   ---------- Creation and activation ----------

   procedure Finish_Task (T : Object_Ptr; Failed : Boolean);

   procedure Finish_Task (T : Object_Ptr; Failed : Boolean) is
   begin
      Monitor.Seize;
      if T.State = Activating then
         T.Failed := Failed;
         Signal (T.Activator);
      end if;
      T.State := Terminated;
      Fail_Calls (T);
      for I in 1 .. Tasks.Last_Index loop
         if Tasks (I) = T then
            Tasks.Delete (I);
            exit;
         end if;
      end loop;
      Wake_Masters;
      Monitor.Release;
   end Finish_Task;

   type Runner;
   type Runner_Ptr is access Runner;
   task type Runner is
      --  Executes one task body after the other
      pragma Storage_Size (Server_Stack_Size);
      entry Start (T : Object_Ptr; Self : Runner_Ptr);
   end Runner;

   package Runner_Vectors is new Ada.Containers.Vectors
     (Positive, Runner_Ptr);
   Free_Runners : Runner_Vectors.Vector;
   Num_Runners : Natural := 0;

   task body Runner is
      My_Index : Thread_Server_Index;
      My_Task  : Object_Ptr;
      My_Runner : Runner_Ptr;
      Failed   : Boolean;
   begin
      Become_Server (My_Index);
      loop
         select
            accept Start (T : Object_Ptr; Self : Runner_Ptr) do
               My_Task := T;
               My_Runner := Self;
               T.Server := My_Index;
               Info (My_Index) :=
                 (Acting => (if T.Region = null then T else T.Creator),
                  Helper => (if T.Region = null then null else T),
                  Aborted => T.Is_Aborted, others => <>);
               Is_Aborting (My_Index) := False;
               Is_Task_Server (My_Index) := True;
               Abort_Pending (My_Index) := T.Is_Aborted;
            end Start;
         or
            terminate;
         end select;

         begin
            Invoke_Task_Body
              (My_Task.Code, Word_Ptr_To_Word (My_Task.Self'Access),
               My_Index, Failed);
         exception
            when others =>
               Failed := True;
         end;
         Abort_Pending (My_Index) := False;

         if My_Task.Region /= null then
            declare
               Region : Region_Info renames My_Task.Region.all;
               Is_Cancelled : constant Boolean := Is_Aborting (My_Index);
            begin
               if Failed and then not Is_Cancelled then
                  Region.Excep := Copy_To_Global
                    (Current_Exception (My_Index), My_Index);
                  Region.Excep_Raised := True;
               end if;
               Monitor.Seize;
               Region.Is_Finished := True;
               Region.Is_Triggered := not Is_Cancelled;
               Update_Pending (Region.Server);
               Signal (Region.Server);
               Monitor.Release;
            end;
         end if;

         Monitor.Seize;
         if My_Task.State = Activating then
            My_Task.Failed := True;
         end if;
         if My_Task.State = Running then
            My_Task.State := Completed;
         end if;
         Fail_Calls (My_Task);
         Wake_Masters;
         Monitor.Release;
         Await_Tasks (My_Index, My_Index);
         Finish_Task (My_Task, Failed);

         Monitor.Seize;
         Free_Runners.Append (My_Runner);
         Monitor.Release;
      end loop;
   end Runner;

   procedure Start (Context : in out Exec_Context; T : Object_Ptr);
   --  Give the task a server

   procedure Start (Context : in out Exec_Context; T : Object_Ptr) is
      R : Runner_Ptr;
      Is_New : Boolean := False;
   begin
      Monitor.Seize;
      if not Free_Runners.Is_Empty then
         R := Free_Runners.Last_Element;
         Free_Runners.Delete_Last;
      elsif Num_Runners < Max_Thread_Servers - 15 then
         Num_Runners := Num_Runners + 1;
         Is_New := True;
      end if;
      T.State := (if R /= null or Is_New then Activating else Terminated);
      T.Activator := Context.Server_Index;
      Monitor.Release;
      if Is_New then
         R := new Runner;
      elsif R = null then
         Raise_Predefined_Exception
           (Context, Storage_Failure, "too many tasks");
      end if;
      R.Start (T, Self => R);
   end Start;

   procedure Activate
     (Context : in out Exec_Context; List : Object_Vectors.Vector);
   --  Activate the tasks, and wait for that to be done

   procedure Activate
     (Context : in out Exec_Context; List : Object_Vectors.Vector)
   is
      Me : constant Thread_Server_Index := Context.Server_Index;
   begin
      if List.Is_Empty then
         return;
      end if;
      for T of List loop
         if T.State = Created then
            Start (Context, T);
         end if;
      end loop;
      Monitor.Seize;
      while (for some T of List => T.State = Activating) loop
         Wait_For_Signal (Me);
      end loop;
      Monitor.Release;
      if (for some T of List => T.Failed) then
         Raise_Tasking_Error (Context, "activation of a task failed");
      end if;
   end Activate;

   procedure Bind
     (Server_Index : Thread_Server_Index;
      Frame        : Word_Type;
      Scope        : Scope_Number) is
   begin
      if Info (Server_Index).Has_New then
         Monitor.Seize;
         for T of Tasks loop
            if T.State = Created and then not T.Is_Bound
              and then T.Creator_Server = Server_Index
            then
               T.Is_Bound := True;
               T.Frame := Frame;
               T.Scope := Scope;
               T.Master_Server := Server_Index;
            end if;
         end loop;
         Info (Server_Index).Has_New := False;
         Monitor.Release;
      end if;
      if Info (Server_Index).Has_Master then
         if Frame /= 0 then
            Monitor.Seize;
            Masters.Append ((Server_Index, Frame, Scope));
            Monitor.Release;
         end if;
         Info (Server_Index).Has_Master := False;
      end if;
   end Bind;

   procedure Activate_New (Context : in out Exec_Context) is
      Me : constant Thread_Server_Index := Context.Server_Index;
      List : Object_Vectors.Vector;
   begin
      if not Info (Me).Has_New then
         return;
      end if;
      Monitor.Seize;
      for T of Tasks loop
         if T.State = Created and then not T.Is_Bound
           and then T.Creator_Server = Me
         then
            --  The task belongs to the scope of its type, whose stack frame
            --  is the static link of the body
            declare
               Link : constant Word_Type := Fetch_Word
                 (Virtual_To_Physical_Address (T.Code),
                  Large_Obj_Header_Size + 2);
            begin
               T.Is_Bound := True;
               T.Frame := 0;
               T.Scope := 0;
               T.Master_Server := 0;
               for M of Masters loop
                  if M.Frame = Link
                    and then (T.Frame = 0 or else M.Scope < T.Scope)
                  then
                     T.Frame := M.Frame;
                     T.Scope := M.Scope;
                     T.Master_Server := M.Server;
                  end if;
               end loop;
            end;
            if not Is_For_Program (T) then
               List.Append (T);
            end if;
         end if;
      end loop;
      Info (Me).Has_New := False;
      Monitor.Release;
      Activate (Context, List);
   end Activate_New;

   procedure Start_Main (Context : in out Exec_Context) is
      List : Object_Vectors.Vector;
   begin
      if Is_In_Use then
         Monitor.Seize;
         for T of Tasks loop
            if T.State = Created then
               T.Is_Bound := True;
               List.Append (T);
            end if;
         end loop;
         Monitor.Release;
         Activate (Context, List);
      end if;
   end Start_Main;

   ---------- Library-level objects of compiled programs ----------

   type Parts_Info is (Computing, Absent, Present);

   package Parts_Maps is new Ada.Containers.Ordered_Maps
     (Strings.U_String_Index, Parts_Info, Strings."<");
   package Value_Maps is new Ada.Containers.Ordered_Maps
     (Word_Type, Boolean);

   Types_With_Parts : Parts_Maps.Map;
   --  Indexed by the name of the type
   Recreated : Value_Maps.Map;
   --  The tasks and protected objects that have a new number

   --  All of this is used only by the environment task, before it starts other
   --  tasks.

   Lock_Type_Name   : constant String := "A2X.Core.Tasking.Lock";
   Handle_Type_Name : constant String := "A2X.Core.Tasking.Handle";

   function Is_Named
     (Type_Desc : Type_Descriptor_Ptr; Name : String) return Boolean is
     (Type_Desc /= null
      and then Strings.To_String
        (Type_Descriptor_Ops.Skip_Over_Op_Map (Type_Desc).Name) = Name);

   function Type_Has_Parts
     (Type_Desc : Type_Descriptor_Ptr; Is_Outermost : Boolean := True)
      return Boolean;
   --  Return True if objects of the type might have parts that are tasks or
   --  protected objects

   function Type_Has_Parts
     (Type_Desc : Type_Descriptor_Ptr; Is_Outermost : Boolean := True)
      return Boolean
   is
      Actual : Non_Op_Map_Type_Ptr;
      Name   : Strings.U_String_Index;
      Result : Boolean := False;
   begin
      if Type_Desc = null then
         return False;
      elsif Is_Named (Type_Desc, Lock_Type_Name)
        or else Is_Named (Type_Desc, Handle_Type_Name)
      then
         return True;
      elsif Is_Small (Type_Desc) then
         return False;
      end if;
      Actual := Type_Descriptor_Ops.Skip_Over_Op_Map (Type_Desc);
      if Actual.Is_Polymorphic then
         return True;
      end if;
      Name := Strings.Index (Actual.Name);
      if Types_With_Parts.Contains (Name) then
         return Types_With_Parts (Name) = Present;
      end if;

      Types_With_Parts.Insert (Name, Computing);
      if Actual.Type_Kind = Basic_Array_Kind then
         Result := Type_Has_Parts (Basic_Array_Comp_Type (Actual), False);
      elsif Actual.Type_Kind = Normal_Kind and then Actual.Components /= null
      then
         Result := (for some Comp of Actual.Components.all =>
                      not Comp.Is_By_Ref
                        and then Type_Has_Parts (Comp.Type_Desc, False));
      end if;
      if Result then
         Types_With_Parts (Name) := Present;
      elsif Is_Outermost then
         Types_With_Parts (Name) := Absent;
      else
         --  The answer might depend on one of the outer types
         Types_With_Parts.Delete (Name);
      end if;
      return Result;
   end Type_Has_Parts;

   function Is_Object (Value : Word_Type) return Boolean is
     (Value /= 0 and then not Is_Special_Large_Value (Value)
      and then not Is_Large_Null (Value));

   function Has_Parts (Value : Word_Type) return Boolean is
     (Is_Object (Value)
      and then Type_Has_Parts (Large_Obj_Type_Desc (Value)));

   procedure Find_Tasks
     (Context : in out Exec_Context; Object : Word_Ptr;
      List : in out Object_Vectors.Vector);
   --  Append the new tasks that are parts of Object to List

   procedure Find_Tasks
     (Context : in out Exec_Context; Object : Word_Ptr;
      List : in out Object_Vectors.Vector)
   is
      Value     : constant Word_Type := Object.all;
      Type_Desc : Non_Op_Map_Type_Ptr;
      Num_Parts : Natural;
      First     : Offset_Within_Area := Large_Obj_Header_Size;

      function Nth_Part (I : Positive) return Word_Ptr is
        (Virtual_To_Physical_Address
           (Value + (First + Offset_Within_Area (I) - 1)));
   begin
      if not Has_Parts (Value) then
         return;
      end if;
      Type_Desc := Type_Descriptor_Ops.Skip_Over_Op_Map
        (Large_Obj_Type_Desc (Value));
      if Type_Desc.Type_Kind = Basic_Array_Kind then
         Num_Parts := Natural (Nth_Part (1).all);
         First := First + 1;
      elsif Type_Desc.Is_Polymorphic then
         Num_Parts := 1;
      else
         Num_Parts := Type_Desc.Num_Components;
      end if;

      for I in 1 .. Num_Parts loop
         if Type_Desc.Type_Kind = Basic_Array_Kind
           or else Type_Desc.Is_Polymorphic
         then
            Find_Tasks (Context, Nth_Part (I), List);
         elsif Type_Desc.Components (I).Is_By_Ref then
            null;
         elsif I > 1
           and then Is_Named
             (Type_Desc.Components (I).Type_Desc, Handle_Type_Name)
         then
            --  The number of a task comes before Handle@
            if Nth_Part (I - 1).all /= 0 then
               declare
                  T : constant Object_Ptr :=
                    To_Object (Context, Nth_Part (I - 1).all);
               begin
                  if T.State = Created and then not T.Is_Bound then
                     List.Append (T);
                  end if;
               end;
            end if;
         elsif not Is_Small (Type_Desc.Components (I).Type_Desc)
           and then Type_Has_Parts (Type_Desc.Components (I).Type_Desc)
         then
            Find_Tasks (Context, Nth_Part (I), List);
         end if;
      end loop;
   end Find_Tasks;

   procedure Bind_Parts
     (Context : in out Exec_Context;
      Object  : Word_Ptr;
      Frame   : Word_Type;
      Scope   : Scope_Number;
      Server  : Thread_Server_Index)
   is
      Me : constant Thread_Server_Index := Context.Server_Index;
      List : Object_Vectors.Vector;
   begin
      if not Info (Me).Has_New then
         return;
      end if;
      Find_Tasks (Context, Object, List);
      Monitor.Seize;
      for T of List loop
         T.Is_Bound := True;
         T.Frame := Frame;
         T.Scope := Scope;
         T.Master_Server := Server;
      end loop;
      Info (Me).Has_New :=
        (for some T of Tasks =>
           T.State = Created and then not T.Is_Bound
             and then T.Creator_Server = Me);
      Monitor.Release;
      Activate (Context, List);
   end Bind_Parts;

   procedure Recreate_Parts
     (Context : in out Exec_Context; Object : Word_Ptr)
   is
      Me        : constant Thread_Server_Index := Context.Server_Index;
      Value     : constant Word_Type := Object.all;
      Type_Desc : Non_Op_Map_Type_Ptr;
      Num_Parts : Natural;
      First     : Offset_Within_Area := Large_Obj_Header_Size;

      function Nth_Part (I : Positive) return Word_Ptr is
        (Virtual_To_Physical_Address
           (Value + (First + Offset_Within_Area (I) - 1)));

      procedure Recreate_Task (Id : Word_Ptr);
      --  Object is a task whose number is in Id

      procedure Recreate_Task (Id : Word_Ptr) is
         Code : constant Word_Type := Library_Task_Body
           (Context, Type_Desc.Name);
         T : Object_Ptr;
      begin
         if Code = 0 then
            --  There is no such body in the program
            Id.all := 0;
            return;
         end if;
         T := new Object_Info'
           (Is_Task => True, Code => Code, Creator => Acting (Me),
            Creator_Server => Me, others => <>);
         Note_Use;
         Monitor.Seize;
         Id.all := New_Id (T);
         Num_Created := Num_Created + Word_Type'(1);
         T.Number := Num_Created;
         Tasks.Append (T);
         Monitor.Release;
         T.Self := Copy_To_Global (Value, Me);
      end Recreate_Task;
   begin
      if not Has_Parts (Value) or else Recreated.Contains (Value) then
         return;
      end if;
      Recreated.Insert (Value, True);
      Type_Desc := Type_Descriptor_Ops.Skip_Over_Op_Map
        (Large_Obj_Type_Desc (Value));
      if Type_Desc.Type_Kind = Basic_Array_Kind then
         Num_Parts := Natural (Nth_Part (1).all);
         First := First + 1;
      elsif Type_Desc.Is_Polymorphic then
         Num_Parts := 1;
      else
         Num_Parts := Type_Desc.Num_Components;
      end if;

      for I in 1 .. Num_Parts loop
         if Type_Desc.Type_Kind = Basic_Array_Kind
           or else Type_Desc.Is_Polymorphic
         then
            Recreate_Parts (Context, Nth_Part (I));
         elsif Type_Desc.Components (I).Is_By_Ref then
            null;
         elsif I > 1
           and then Is_Named
             (Type_Desc.Components (I).Type_Desc, Lock_Type_Name)
         then
            --  The number of a protected object comes before Lock@
            Monitor.Seize;
            Nth_Part (I - 1).all := New_Id
              (new Object_Info (Is_Task => False));
            Monitor.Release;
         elsif I > 1
           and then Is_Named
             (Type_Desc.Components (I).Type_Desc, Handle_Type_Name)
         then
            --  The number of a task comes before Handle@
            Recreate_Task (Nth_Part (I - 1));
         elsif not Is_Small (Type_Desc.Components (I).Type_Desc)
           and then Type_Has_Parts (Type_Desc.Components (I).Type_Desc)
         then
            Recreate_Parts (Context, Nth_Part (I));
         end if;
      end loop;
   end Recreate_Parts;

   function Nth_Library_Task (Index : Positive) return Library_Task is
      Seen  : Parts_Maps.Map;
      Count : Natural := 0;
   begin
      for T of Tasks loop
         if T.State = Created and then T.Frame = 0
           and then Is_Object (T.Self)
         then
            declare
               Type_Desc : constant Non_Op_Map_Type_Ptr :=
                 Type_Descriptor_Ops.Skip_Over_Op_Map
                   (Large_Obj_Type_Desc (T.Self));
               Name : constant Strings.U_String_Index :=
                 Strings.Index (Type_Desc.Name);
            begin
               if not Seen.Contains (Name) then
                  Seen.Insert (Name, Present);
                  Count := Count + 1;
                  if Count = Index then
                     return (Type_Desc, T.Code);
                  end if;
               end if;
            end;
         end if;
      end loop;
      return (others => <>);
   end Nth_Library_Task;

   ---------- Protected actions ----------

   procedure Lock
     (Context : in out Exec_Context; Object : Object_Ptr);

   procedure Lock
     (Context : in out Exec_Context; Object : Object_Ptr)
   is
      Me : constant Thread_Server_Index := Context.Server_Index;
   begin
      Seize_Or_Abort (Context);
      if Object.Locked_By = Me then
         Monitor.Release;
         Raise_Predefined_Exception
           (Context, Program_Failure,
            "external call on the current protected object");
      elsif Object.Locked_By = 0 then
         Object.Locked_By := Me;
      else
         Object.Waiting.Append (Me);
         while Object.Locked_By /= Me loop
            Wait_For_Signal (Me);
         end loop;
      end if;
      Info (Me).Defer := Info (Me).Defer + 1;
      Monitor.Release;
   end Lock;

   function Barrier_Is_Open
     (Context : in out Exec_Context; Call : Call_Ptr;
      Failed : out Boolean) return Boolean;

   function Barrier_Is_Open
     (Context : in out Exec_Context; Call : Call_Ptr;
      Failed : out Boolean) return Boolean
   is
      Args : Word_Array := (0, Call.Self, Call.Family);
   begin
      Failed := False;
      Run (Context, Call.Barrier, Args);
      return Args (Args'First) /= 0;
   exception
      when Raised_In_Program =>
         Failed := True;
         return False;
   end Barrier_Is_Open;

   procedure End_Action
     (Context : in out Exec_Context; Object : Object_Ptr);
   --  Select one of the queued calls whose barrier is open, and transfer the
   --  lock to it.  If there is none, release the lock.

   procedure End_Action
     (Context : in out Exec_Context; Object : Object_Ptr)
   is
      Me : constant Thread_Server_Index := Context.Server_Index;
      Next : Call_Ptr;
      Last : Call_Ptr;
      --  The last call that was tried
      Failed : Boolean;
   begin
      loop
         --  Find the first call for the next entry
         Monitor.Seize;
         Next := null;
         for Call of Object.Calls loop
            if (Last = null
                or else Call.Index > Last.Index
                or else (Call.Index = Last.Index
                           and then Call.Family > Last.Family))
              and then
                (Next = null
                 or else Call.Index < Next.Index
                 or else (Call.Index = Next.Index
                            and then Call.Family < Next.Family))
            then
               Next := Call;
            end if;
         end loop;
         Monitor.Release;
         exit when Next = null;

         Last := Next;
         if Barrier_Is_Open (Context, Next, Failed) then
            Monitor.Seize;
            if Next.State = Queued then
               for I in 1 .. Object.Calls.Last_Index loop
                  if Object.Calls (I) = Next then
                     Object.Calls.Delete (I);
                     exit;
                  end if;
               end loop;
               Next.State := Selected;
               Info (Me).Defer := Info (Me).Defer - 1;
               Info (Next.Server).Defer := Info (Next.Server).Defer + 1;
               Object.Locked_By := Next.Server;
               Signal (Next.Server);
               Monitor.Release;
               return;
            end if;
            Monitor.Release;
            Last := null;  --  Start over, since the call was cancelled
         elsif Failed then
            Monitor.Seize;
            Fail_Calls (Object);
            Monitor.Release;
         end if;
      end loop;

      Monitor.Seize;
      Info (Me).Defer := Info (Me).Defer - 1;
      if Object.Waiting.Is_Empty then
         Object.Locked_By := 0;
      else
         Object.Locked_By := Object.Waiting.First_Element;
         Object.Waiting.Delete_First;
         Signal (Object.Locked_By);
      end if;
      Monitor.Release;
   end End_Action;

   ---------- Entry calls ----------

   procedure Choose
     (Item : in out Accept_Info; Call : Call_Ptr; Chosen : out Boolean);
   --  Accept the call if the statement has an open alternative for it

   procedure Choose
     (Item : in out Accept_Info; Call : Call_Ptr; Chosen : out Boolean) is
   begin
      Chosen := False;
      for Alt of Item.Choices.Accepts loop
         if Alt.Index = Call.Index and then Alt.Family = Call.Family then
            Chosen := True;
            Item.Meeting := new Rendezvous_Info'
              (Server => Item.Server, others => <>);
            Item.Number := Alt.Number;
            Call.Rendezvous := Item.Meeting;
            Call.Code := Alt.Code;
            Call.State := Selected;
            exit;
         end if;
      end loop;
   end Choose;

   procedure Remove (Call : Call_Ptr);
   --  Remove a call from its queue

   procedure Remove (Call : Call_Ptr) is
   begin
      for I in 1 .. Call.Object.Calls.Last_Index loop
         if Call.Object.Calls (I) = Call then
            Call.Object.Calls.Delete (I);
            exit;
         end if;
      end loop;
   end Remove;

   procedure Wait_For_Selection
     (Context : in out Exec_Context; Call : Call_Ptr; Mode : Call_Mode;
      Deadline : Time; Is_Cancelled, Is_Aborted : out Boolean);
   --  Wait until the call is no longer queued.  The monitor is held.

   procedure Wait_For_Selection
     (Context : in out Exec_Context; Call : Call_Ptr; Mode : Call_Mode;
      Deadline : Time; Is_Cancelled, Is_Aborted : out Boolean)
   is
      Me : constant Thread_Server_Index := Context.Server_Index;
   begin
      Is_Cancelled := False;
      Is_Aborted := False;
      while Call.State = Queued loop
         if Call.Can_Abort and then Must_Abort (Me) then
            Is_Aborted := True;
         elsif Mode = Conditional
           or else (Mode = Timed and then Clock >= Deadline)
         then
            Is_Cancelled := True;
         end if;
         if Is_Aborted or Is_Cancelled then
            Remove (Call);
            exit;
         end if;
         Wait_For_Signal (Me, (if Mode = Timed then Deadline else Time_Last));
      end loop;
   end Wait_For_Selection;

   procedure Execute_Call
     (Context : in out Exec_Context; Call : Call_Ptr;
      Args : in out Word_Array);
   --  Perform an entry call.  Args has the parameters of the entry body.

   procedure Execute_Call
     (Context : in out Exec_Context; Call : Call_Ptr;
      Args : in out Word_Array)
   is
      Me : constant Thread_Server_Index := Context.Server_Index;
      Mode : Call_Mode := Info (Me).Mode;
      Deadline : constant Time := Info (Me).Deadline;
      Is_Locked, Is_Cancelled, Is_Aborted, Is_Chosen : Boolean := False;
      Object : Object_Ptr;
      Self_Index : constant Offset_Within_Chunk := Args'First;
      --  The parameter after it is the index of the entry family
   begin
      Info (Me).Mode := Simple;
      Info (Me).Was_Selected := True;
      Call.Caller := Acting (Me);
      Call.Server := Me;
      loop
         Object := Call.Object;
         Check_Not_For_Program (Context, Object);
         Call.State := Queued;
         Call.Is_Requeued := False;
         if Object.Is_Task then
            Seize_Or_Abort (Context);
            if Object.State in Completed | Terminated
              or else Object.Is_Aborted
            then
               Monitor.Release;
               Raise_Tasking_Error (Context, "the called task is completed");
            end if;
            if Object.Accepting /= null and then not Object.Must_Terminate
            then
               Choose (Object.Accepting.all, Call, Is_Chosen);
               if Is_Chosen then
                  Signal (Object.Accepting.Server);
                  Object.Accepting := null;
               end if;
            end if;
            if Call.State = Queued then
               Object.Calls.Append (Call);
            end if;
         else
            if not Is_Locked then
               Lock (Context, Object);
            end if;
            Monitor.Seize;
            Object.Calls.Append (Call);
            Monitor.Release;
            End_Action (Context, Object);
            Monitor.Seize;
         end if;

         if Helper_Region (Me) /= null and then Call.State = Queued then
            Helper_Region (Me).Is_Waiting := True;
            Signal (Helper_Region (Me).Server);
         end if;
         Wait_For_Selection
           (Context, Call, Mode, Deadline, Is_Cancelled, Is_Aborted);
         Monitor.Release;

         if Is_Cancelled or Is_Aborted then
            if not Object.Is_Task then
               --  The barriers might depend on the number of calls
               Info (Me).Defer := Info (Me).Defer + 1;
               Lock (Context, Object);
               Info (Me).Defer := Info (Me).Defer - 1;
               End_Action (Context, Object);
            end if;
            if Is_Aborted then
               Check_Abort (Context);
            end if;
            Info (Me).Was_Selected := False;
            return;
         elsif Call.State = Failed then
            if Object.Is_Task then
               Raise_Tasking_Error (Context, "the called task is completed");
            else
               Raise_Predefined_Exception
                 (Context, Program_Failure, "exception in an entry barrier");
            end if;
         end if;

         --  Execute the entry body.  A timed call can no longer time out
         --  unless it is requeued with abort.
         declare
            Was_Acting : constant Object_Ptr := Info (Me).Acting;
            Was_Task_Server : constant Boolean := Is_Task_Server (Me);
            Excep : Word_Type := Null_Virtual_Address;
            Excep_Raised : Boolean := False;
            Meeting : constant Rendezvous_Ptr := Call.Rendezvous;
            Outer_Meeting : constant Rendezvous_Ptr := Info (Me).Meeting;
            Was_Aborted : Boolean := False;
         begin
            Call.Outer := Info (Me).Current_Call;
            Info (Me).Current_Call := Call;
            Args (Self_Index) := Call.Self;
            Args (Self_Index + 1) := Call.Family;
            if Object.Is_Task then
               Info (Me).Acting := Object;
               Info (Me).Defer := Info (Me).Defer + 1;
               Monitor.Seize;
               Meeting.Defer := Info (Me).Defer;
               Meeting.Caller := Me;
               Info (Me).Meeting := Meeting;
               Update_Pending (Me);
               Monitor.Release;
            end if;
            begin
               Check_Abort (Context);
               Run (Context, Call.Code, Args);
            exception
               when Raised_In_Program =>
                  Excep_Raised := True;
                  Excep := Current_Exception (Me);
            end;
            Info (Me).Current_Call := Call.Outer;
            Info (Me).Acting := Was_Acting;
            Is_Task_Server (Me) := Was_Task_Server;

            if Object.Is_Task then
               Info (Me).Defer := Info (Me).Defer - 1;
               Monitor.Seize;
               Info (Me).Meeting := Outer_Meeting;
               Update_Pending (Me);
               Monitor.Release;
               Was_Aborted := Meeting.Is_Aborted;
               if Was_Aborted then
                  Is_Aborting (Me) := False;
                  Excep_Raised := False;
               end if;
               if Excep_Raised then
                  Meeting.Excep := Copy_To_Global (Excep, Me);
               end if;
               Monitor.Seize;
               Meeting.Excep_Raised := Excep_Raised;
               Meeting.Is_Done := True;
               Signal (Meeting.Server);
               Monitor.Release;
               Is_Locked := False;
            elsif not Call.Is_Requeued or else Call.Object /= Object
              or else Excep_Raised
            then
               End_Action (Context, Object);
               Is_Locked := False;
            else
               Is_Locked := True;
            end if;

            if Was_Aborted then
               Check_Abort (Context);
               Raise_Tasking_Error (Context, "the called task was aborted");
            elsif Excep_Raised then
               Set_Current_Exception (Me, Excep);
               raise Raised_In_Program;
            end if;
         end;
         exit when not Call.Is_Requeued;
         if not Call.Can_Abort then
            Mode := Simple;
         end if;
      end loop;
      Check_Abort (Context);
   end Execute_Call;

   ---------- Accepting ----------

   function Accept_Call
     (Context : in out Exec_Context; Has_Else : Boolean) return Word_Type;
   --  Execute a selective accept, and return the number of the alternative.
   --  Return 0 for the "else" part.

   function Accept_Call
     (Context : in out Exec_Context; Has_Else : Boolean) return Word_Type
   is
      Me : constant Thread_Server_Index := Context.Server_Index;
      T : constant Object_Ptr := Acting (Me);
      Item : aliased Accept_Info :=
        (Server => Me, Choices => Info (Me).Building, others => <>);
      Is_Chosen : Boolean := False;
      Position : Natural := 0;
      Meeting : Rendezvous_Ptr;
   begin
      if Item.Choices.Accepts.Is_Empty and then not Has_Else
        and then not Item.Choices.Has_Delay
        and then not Item.Choices.Terminates
      then
         Raise_Predefined_Exception
           (Context, Program_Failure, "all guards are closed");
      end if;
      Seize_Or_Abort (Context);
      T.Must_Terminate := False;
      for I in 1 .. T.Calls.Last_Index loop
         Choose (Item, T.Calls (I), Is_Chosen);
         if Is_Chosen then
            Position := I;
            exit;
         end if;
      end loop;

      if Position > 0 then
         Signal (T.Calls (Position).Server);
         T.Calls.Delete (Position);
      elsif not Has_Else then
         T.Accepting := Item'Unchecked_Access;
         if Item.Choices.Terminates then
            Wake_Masters;
         end if;
         while Item.Meeting = null loop
            if Must_Abort (Me) then
               T.Accepting := null;
               Monitor.Release;
               Check_Abort (Context);
            elsif T.Must_Terminate then
               T.Accepting := null;
               Monitor.Release;
               Info (Me).Aborted := True;
               Abort_Pending (Me) := True;
               Info (Me).Defer := 0;
               Check_Abort (Context);
            elsif Item.Choices.Has_Delay
              and then Clock >= Item.Choices.Deadline
            then
               T.Accepting := null;
               exit;
            end if;
            Wait_For_Signal (Me, Item.Choices.Deadline);
         end loop;
      end if;

      Meeting := Item.Meeting;
      if Meeting = null then
         Monitor.Release;
         return (if Has_Else then 0 else Item.Choices.Delay_Number);
      end if;

      --  Wait for the end of the rendezvous
      while not Meeting.Is_Done loop
         Wait_For_Signal (Me);
      end loop;
      Monitor.Release;
      if Meeting.Excep_Raised then
         declare
            Excep : Word_Type := Meeting.Excep;
         begin
            Raise_Exception_Occurrence (Context, Excep);
         end;
      end if;
      Check_Abort (Context);
      return Item.Number;
   end Accept_Call;

   ---------- Asynchronous select ----------

   procedure Run_Asynchronous
     (Context : in out Exec_Context; Trigger, Abortable : Word_Type;
      Is_Triggered : out Boolean);

   procedure Run_Asynchronous
     (Context : in out Exec_Context; Trigger, Abortable : Word_Type;
      Is_Triggered : out Boolean)
   is
      Me : constant Thread_Server_Index := Context.Server_Index;
      Region : constant Region_Ptr := new Region_Info'
        (Server => Me, Outer => Info (Me).Region, Defer => Info (Me).Defer,
         others => <>);
      Helper : constant Object_Ptr := new Object_Info'
        (Is_Task => True, Code => Trigger, Region => Region,
         Creator => Acting (Me), others => <>);
      Args : Word_Array := (1 => 0);

      procedure Cancel;
      --  Stop the triggering statement, and wait until it is finished

      procedure Cancel is
      begin
         Monitor.Seize;
         if not Region.Is_Finished then
            Helper.Is_Aborted := True;
            if Helper.Server /= 0 then
               Info (Helper.Server).Aborted := True;
               Update_Pending (Helper.Server);
               Signal (Helper.Server);
            end if;
         end if;
         while not Region.Is_Finished loop
            Wait_For_Signal (Me);
         end loop;
         Info (Me).Region := Region.Outer;
         Update_Pending (Me);
         Monitor.Release;
      end Cancel;
   begin
      Check_Abort (Context);
      Note_Use;
      Start (Context, Helper);
      Monitor.Seize;
      while not Region.Is_Waiting and then not Region.Is_Finished loop
         Wait_For_Signal (Me);
      end loop;
      Info (Me).Region := Region;
      Update_Pending (Me);
      Monitor.Release;

      if not Region.Is_Finished then
         begin
            Run (Context, Abortable, Args);
         exception
            when Raised_In_Program =>
               if Is_Aborting (Me) and then not Task_Is_Aborted (Me)
                 and then Region.Is_Triggered
               then
                  Is_Aborting (Me) := False;
               else
                  declare
                     Excep : constant Word_Type := Current_Exception (Me);
                     Was_Aborting : constant Boolean := Is_Aborting (Me);
                  begin
                     Is_Aborting (Me) := False;
                     Cancel;
                     Is_Aborting (Me) := Was_Aborting;
                     Set_Current_Exception (Me, Excep);
                  end;
                  raise;
               end if;
         end;
      end if;
      Cancel;
      Is_Triggered := Region.Is_Triggered;
      if Region.Excep_Raised then
         declare
            Excep : Word_Type := Region.Excep;
         begin
            Raise_Exception_Occurrence (Context, Excep);
         end;
      end if;
      Check_Abort (Context);
   end Run_Asynchronous;

   ---------- Built-ins ----------

   subtype Type_Ptr is Non_Op_Map_Type_Ptr;

   function To_Time_Span (Nanos : Word_Type) return Time_Span is
     (if Nanos <= 0 then Time_Span_Zero
      elsif Nanos > 10 ** 9 * 86_400 * 365 then Seconds (86_400 * 365)
      else To_Time_Span (Duration (Nanos / 10 ** 9)
        + Duration (Nanos rem 10 ** 9) / 10 ** 9));

   procedure New_Protected
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, New_Protected, "_psc_new_protected");
   --  func New_Protected() -> Integer

   procedure New_Protected
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr) is
      Object : constant Object_Ptr := new Object_Info (Is_Task => False);
   begin
      Monitor.Seize;
      Store_Word (Params, 0, New_Id (Object));
      Monitor.Release;
   end New_Protected;

   procedure New_Master
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, New_Master, "_psc_new_task_master");
   --  func New_Master() -> Integer

   procedure New_Master
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr) is
   begin
      Info (Context.Server_Index).Has_Master := True;
      Note_Use;
      Store_Word (Params, 0, 0);
   end New_Master;

   procedure New_Task
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, New_Task, "_psc_new_task");
   --  func New_Task(Code : func(var Self : T)) -> Integer

   procedure New_Task
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      Me : constant Thread_Server_Index := Context.Server_Index;
      T : constant Object_Ptr := new Object_Info'
        (Is_Task => True,
         Code => Copy_To_Global (Fetch_Word (Params, 1), Me),
         Creator => Acting (Me), Creator_Server => Me, others => <>);
   begin
      Note_Use;
      Monitor.Seize;
      Store_Word (Params, 0, New_Id (T));
      Num_Created := Num_Created + Word_Type'(1);
      T.Number := Num_Created;
      Tasks.Append (T);
      Info (Me).Has_New := True;
      Monitor.Release;
   end New_Task;

   procedure Set_Self
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Set_Self, "_psc_task_set_self");
   --  proc Set_Self(Id : Integer; Self : T)

   procedure Set_Self
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      T : constant Object_Ptr :=
        To_Object (Context, Fetch_Word (Params, 0));
   begin
      T.Self := Copy_To_Global
        (Fetch_Word (Params, 1), Context.Server_Index);
   end Set_Self;

   procedure Get_Mark
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Get_Mark, "_psc_task_mark");
   --  func Mark() -> Integer
   --  Return the number of tasks created so far

   procedure Get_Mark
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr) is
   begin
      Note_Use;  --  Tasks are about to be created
      Store_Word (Params, 0, Num_Created);
   end Get_Mark;

   procedure Activate_Tasks
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Activate_Tasks, "_psc_task_activate");
   --  proc Activate(Mark : Integer)
   --  Activate the tasks that were created after the given mark was obtained

   procedure Activate_Tasks
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      List : Object_Vectors.Vector;
      Me : constant Thread_Server_Index := Context.Server_Index;
      Mark : constant Word_Type := Fetch_Word (Params, 0);
   begin
      if Is_In_Use and then Num_Created > Mark then
         Monitor.Seize;
         for T of Tasks loop
            if T.State = Created and then T.Creator_Server = Me
              and then T.Number > Mark
              and then not Is_For_Program (T)
            then
               List.Append (T);
            end if;
         end loop;
         Monitor.Release;
         Activate (Context, List);
      end if;
   end Activate_Tasks;

   procedure Activated
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Activated, "_psc_task_activated");
   --  proc Activated()
   --  The declarations of the task body have been elaborated

   procedure Activated
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      T : constant Object_Ptr := Acting (Context.Server_Index);
   begin
      Monitor.Seize;
      if T.State = Activating then
         T.State := Running;
         Signal (T.Activator);
      end if;
      Monitor.Release;
      Check_Abort (Context);
   end Activated;

   procedure Task_Entry_Call
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Task_Entry_Call, "_psc_task_entry_call");
   --  proc (Count, Id, Index, Family : Integer; Self : T; X ...)
   --  Count is the number of parameters from Self on

   procedure Task_Entry_Call
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      Count : constant Offset_Within_Area :=
        Offset_Within_Area (Fetch_Word (Params, 0));
      Args  : Word_Array (1 .. Count);
      Object : constant Object_Ptr :=
        To_Object (Context, Fetch_Word (Params, 1));
      Call  : constant Call_Ptr := new Call_Info'
        (Server => Context.Server_Index,
         Object => Object,
         Index  => Fetch_Word (Params, 2),
         Family => Fetch_Word (Params, 3),
         Self   => Fetch_Word (Params, 4),
         others => <>);
   begin
      for I in Args'Range loop
         Args (I) := Fetch_Word (Params, 3 + I);
      end loop;
      Execute_Call (Context, Call, Args);
   end Task_Entry_Call;

   procedure Protected_Entry_Call
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Protected_Entry_Call, "_psc_protected_entry_call");
   --  proc (Code; Barrier; Count, Id, Index, Family : Integer; Self; X ...)

   procedure Protected_Entry_Call
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      Count : constant Offset_Within_Area :=
        Offset_Within_Area (Fetch_Word (Params, 2));
      Args  : Word_Array (1 .. Count);
      Object : constant Object_Ptr :=
        To_Object (Context, Fetch_Word (Params, 3));
      Call  : constant Call_Ptr := new Call_Info'
        (Server  => Context.Server_Index,
         Code    => Fetch_Word (Params, 0),
         Barrier => Fetch_Word (Params, 1),
         Object  => Object,
         Index   => Fetch_Word (Params, 4),
         Family  => Fetch_Word (Params, 5),
         Self    => Fetch_Word (Params, 6),
         others  => <>);
   begin
      for I in Args'Range loop
         Args (I) := Fetch_Word (Params, 5 + I);
      end loop;
      Execute_Call (Context, Call, Args);
   end Protected_Entry_Call;

   procedure Protected_Action
     (Context : in out Exec_Context; Object : Object_Ptr;
      Code : Word_Type; Args : in out Word_Array);

   procedure Protected_Action
     (Context : in out Exec_Context; Object : Object_Ptr;
      Code : Word_Type; Args : in out Word_Array)
   is
      Me : constant Thread_Server_Index := Context.Server_Index;
   begin
      Lock (Context, Object);
      begin
         Run (Context, Code, Args);
      exception
         when Raised_In_Program =>
            declare
               Excep : constant Word_Type := Current_Exception (Me);
            begin
               End_Action (Context, Object);
               Set_Current_Exception (Me, Excep);
            end;
            raise;
      end;
      End_Action (Context, Object);
      Check_Abort (Context);
   end Protected_Action;

   procedure Protected_Call
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Protected_Call, "_psc_protected_call");
   --  proc (Code; Count, Id : Integer; Self; X ...)

   procedure Protected_Call
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      Count : constant Offset_Within_Area :=
        Offset_Within_Area (Fetch_Word (Params, 1));
      Args  : Word_Array (1 .. Count);
   begin
      for I in Args'Range loop
         Args (I) := Fetch_Word (Params, 2 + I);
      end loop;
      Protected_Action
        (Context, To_Object (Context, Fetch_Word (Params, 2)),
         Fetch_Word (Params, 0), Args);
   end Protected_Call;

   procedure Protected_Function
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Protected_Function, "_psc_protected_function");
   --  func (Code; Count, Id : Integer; Self; X ...) -> Result

   procedure Protected_Function
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      Count : constant Offset_Within_Area :=
        Offset_Within_Area (Fetch_Word (Params, 2));
      Args  : Word_Array (0 .. Count);
   begin
      Args (0) := Fetch_Word (Params, 0);
      for I in 1 .. Count loop
         Args (I) := Fetch_Word (Params, 3 + I);
      end loop;
      Protected_Action
        (Context, To_Object (Context, Fetch_Word (Params, 3)),
         Fetch_Word (Params, 1), Args);
      Store_Word (Params, 0, Args (0));
   end Protected_Function;

   procedure Requeue_Call
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Requeue_Call, "_psc_protected_requeue");
   --  proc (Code; Barrier; Id, Index, Family : Integer;
   --        With_Abort : Boolean; Self)
   --  The current entry body has to return after this

   procedure Requeue_Call
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      Call : constant Call_Ptr := Info (Context.Server_Index).Current_Call;
   begin
      Call.Object := To_Object (Context, Fetch_Word (Params, 2));
      Call.Code := Fetch_Word (Params, 0);
      Call.Barrier := Fetch_Word (Params, 1);
      Call.Index := Fetch_Word (Params, 3);
      Call.Family := Fetch_Word (Params, 4);
      Call.Can_Abort := Fetch_Word (Params, 5) /= 0;
      Call.Self := Fetch_Word (Params, 6);
      if not Call.Object.Is_Task then
         --  These belong to the region of the frame that is about to be left
         Call.Code := Copy_To_Global (Call.Code, Context.Server_Index);
         Call.Barrier := Copy_To_Global (Call.Barrier, Context.Server_Index);
      end if;
      Call.Is_Requeued := True;
   end Requeue_Call;

   procedure Requeue_On_Task
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Requeue_On_Task, "_psc_task_requeue");
   --  proc (Id, Index, Family : Integer; With_Abort : Boolean; Self)

   procedure Requeue_On_Task
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      Call : constant Call_Ptr := Info (Context.Server_Index).Current_Call;
   begin
      Call.Object := To_Object (Context, Fetch_Word (Params, 0));
      Call.Index := Fetch_Word (Params, 1);
      Call.Family := Fetch_Word (Params, 2);
      Call.Can_Abort := Fetch_Word (Params, 3) /= 0;
      Call.Self := Copy_To_Global
        (Fetch_Word (Params, 4), Context.Server_Index);
      Call.Is_Requeued := True;
   end Requeue_On_Task;

   procedure Accept_Only
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Accept_Only, "_psc_task_accept_one");
   --  proc Accept_One()

   procedure Accept_Only
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      Ignore : Word_Type;
   begin
      Ignore := Accept_Call (Context, Has_Else => False);
   end Accept_Only;

   procedure Begin_Select
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Begin_Select, "_psc_task_begin_select");
   --  proc Begin_Select()

   procedure Begin_Select
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr) is
   begin
      Info (Context.Server_Index).Building := (others => <>);
   end Begin_Select;

   procedure Open_Accept
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Open_Accept, "_psc_task_open_accept");
   --  proc (Code; Index, Family, Number : Integer)

   procedure Open_Accept
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr) is
   begin
      Info (Context.Server_Index).Building.Accepts.Append
        (Alternative'
           (Code   => Copy_To_Global
              (Fetch_Word (Params, 0), Context.Server_Index),
            Index  => Fetch_Word (Params, 1),
            Family => Fetch_Word (Params, 2),
            Number => Fetch_Word (Params, 3)));
   end Open_Accept;

   procedure Open_Delay
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Open_Delay, "_psc_task_open_delay");
   --  proc Open_Delay(D : Duration; Number : Integer)

   procedure Open_Delay
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      Building : Selection renames Info (Context.Server_Index).Building;
      Deadline : constant Time :=
        Clock + To_Time_Span (Fetch_Word (Params, 0));
   begin
      if not Building.Has_Delay or else Deadline < Building.Deadline then
         Building.Has_Delay := True;
         Building.Deadline := Deadline;
         Building.Delay_Number := Fetch_Word (Params, 1);
      end if;
   end Open_Delay;

   procedure Open_Terminate
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Open_Terminate, "_psc_task_open_terminate");
   --  proc Open_Terminate()

   procedure Open_Terminate
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr) is
   begin
      Info (Context.Server_Index).Building.Terminates := True;
   end Open_Terminate;

   procedure Accept_One
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Accept_One, "_psc_task_accept_call");
   --  func Accept_Call(Has_Else : Boolean) -> Integer

   procedure Accept_One
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr) is
   begin
      Store_Word
        (Params, 0,
         Accept_Call (Context, Has_Else => Fetch_Word (Params, 1) /= 0));
   end Accept_One;

   procedure Delay_For
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Delay_For, "_psc_task_delay");
   --  proc Delay_For(D : Duration)

   procedure Delay_For
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      Me : constant Thread_Server_Index := Context.Server_Index;
      Deadline : constant Time :=
        Clock + To_Time_Span (Fetch_Word (Params, 0));
   begin
      Seize_Or_Abort (Context);
      if Helper_Region (Me) /= null
        and then Fetch_Word (Params, 0) > 0
      then
         Helper_Region (Me).Is_Waiting := True;
         Signal (Helper_Region (Me).Server);
      end if;
      while Clock < Deadline and then not Must_Abort (Me) loop
         Wait_For_Signal (Me, Deadline);
      end loop;
      Monitor.Release;
      Check_Abort (Context);
      delay 0.0;
   end Delay_For;

   procedure Begin_Timed_Call
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Begin_Timed_Call, "_psc_task_begin_timed_call");
   --  proc Begin_Timed_Call(D : Duration)

   procedure Begin_Timed_Call
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      My_Info : Server_Tasking_Info renames Info (Context.Server_Index);
   begin
      My_Info.Mode := Timed;
      My_Info.Deadline :=
        Clock + To_Time_Span (Fetch_Word (Params, 0));
      My_Info.Was_Selected := True;
   end Begin_Timed_Call;

   procedure Begin_Conditional_Call
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Begin_Conditional_Call, "_psc_task_begin_conditional_call");
   --  proc Begin_Conditional_Call()

   procedure Begin_Conditional_Call
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      My_Info : Server_Tasking_Info renames Info (Context.Server_Index);
   begin
      My_Info.Mode := Conditional;
      My_Info.Was_Selected := True;
   end Begin_Conditional_Call;

   procedure Call_Completed
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Call_Completed, "_psc_task_call_completed");
   --  func Call_Completed() -> Boolean

   procedure Call_Completed
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      My_Info : Server_Tasking_Info renames Info (Context.Server_Index);
   begin
      Store_Word (Params, 0, Boolean'Pos (My_Info.Was_Selected));
      My_Info.Mode := Simple;
      My_Info.Was_Selected := True;
   end Call_Completed;

   procedure Asynchronous
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Asynchronous, "_psc_task_asynchronous");
   --  func Asynchronous(Trigger, Abortable : func()) -> Boolean

   procedure Asynchronous
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      Result : Boolean;
   begin
      Run_Asynchronous
        (Context, Fetch_Word (Params, 1), Fetch_Word (Params, 2),
         Result);
      Store_Word (Params, 0, Boolean'Pos (Result));
   end Asynchronous;

   procedure Count_Calls
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Count_Calls, "_psc_task_count");
   --  func Count(Id, Index, Family : Integer) -> Integer

   procedure Count_Calls
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      Object : constant Object_Ptr :=
        To_Object (Context, Fetch_Word (Params, 1));
      Result : Word_Type := 0;
   begin
      Monitor.Seize;
      for Call of Object.Calls loop
         if Call.Index = Fetch_Word (Params, 2)
           and then Call.Family = Fetch_Word (Params, 3)
         then
            Result := Result + Word_Type'(1);
         end if;
      end loop;
      Monitor.Release;
      Store_Word (Params, 0, Result);
   end Count_Calls;

   procedure Is_Callable
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Is_Callable, "_psc_task_callable");
   --  func Callable(Id : Integer) -> Boolean

   procedure Is_Callable
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      T : constant Object_Ptr :=
        To_Object (Context, Fetch_Word (Params, 1));
   begin
      Store_Word
        (Params, 0, Boolean'Pos (T.State not in Completed | Terminated
           and then not T.Is_Aborted));
   end Is_Callable;

   procedure Is_Terminated
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Is_Terminated, "_psc_task_terminated");
   --  func Terminated(Id : Integer) -> Boolean

   procedure Is_Terminated
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      T : constant Object_Ptr :=
        To_Object (Context, Fetch_Word (Params, 1));
   begin
      Store_Word (Params, 0, Boolean'Pos (T.State = Terminated));
   end Is_Terminated;

   procedure Current_Task
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Current_Task, "_psc_task_current");
   --  func Current() -> Integer

   procedure Current_Task
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr) is
   begin
      Store_Word (Params, 0, Acting (Context.Server_Index).Id);
   end Current_Task;

   procedure Entry_Caller
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Entry_Caller, "_psc_task_caller");
   --  func Caller() -> Integer

   procedure Entry_Caller
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      Call : constant Call_Ptr := Info (Context.Server_Index).Current_Call;
   begin
      Store_Word
        (Params, 0,
         (if Call = null then Acting (Context.Server_Index).Id
          else Call.Caller.Id));
   end Entry_Caller;

   procedure Abort_With_Dependents (T : Object_Ptr);

   procedure Abort_With_Dependents (T : Object_Ptr) is
   begin
      if T.State = Terminated or else T.Is_Aborted then
         return;
      end if;
      T.Is_Aborted := True;
      if T.State = Created then
         T.State := Terminated;
         Fail_Calls (T);
         return;
      end if;
      if T.Server /= 0 then
         Info (T.Server).Aborted := True;
         Update_Pending (T.Server);
         Signal (T.Server);
         --  The caller executes the accept body
         for S in Info'Range loop
            if Info (S).Meeting /= null
              and then Info (S).Acting = T
            then
               Info (S).Meeting.Is_Aborted := True;
               Update_Pending (S);
               Signal (S);
            end if;
         end loop;
         for D of Tasks loop
            if Belongs_To (D, T.Server, 0) then
               Abort_With_Dependents (D);
            end if;
         end loop;
      end if;
      Fail_Calls (T);
   end Abort_With_Dependents;

   procedure Abort_Task
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Abort_Task, "_psc_task_abort");
   --  proc Abort_Task(Id : Integer)

   procedure Abort_Task
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      T : constant Object_Ptr :=
        To_Object (Context, Fetch_Word (Params, 0));
   begin
      Monitor.Seize;
      Abort_With_Dependents (T);
      Monitor.Release;
      Check_Abort (Context);
   end Abort_Task;

   procedure Is_Active
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Is_Active, "_psc_task_is_active");
   --  func Is_Active(Id : Integer) -> Boolean

   procedure Is_Active
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      T : constant Object_Ptr :=
        To_Object (Context, Fetch_Word (Params, 1));
   begin
      Store_Word
        (Params, 0, Boolean'Pos (T.State not in Created | Activating));
   end Is_Active;

   procedure Set_Priority
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Set_Priority, "_psc_task_set_priority");
   --  proc Set(Id, Priority : Integer)

   procedure Set_Priority
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr) is
   begin
      To_Object (Context, Fetch_Word (Params, 0)).Priority :=
        Fetch_Word (Params, 1);
   end Set_Priority;

   procedure Get_Priority
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Get_Priority, "_psc_task_get_priority");
   --  func Get(Id : Integer) -> Integer

   procedure Get_Priority
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      T : constant Object_Ptr :=
        To_Object (Context, Fetch_Word (Params, 1));
   begin
      Store_Word (Params, 0, T.Priority);
   end Get_Priority;

   procedure Get_Clock
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr);
   pragma Export (Ada, Get_Clock, "_psc_task_clock");
   --  func Clock() -> Integer
   --  Return the time of Ada.Real_Time.Clock in nanoseconds

   procedure Get_Clock
     (Context : in out Exec_Context; Params : Word_Ptr;
      Static_Link : Type_Ptr)
   is
      Count : Seconds_Count;
      Rest  : Time_Span;
   begin
      Split (Clock, Count, Rest);
      Store_Word
        (Params, 0,
         Word_Type (Count) * 10 ** 9
           + Word_Type (To_Duration (Rest) * 10 ** 9));
   end Get_Clock;

   procedure Register_Builtins is
      use PSC.Strings;
      Ignore : Word_Type;
   begin
      Ignore := New_Id (Env_Task);
      Abort_Checker := Check_Abort'Access;
      Register_Builtin
        (String_Lookup ("#new_protected"), New_Protected'Access);
      Register_Builtin
        (String_Lookup ("#new_task_master"), New_Master'Access);
      Register_Builtin
        (String_Lookup ("#new_task"), New_Task'Access);
      Register_Builtin
        (String_Lookup ("#task_set_self"), Set_Self'Access);
      Register_Builtin
        (String_Lookup ("#task_mark"), Get_Mark'Access);
      Register_Builtin
        (String_Lookup ("#task_activate"), Activate_Tasks'Access);
      Register_Builtin
        (String_Lookup ("#task_activated"), Activated'Access);
      Register_Builtin
        (String_Lookup ("#task_entry_call"), Task_Entry_Call'Access);
      Register_Builtin
        (String_Lookup ("#protected_entry_call"), Protected_Entry_Call'Access);
      Register_Builtin
        (String_Lookup ("#protected_call"), Protected_Call'Access);
      Register_Builtin
        (String_Lookup ("#protected_function"), Protected_Function'Access);
      Register_Builtin
        (String_Lookup ("#protected_requeue"), Requeue_Call'Access);
      Register_Builtin
        (String_Lookup ("#task_requeue"), Requeue_On_Task'Access);
      Register_Builtin
        (String_Lookup ("#task_accept_one"), Accept_Only'Access);
      Register_Builtin
        (String_Lookup ("#task_begin_select"), Begin_Select'Access);
      Register_Builtin
        (String_Lookup ("#task_open_accept"), Open_Accept'Access);
      Register_Builtin
        (String_Lookup ("#task_open_delay"), Open_Delay'Access);
      Register_Builtin
        (String_Lookup ("#task_open_terminate"), Open_Terminate'Access);
      Register_Builtin
        (String_Lookup ("#task_accept_call"), Accept_One'Access);
      Register_Builtin
        (String_Lookup ("#task_delay"), Delay_For'Access);
      Register_Builtin
        (String_Lookup ("#task_begin_timed_call"), Begin_Timed_Call'Access);
      Register_Builtin
        (String_Lookup ("#task_begin_conditional_call"),
         Begin_Conditional_Call'Access);
      Register_Builtin
        (String_Lookup ("#task_call_completed"), Call_Completed'Access);
      Register_Builtin
        (String_Lookup ("#task_asynchronous"), Asynchronous'Access);
      Register_Builtin
        (String_Lookup ("#task_count"), Count_Calls'Access);
      Register_Builtin
        (String_Lookup ("#task_callable"), Is_Callable'Access);
      Register_Builtin
        (String_Lookup ("#task_terminated"), Is_Terminated'Access);
      Register_Builtin
        (String_Lookup ("#task_current"), Current_Task'Access);
      Register_Builtin
        (String_Lookup ("#task_caller"), Entry_Caller'Access);
      Register_Builtin
        (String_Lookup ("#task_abort"), Abort_Task'Access);
      Register_Builtin
        (String_Lookup ("#task_is_active"), Is_Active'Access);
      Register_Builtin
        (String_Lookup ("#task_set_priority"), Set_Priority'Access);
      Register_Builtin
        (String_Lookup ("#task_get_priority"), Get_Priority'Access);
      Register_Builtin
        (String_Lookup ("#task_clock"), Get_Clock'Access);
   end Register_Builtins;

end PSC.Interpreter.Tasking;
