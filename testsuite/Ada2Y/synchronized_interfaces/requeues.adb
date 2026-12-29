--  Requeue statements whose targets are procedures of synchronized
--  interfaces, and access to a task within its own body.
--  GNAT rejects the aspect of G.
with Ada.Text_IO; use Ada.Text_IO;
procedure Requeues is
   package A is
      type I is synchronized interface;
      procedure D (S : in out I) is abstract with Synchronization => By_Entry;
      procedure G (S : access I; N : in out Integer) is abstract
        with Synchronization => By_Entry;
      procedure O (S : in out I) is abstract with Synchronization => Optional;
      type J is synchronized interface and I;
      procedure H (S : in out J) is abstract with Synchronization => By_Entry;
      type K is task interface and J;
      overriding procedure D (S : in out K) is abstract;
   end A;
   task type T (Id : Integer) is new A.K with
      entry D;
      entry G (N : in out Integer);
      entry H;
      entry O;
   end T;
   type TRef is access all T;
   Self : TRef;
   task body T is
   begin
      Self := T'Unchecked_Access;
      accept D do Put_Line ("D" & Id'Image); end D;
      accept G (N : in out Integer) do Put_Line ("G"); N := N + 1; end G;
      accept H do Put_Line ("H"); end H;
   end T;
   V : aliased T (7);
   type R1 is access all A.I'Class;
   type R2 is access all A.J'Class;
   type R3 is access all A.K'Class;
   X1 : R1 := V'Unchecked_Access;
   X2 : R2 := V'Unchecked_Access;
   X3 : R3 := V'Unchecked_Access;
   protected P is
      entry D; 
      entry G (N : in out Integer);
      entry H;
   end P;
   protected body P is
      entry D when True is begin requeue X3.D; end D;
      entry G (N : in out Integer) when True is begin N := N + 10; requeue X1.G; end G;
      entry H when True is begin requeue X2.all.H; end H;
   end P;
   N : Integer := 5;
begin
   P.D; P.G (N); P.H;
   Put_Line (N'Image);
   delay 0.1;
   Put_Line (Boolean'Image (Self.all'Terminated) & Self.Id'Image);
   Self.D;
exception
   when Tasking_Error =>
      Put_Line ("the task has terminated");
end Requeues;
