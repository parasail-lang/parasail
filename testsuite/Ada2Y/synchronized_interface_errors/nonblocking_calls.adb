--  Calls through an interface in nonblocking subprograms (RM 9.5)
procedure Nonblocking_Calls is
   package P is
      type Buffer is synchronized interface;
      procedure Put (B : in out Buffer; N : Integer) is abstract
        with Synchronization => By_Entry;
      procedure Set (B : in out Buffer; N : Integer) is abstract
        with Synchronization => By_Protected_Procedure, Nonblocking;
      procedure Free (B : in out Buffer; N : Integer) is abstract
        with Nonblocking => False;
      protected type Cell is new Buffer with
         entry Put (N : Integer);
         procedure Set (N : Integer);  --  Wrong: not nonblocking
         procedure Free (N : Integer);
      private
         V : Integer := 0;
      end Cell;
   end P;
   package body P is
      protected body Cell is
         entry Put (N : Integer) when True is begin V := N; end Put;
         procedure Set (N : Integer) is begin V := N; end Set;
         procedure Free (N : Integer) is begin V := N; end Free;
      end Cell;
   end P;
   use P;
   procedure A (B : in out Buffer'Class) with Nonblocking;
   procedure A (B : in out Buffer'Class) is
   begin
      B.Set (1);          --  Right
      B.Put (1);          --  Wrong
      B.Free (1);         --  Wrong
   end A;
   procedure T (B : in out Buffer'Class) with Nonblocking;
   procedure T (B : in out Buffer'Class) is
   begin
      select              --  Wrong
         B.Put (1);       --  Wrong
      or
         delay 1.0;
      end select;
   end T;
   procedure C (B : in out Buffer'Class) with Nonblocking;
   procedure C (B : in out Buffer'Class) is
   begin
      select              --  Wrong
         B.Put (1);       --  Wrong
      else
         null;
      end select;
   end C;
   X : Cell;
begin
   A (X); T (X); C (X);
end Nonblocking_Calls;
