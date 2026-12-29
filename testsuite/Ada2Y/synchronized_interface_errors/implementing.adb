--  An entry or protected subprogram has to keep what the aspects Nonblocking and
--  Global of the interface promise (RM 9.5 (54), 6.1.2)
procedure Implementing is
   package P is
      type Buffer is synchronized interface;
      procedure Set (B : in out Buffer; N : Integer) is abstract with Nonblocking;
      procedure Two (B : in out Buffer; N : Integer) is abstract with Global => null;
      Count : Integer := 0;
      protected type Cell is new Buffer with
         entry Set (N : Integer);                             --  Wrong
         procedure Two (N : Integer) with Global => in out Count;  --  Wrong
      end Cell;
      task type Tsk is new Buffer with
         entry Set (N : Integer);                             --  Wrong
      end Tsk;
      procedure Two (T : in out Tsk; N : Integer) with Global => in out Count;  -- Wrong
   end P;
   package body P is
      protected body Cell is
         entry Set (N : Integer) when True is begin null; end Set;
         procedure Two (N : Integer) is begin null; end Two;
      end Cell;
      task body Tsk is begin null; end Tsk;
      procedure Two (T : in out Tsk; N : Integer) is null;
   end P;
begin null; end Implementing;
