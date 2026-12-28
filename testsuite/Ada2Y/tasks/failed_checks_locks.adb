with Ada.Text_IO; use Ada.Text_IO;
--  A failed check in a protected action releases the lock
procedure Failed_Checks_Locks is
   Zero : Integer := 0;
   protected S is
      procedure Div;
      procedure Asserts;
      procedure Post_Bad with Post => Zero = 1;
      procedure Good;
   end S;
   protected body S is
      procedure Div is begin Zero := 1 / Zero; end Div;
      procedure Asserts is begin pragma Assert (Zero = 1); end Asserts;
      procedure Post_Bad is null;
      procedure Good is null;
   end S;
   procedure Try (P : access procedure) is
   begin
      begin P.all; exception when others => Put_Line ("raised"); end;
      S.Good;
      Put_Line ("good");
   exception when others => Put_Line ("locked");
   end Try;
   procedure P1 is begin S.Div; end P1;
   procedure P2 is begin S.Asserts; end P2;
   procedure P3 is begin S.Post_Bad; end P3;
begin
   Try (P1'Access);
   Try (P2'Access);
   Try (P3'Access);
end Failed_Checks_Locks;
