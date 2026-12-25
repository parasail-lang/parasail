with Report; use Report;
procedure Unhandled is
   Mine : exception;
   procedure P is begin raise Mine with "hello"; end P;
begin
   Comment ("start");
   P;
   Comment ("WRONG");
end Unhandled;
