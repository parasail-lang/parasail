with Ada.Text_IO; use Ada.Text_IO;
procedure Abstract_Calls is
   package P is
      type Base is abstract tagged null record;
      procedure Go (B : in Base) is abstract;
      procedure Twice (B : in Base'Class);
   end P;
   package body P is
      procedure Twice (B : in Base'Class) is
      begin
         Go (B); B.Go;
      end Twice;
      
   end P;
   use P;
   package Q is
      type Kid is new Base with record N : Integer := 1; end record;
      overriding procedure Go (K : in Kid);
   end Q;
   package body Q is
      procedure Go (K : in Kid) is
      begin
         Put_Line ("kid");
      end Go;
   end Q;
   A : Q.Kid;
begin
   Twice (A);
end Abstract_Calls;
