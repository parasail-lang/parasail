--  Global'Class
procedure Overriding_Calls is

   package P is
      A, B : Integer := 0;

      type Root is tagged null record;
      procedure Op (X : Root)
        with Global => null, Global'Class => in out A;

      type Good is new Root with null record;
      overriding procedure Op (X : Good) with Global => in out A;

      type Bad is new Root with null record;
      overriding procedure Op (X : Bad) with Global => in out B;  --  ERROR

      procedure Static (X : Root) with Global => null;
      procedure Dispatch (X : Root'Class) with Global => in out A;
      procedure Dispatch_Null (X : Root'Class) with Global => null;
   end P;

   package body P is
      procedure Op (X : Root) is null;
      procedure Op (X : Good) is
      begin
         A := A + 1;
      end Op;
      procedure Op (X : Bad) is
      begin
         B := B + 1;
      end Op;

      procedure Static (X : Root) is
      begin
         Op (X);
      end Static;

      procedure Dispatch (X : Root'Class) is
      begin
         Op (X);
      end Dispatch;

      procedure Dispatch_Null (X : Root'Class) is
      begin
         Op (X);                                           --  ERROR
      end Dispatch_Null;
   end P;
begin
   null;
end Overriding_Calls;
