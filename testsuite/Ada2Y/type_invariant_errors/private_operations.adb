--  An extension in a visible part must override an inherited private
--  operation if a class-wide invariant applies, RM 7.3.2 (6.1/5)
procedure Private_Operations is
   package Pkg is
      type A is tagged private with Type_Invariant'Class => Is_Good (A);
      function Is_Good (X : A) return Boolean;
      procedure Seen (X : in out A);
      type B is tagged private;
   private
      type A is tagged null record;
      type B is tagged null record;
      procedure Hidden (X : in out A);
      procedure Hidden (X : in out B);
      function Is_Good (X : A) return Boolean is (True);
      package Inner is
         type A1 is new A with null record;                       --  Error
         type A2 is new A with null record;
         overriding procedure Hidden (X : in out A2);
         type A3 is new A2 with null record;
         type A4 is abstract new A with private;                  --  Error
         type B1 is new B with null record;
         package Deeper is
            type A5 is new A with null record;                    --  Error
            type A6 is new A1 with null record;                   --  Error
         end Deeper;
      private
         type A4 is abstract new A with null record;
         type A7 is new A with null record;
      end Inner;
      type A8 is new A with null record;
   end Pkg;
   package body Pkg is
      procedure Seen (X : in out A) is null;
      procedure Hidden (X : in out A) is null;
      procedure Hidden (X : in out B) is null;
      package body Inner is
         procedure Hidden (X : in out A2) is null;
      end Inner;
      package In_Body is
         type A9 is new A with null record;                       --  Error
      end In_Body;
   end Pkg;
   package Outside is
      type A10 is new Pkg.A with null record;
   end Outside;
begin
   null;
end Private_Operations;
