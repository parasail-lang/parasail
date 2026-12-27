--  Bodies that refer to variables that the aspect leaves out
procedure Uses is

   package P is
      A, B : Integer := 0;

      procedure Set_A with Global => out A;
      procedure Swap  with Global => (in out A, B);
      function  Sum return Integer with Global => (in A, P);
      function  Pure_Sum (X : Integer) return Integer with Global => null;
      procedure Read_Only with Global => in all;
      procedure Not_Specified;

      type Action is access procedure with Global => in out A;
   end P;

   package body P is
      Hidden : Integer := 5;

      procedure Set_A is
      begin
         A := 1;
         B := 2;                                           --  ERROR
      end Set_A;

      procedure Swap is
         Old : constant Integer := A;
      begin
         A := B;
         B := Old;
      end Swap;

      function Sum return Integer is
        (A + Hidden
         + B);                                             --  ERROR

      function Pure_Sum (X : Integer) return Integer is
      begin
         return X + A;                                     --  ERROR
      end Pure_Sum;

      procedure Read_Only is
         X : Integer := A + B;
      begin
         X := X + 1;
         A := X;                                           --  ERROR
         Set_A;                                            --  ERROR
      end Read_Only;

      procedure Not_Specified is
      begin
         B := A;
         Read_Only;
      end Not_Specified;

      Good : constant Action := Set_A'Access;
      Bad  : constant Action := Swap'Access;               --  ERROR
   end P;
begin
   P.Not_Specified;
end Uses;
