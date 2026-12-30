--  Where the aspect cannot be given
procedure Places is
   package P is
      type R is record
         N : Integer := 0;
      end record with Default_Initial_Condition => True;          --  Error
      type I is range 1 .. 9
        with Default_Initial_Condition => True;                   --  Error
      type F is interface
        with Default_Initial_Condition => True;                   --  Error
      type T is private;
      subtype S is T
        with Default_Initial_Condition => True;                   --  Error
      type U (<>) is tagged private
        with Default_Initial_Condition => True;                   --  Error
      type V (<>) is private
        with Default_Initial_Condition => True;                   --  Error
   private
      type T is null record
        with Default_Initial_Condition => True;                   --  Error
      type U is tagged null record;
      type V is null record;
   end P;

   generic
      type E is private
        with Default_Initial_Condition => True;                   --  Fine
      type D is new P.T
        with Default_Initial_Condition => True;                   --  Fine
      type C is range <>
        with Default_Initial_Condition => True;                   --  Error
      type B (<>) is private
        with Default_Initial_Condition => True;                   --  Error
      type A is array (Positive range <>) of E
        with Default_Initial_Condition => True;                   --  Error
   package G is
   end G;
begin
   null;
end Places;
