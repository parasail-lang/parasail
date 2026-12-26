package body Missing_End_Of_Body is
   procedure One is
   begin
      null;

   procedure Two is
   begin
      One;
   end Two;

   function Three return Integer is
   begin
      return 3;

   type Color is (Red, Green);
end Missing_End_Of_Body;
