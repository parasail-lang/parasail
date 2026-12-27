package body Tank.Gauge is
   function Show return Integer is (Level + Hidden);
   function Used return Integer is (Tank.Start - Tank.Level);

   procedure Fill (N : Integer) is
   begin
      Level := Level + N;
   end Fill;
end Tank.Gauge;
