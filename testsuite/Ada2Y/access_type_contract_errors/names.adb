--  Names in contracts that are not visible
procedure Names is
   type Act is access procedure (N : Integer) with Pre => M > 0;

   generic
      with procedure Work (N : Integer) with Pre => K > 0;
   package Shop is
      procedure Sell (N : Integer) with Pre => J > 0;
   end Shop;

   package body Shop is
      procedure Sell (N : Integer) is null;
   end Shop;

   procedure Plain (N : Integer) with Pre => I > 0;
   procedure Plain (N : Integer) is null;
begin
   null;
end Names;
