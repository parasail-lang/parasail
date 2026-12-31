package Packages is
   type Hidden is private;
   procedure Call (F : Hidden; N : Integer);
   function Default return Hidden;

   type Ignored is access procedure (N : Integer);

   generic
      type T is private;
      Limit : Integer;
   package Handlers is
      type Handler is access procedure (Item : T; N : Integer)
        with Pre => N < Limit;
      procedure Run (H : Handler; Item : T; N : Integer);
   end Handlers;
private
   type Hidden is access procedure (N : Integer) with Pre => N > 1;
end Packages;
