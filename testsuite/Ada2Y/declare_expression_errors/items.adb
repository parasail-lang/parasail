procedure Items is
   package Prices is
      Tax : constant Integer := 20;
   end Prices;
   type Ref is access all Integer;
   A : aliased Integer := 0;
   R : Ref;
   N : Integer := 0;
begin
   N := (declare X : constant Integer := N; begin X + 1);
   N := (declare X : Integer := N; begin X);        --  a variable
   N := (declare subtype Small is Integer range 0 .. 9;  --  a subtype
         begin Small'Last);
   N := (declare use Prices; begin Tax);            --  a use clause
   N := (declare Two : constant := 2; begin Two);   --  a named number
   N := (declare E : exception; begin 2);           --  an exception
   N := (declare X : aliased constant Integer := N; begin X);   --  aliased
   R := (declare begin A'Access);                   --  Access
   N := (declare P : constant access Integer := R; begin P.all);
                                                    --  anonymous access
end Items;
