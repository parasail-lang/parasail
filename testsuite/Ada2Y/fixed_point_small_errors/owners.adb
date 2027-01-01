procedure Owners is
   --  Small is only for ordinary fixed point types, and only once
   type Dec is delta 0.01 digits 6
     with Small => 0.001;                                   --  ERROR
   type Int is range 1 .. 10
     with Small => 0.1;                                     --  ERROR
   type Flt is digits 6;
   for Flt'Small use 0.1;                                   --  ERROR
   type Base is delta 0.5 range 0.0 .. 10.0;
   subtype Sub is Base range 0.0 .. 5.0;
   for Sub'Small use 0.1;                                   --  ERROR
   type Twice is delta 0.5 range 0.0 .. 10.0;
   for Twice'Small use 0.1;
   for Twice'Small use 0.2;                                 --  ERROR
   type Both is delta 0.5 range 0.0 .. 10.0
     with Small => 0.1;
   for Both'Small use 0.1;                                  --  ERROR
   type Derived is new Base;
   for Derived'Small use 0.1;                               --  Warning

   procedure Inner is
      type Twice is delta 0.5 range 0.0 .. 10.0;
      for Twice'Small use 0.2;                              --  Another type
   begin
      null;
   end Inner;
begin
   Inner;
end Owners;
