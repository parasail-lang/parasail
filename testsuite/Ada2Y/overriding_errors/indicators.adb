--  Overriding indicators, RM 8.3.1
procedure Indicators is
   package P is
      type Root is tagged null record;
      procedure A (X : Root);
      procedure B (X : Root; N : Integer);
      function  F (X : Root) return Boolean;

      type Child is new Root with null record;
      overriding procedure A (X : Child);                   --  Right
      not overriding procedure B (X : Child; N : Integer);  --  Wrong
      overriding procedure C (X : Child);                   --  Wrong
      not overriding procedure D (X : Child);               --  Right
      not overriding procedure B (X : Child; N : Float);    --  Right

      type Lock is limited interface;
      procedure Take (L : in out Lock) is abstract;
      procedure Wait (L : in out Lock; N : Integer) is null;

      protected type Mutex is new Lock with
         overriding procedure Take;                         --  Right
         not overriding entry Wait (N : Integer);           --  Wrong
         overriding entry Pass;                             --  Wrong
         not overriding procedure Drop;                     --  Right
      end Mutex;

      protected Plain is
         overriding procedure Take;                         --  Wrong
         not overriding procedure Drop;                     --  Right
      end Plain;

      task type Server is new Lock with
         overriding entry Take;                             --  Right
         not overriding entry Wait (N : Integer);           --  Wrong
      end Server;
   end P;
begin
   null;
end Indicators;
