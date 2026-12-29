--  Abstract subprograms that must be overridden, RM 3.9.3 (4-6)
procedure Missing is
   package P is
      type Shape is abstract tagged null record;
      function Area (S : Shape) return Float is abstract;
      function Copy (S : Shape) return Shape is abstract;

      type Named is interface;
      function Name (N : Named) return Character is abstract;
      procedure Show (N : Named) is null;

      type Middle is abstract new Shape with null record;       --  Right
      function Copy (S : Middle) return Middle is abstract;
      type Circle is new Middle and Named with null record;     --  Wrong
      overriding function Name (C : Circle) return Character;
      overriding function Copy (S : Circle) return Circle;
      type Square is new Middle and Named with record           --  Wrong
         Side : Float;
      end record;
      overriding function Area (S : Square) return Float;
      overriding function Name (S : Square) return Character;
      type Dot is new Middle and Named with null record;        --  Right
      overriding function Area (S : Dot) return Float;
      overriding function Copy (S : Dot) return Dot;
      overriding function Name (S : Dot) return Character;

      type Lock is limited interface;
      procedure Take (L : in out Lock) is abstract;
      protected type Mutex is new Lock with                     --  Wrong
         procedure Drop;
      end Mutex;
      task type Server is new Lock with                         --  Right
         entry Give;
      end Server;
      procedure Take (L : in out Server);
   end P;
begin
   null;
end Missing;
