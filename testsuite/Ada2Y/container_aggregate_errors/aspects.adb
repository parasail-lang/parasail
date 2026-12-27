--  Rules for the aspect Aggregate, RM 4.3.5 (2-11)
procedure Aspects is
   package P is
      type T1 is private with Aggregate => (Empty => None);          -- ERROR
      type T2 is private
        with Aggregate => (Empty => None, New_Indexed => Create);    -- ERROR
      type T3 is private
        with Aggregate => (Add_Unnamed => Add);                      -- ERROR
      type T4 is private
        with Aggregate => (Empty => None, Add_Unnamed => Add);       -- ERROR
      type T5 is private
        with Aggregate => (Empty       => None,
                           Add_Unnamed => Add);                      -- ERROR
      type T6 is private
        with Aggregate => (Empty       => None,
                           Add_Named   => Insert,
                           Add_Unnamed => Add);                      -- ERROR
      type T7 is private
        with Aggregate => (Empty          => None,
                           New_Indexed    => Create,
                           Assign_Indexed => Set);                   -- ERROR
      type T8 is array (1 .. 3) of Integer
        with Aggregate => (Empty => None, Add_Unnamed => Add);       -- ERROR
      type T9 is private
        with Aggregate => (Empty => None, Add_Unnamed => Add);       -- ERROR
      type Ta is private
        with Aggregate => (Empty => None, Add_Unnamed => Add);       -- ERROR
      type Tb is private
        with Aggregate => (Empty          => None,
                           New_Indexed    => Create,
                           Assign_Indexed => Set);                   -- OK
      function None return T1;
      function None (Size : Float) return T4;
      procedure Add (X : in out T4; Item : Integer);
      function None return T5;
      procedure Add (X : in out T5; Item : Integer);
      procedure Add (X : in out T5; Item : Float);
      function None return T6;
      procedure Insert (X : in out T6; Key : Integer; Item : Float);
      procedure Add (X : in out T6; Item : Integer);
      function None return T7;
      function Create (First, Last : Positive) return T7;
      procedure Set (X : in out T7; Key : Character; Item : Integer);
      function None (Size : Natural) return T9;
      procedure Add (X : in out T9; Item : Integer);
      procedure Add (X : in out T9; Items : T9);
      function None return Ta;
      procedure Add (X : in out Ta; Item : aliased Integer);
      function None return Tb;
      function Create (First, Last : Natural) return Tb;
      procedure Set (X : in out Tb; Key : Positive; Item : Integer);
   private
      type T1 is null record;
      type T2 is null record;
      type T3 is null record;
      type T4 is null record;
      type T5 is null record;
      type T6 is null record;
      type T7 is null record;
      type T9 is null record;
      type Ta is null record;
      type Tb is null record;
   end P;
begin
   null;
end Aspects;
