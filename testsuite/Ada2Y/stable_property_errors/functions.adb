--  Names in the aspect Stable_Properties that do not denote one property
--  function

procedure Functions is

   package Bases is
      type Base is tagged null record;
      function Kind (B : Base) return Natural is (1);
      function Color (B : Base'Class) return Natural is (2);
      package Inner is
         function Label (B : Base'Class) return Natural is (3);
      end Inner;
      type Lock is limited null record;
   end Bases;

   package Rooms is
      type Room is private
        with Stable_Properties =>
          (Height,
           Nothing,                                --  ERROR: not declared
           Lamps,                                  --  ERROR: two parameters
           Paint,                                  --  ERROR: a procedure
           Size,                                   --  ERROR: two functions
           Number,                                 --  ERROR: an object
           Door,                                   --  ERROR: limited result
           Turn);                                  --  ERROR: mode in out
      function Height (R : Room) return Natural;
      function Height (S : String) return Natural is (S'Length);
      function Lamps (R : Room; Corner : Positive) return Natural;
      procedure Paint (R : in out Room);
      function Size (R : Room) return Natural;
      function Size (R : Room) return Float;
      Number : Natural := 0;
      function Door (R : Room) return Bases.Lock;
      function Turn (R : in out Room) return Natural;

      --  Inherited functions, and class-wide ones
      type Extended is new Bases.Base with null record
        with Stable_Properties => (Kind, Bases.Color);
      type Wrong is new Bases.Base with null record
        with Stable_Properties =>
          (Kind, Bases.Inner.Label);               --  ERROR: declared elsewhere
   private
      type Room is null record;
   end Rooms;

   package Tables is
      type Table is tagged private
        with Stable_Properties => (Legs, Top),
             Stable_Properties'Class => (Legs);
      function Legs (T : Table) return Natural;
      function Top (T : Table) return Natural;
      function Price (T : Table) return Natural;

      procedure Move (T : in out Table)
        with Stable_Properties => (not Legs, not Top);
      procedure Sell (T : in out Table)
        with Stable_Properties => (Price);
      procedure Cut (T : in out Table)
        with Stable_Properties => (not Price);     --  ERROR: not stable
      procedure Lift (T : in out Table)
        with Stable_Properties => (Weight);        --  ERROR: not declared
      procedure Show_All (T : Table'Class)
        with Stable_Properties => (Legs);          --  ERROR: not primitive
      procedure Count (N : Natural)
        with Stable_Properties'Class => (Legs);    --  ERROR: not primitive
      package Tools is
         procedure Saw (T : in out Table)
           with Stable_Properties => (Legs);       --  ERROR: not primitive
      end Tools;
   private
      type Table is tagged null record;
   end Tables;

begin
   null;
end Functions;
