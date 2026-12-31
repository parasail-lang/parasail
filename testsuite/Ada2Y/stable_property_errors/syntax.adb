--  Values of the aspect Stable_Properties that are not lists of names, and
--  entities that cannot have it

procedure Syntax is

   package Tanks is
      type Tank is private
        with Stable_Properties => (1 => Capacity);        --  ERROR: a name
      function Capacity (T : Tank) return Natural;

      type Barrel is private
        with Stable_Properties => Volume;                 --  ERROR: a list
      function Volume (B : Barrel) return Natural;

      type Cask is private
        with Stable_Properties => (not Size);             --  ERROR: not
      function Size (C : Cask) return Natural;

      type Pipe is private
        with Stable_Properties'Class => (Length);         --  ERROR: untagged
      function Length (P : Pipe) return Natural;

      type Valve is private;
      function Width (V : Valve) return Natural;

      type Pump is private
        with Stable_Properties => (Power, Speed);
      function Power (P : Pump) return Natural;
      function Speed (P : Pump) return Natural;
      procedure Start (P : in out Pump)
        with Stable_Properties => (not Speed, Power);     --  ERROR: all or none
      procedure Stop (P : in out Pump)
        with Stable_Properties => [];                     --  ERROR: a list
      procedure Clean (P : in out Pump)
        with Stable_Properties => (Power),
             Stable_Properties => (Speed);                --  ERROR: twice

      subtype Any_Pump is Pump
        with Stable_Properties => (Power);                --  ERROR: a subtype
      Number : Natural := 0
        with Stable_Properties => (Power);                --  ERROR: an object

      generic
         type Item is private
           with Stable_Properties => (Weight);            --  ERROR: formal
         with function Weight (I : Item) return Natural;
      package Scales is
      end Scales;
   private
      type Tank is null record;
      type Barrel is null record;
      type Cask is null record;
      type Pipe is null record;
      type Valve is null record
        with Stable_Properties => (Width);                --  ERROR: full type
      type Pump is null record;
   end Tanks;

begin
   null;
end Syntax;
