-- Seed: 10809970151098853378,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity dtevzldma is
  port (czipnep : inout std_logic);
end dtevzldma;

architecture saftnum of dtevzldma is
  
begin
  -- Multi-driven assignments
  czipnep <= czipnep;
end saftnum;

entity ppwyh is
  port (bsdnvbok : buffer character);
end ppwyh;

architecture da of ppwyh is
  
begin
  -- Single-driven assignments
  bsdnvbok <= bsdnvbok;
end da;

entity jfv is
  port (rykpu : inout integer; asyophgyz : linkage real_vector(2 downto 4); x : buffer real_vector(1 to 0));
end jfv;

library ieee;
use ieee.std_logic_1164.all;

architecture i of jfv is
  signal t : std_logic;
  signal mhxjig : std_logic;
  signal qu : std_logic;
begin
  m : entity work.dtevzldma
    port map (czipnep => qu);
  fsc : entity work.dtevzldma
    port map (czipnep => mhxjig);
  h : entity work.dtevzldma
    port map (czipnep => t);
  
  -- Single-driven assignments
  x <= (others => 0.0);
  rykpu <= 2#1_0#;
  
  -- Multi-driven assignments
  qu <= '-';
  mhxjig <= 'H';
end i;



-- Seed after: 12860922103421926661,11247572906553390835
