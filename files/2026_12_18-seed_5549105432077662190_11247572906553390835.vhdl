-- Seed: 5549105432077662190,11247572906553390835

entity mfphgsfoch is
  port (ci : inout real; yrmlkp : buffer time; nhzh : linkage real);
end mfphgsfoch;

architecture jynutxjfv of mfphgsfoch is
  
begin
  -- Single-driven assignments
  yrmlkp <= 16#0_F# us;
end jynutxjfv;

library ieee;
use ieee.std_logic_1164.all;

entity hroscyat is
  port (sfwbdpw : out std_logic_vector(2 downto 1); dcvwd : buffer boolean_vector(4 downto 4); o : buffer time);
end hroscyat;

architecture a of hroscyat is
  signal bfufajnvh : real;
  signal lscfm : time;
  signal da : real;
  signal ysdxorln : real;
  signal kfxvwk : time;
  signal qskbn : real;
  signal iqpvsb : real;
  signal gl : time;
  signal asiafvuplp : real;
begin
  vqz : entity work.mfphgsfoch
    port map (ci => asiafvuplp, yrmlkp => gl, nhzh => iqpvsb);
  iucws : entity work.mfphgsfoch
    port map (ci => qskbn, yrmlkp => kfxvwk, nhzh => ysdxorln);
  os : entity work.mfphgsfoch
    port map (ci => da, yrmlkp => lscfm, nhzh => bfufajnvh);
  
  -- Multi-driven assignments
  sfwbdpw <= sfwbdpw;
  sfwbdpw <= ('1', '0');
  sfwbdpw <= ('W', '-');
  sfwbdpw <= sfwbdpw;
end a;



-- Seed after: 351603836695154818,11247572906553390835
