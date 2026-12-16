-- Seed: 18031605281613352457,10850445930471280403

library ieee;
use ieee.std_logic_1164.all;

entity t is
  port (jjqdnpyfnu : buffer std_logic_vector(2 downto 1); whyji : buffer real);
end t;

architecture hqvjygexiq of t is
  
begin
  -- Single-driven assignments
  whyji <= 13232.4_3_1;
  
  -- Multi-driven assignments
  jjqdnpyfnu <= "X1";
end hqvjygexiq;

library ieee;
use ieee.std_logic_1164.all;

entity s is
  port (cymk : in std_logic);
end s;

library ieee;
use ieee.std_logic_1164.all;

architecture wvjfjtjvn of s is
  signal tt : real;
  signal qofpx : real;
  signal ygjiglhba : real;
  signal ejynipctwp : std_logic_vector(2 downto 1);
begin
  ymxxtfdg : entity work.t
    port map (jjqdnpyfnu => ejynipctwp, whyji => ygjiglhba);
  bojjowyob : entity work.t
    port map (jjqdnpyfnu => ejynipctwp, whyji => qofpx);
  sho : entity work.t
    port map (jjqdnpyfnu => ejynipctwp, whyji => tt);
  
  -- Multi-driven assignments
  ejynipctwp <= "XW";
  ejynipctwp <= ('X', 'Z');
  ejynipctwp <= ('W', '-');
end wvjfjtjvn;



-- Seed after: 10915406193514705762,10850445930471280403
