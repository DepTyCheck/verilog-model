-- Seed: 13425014452858562074,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity inlaptq is
  port (dvkt : out time; xw : buffer std_logic_vector(0 to 2); ed : buffer time; u : out std_logic);
end inlaptq;

architecture d of inlaptq is
  
begin
  -- Single-driven assignments
  ed <= 0 ps;
  dvkt <= 0 hr;
  
  -- Multi-driven assignments
  u <= 'U';
  u <= 'Z';
end d;

entity se is
  port (prg : linkage integer; hxdhk : out string(3 downto 5); tszogr : inout integer);
end se;

library ieee;
use ieee.std_logic_1164.all;

architecture bbrfprcbk of se is
  signal rsvwgan : std_logic;
  signal zg : time;
  signal qj : std_logic_vector(0 to 2);
  signal wmpbqfxn : time;
begin
  bv : entity work.inlaptq
    port map (dvkt => wmpbqfxn, xw => qj, ed => zg, u => rsvwgan);
  
  -- Single-driven assignments
  hxdhk <= "";
  tszogr <= tszogr;
  
  -- Multi-driven assignments
  qj <= qj;
  qj <= qj;
end bbrfprcbk;



-- Seed after: 1070147132437301145,2367547912866441307
