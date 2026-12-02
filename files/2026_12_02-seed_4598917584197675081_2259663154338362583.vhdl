-- Seed: 4598917584197675081,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity shvfoo is
  port (opkammwqh : inout std_logic; ijrpm : inout std_logic_vector(1 to 2); cyy : inout std_logic_vector(0 to 0));
end shvfoo;

architecture hjsoszszzk of shvfoo is
  
begin
  
end hjsoszszzk;

entity bud is
  port (mnzrpjs : buffer real);
end bud;

library ieee;
use ieee.std_logic_1164.all;

architecture vm of bud is
  signal sot : std_logic_vector(1 to 2);
  signal ftabsrsqv : std_logic;
  signal ekjklkyuc : std_logic_vector(0 to 0);
  signal qtwwr : std_logic_vector(1 to 2);
  signal nbycnysnz : std_logic;
begin
  qchwmsexf : entity work.shvfoo
    port map (opkammwqh => nbycnysnz, ijrpm => qtwwr, cyy => ekjklkyuc);
  pp : entity work.shvfoo
    port map (opkammwqh => nbycnysnz, ijrpm => qtwwr, cyy => ekjklkyuc);
  ststpof : entity work.shvfoo
    port map (opkammwqh => ftabsrsqv, ijrpm => sot, cyy => ekjklkyuc);
  
  -- Single-driven assignments
  mnzrpjs <= 0.1204;
  
  -- Multi-driven assignments
  ekjklkyuc <= ekjklkyuc;
end vm;



-- Seed after: 702946182787197689,2259663154338362583
