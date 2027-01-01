-- Seed: 2455230918847041708,3863183390627224675

library ieee;
use ieee.std_logic_1164.all;

entity m is
  port (zr : inout std_logic; i : buffer time; gtyeu : out boolean_vector(2 to 0));
end m;

architecture pu of m is
  
begin
  -- Single-driven assignments
  gtyeu <= (others => TRUE);
  i <= i;
  
  -- Multi-driven assignments
  zr <= zr;
  zr <= 'L';
  zr <= '1';
end pu;

entity omjcokzwhw is
  port (ojpqljp : in real);
end omjcokzwhw;

library ieee;
use ieee.std_logic_1164.all;

architecture o of omjcokzwhw is
  signal kqqxheyc : boolean_vector(2 to 0);
  signal zpmbbk : time;
  signal laf : std_logic;
begin
  prgjzfh : entity work.m
    port map (zr => laf, i => zpmbbk, gtyeu => kqqxheyc);
  
  -- Multi-driven assignments
  laf <= 'Z';
  laf <= laf;
  laf <= 'H';
  laf <= 'H';
end o;

library ieee;
use ieee.std_logic_1164.all;

entity zmkiznyole is
  port (oy : out std_logic_vector(1 to 2); ntb : buffer std_logic; ieawmumrg : out real);
end zmkiznyole;

architecture fr of zmkiznyole is
  signal ysrqd : boolean_vector(2 to 0);
  signal rh : time;
  signal aqbgbuugn : real;
  signal cj : boolean_vector(2 to 0);
  signal kume : time;
begin
  dvo : entity work.m
    port map (zr => ntb, i => kume, gtyeu => cj);
  ytdbgatkhb : entity work.omjcokzwhw
    port map (ojpqljp => aqbgbuugn);
  sveqrt : entity work.m
    port map (zr => ntb, i => rh, gtyeu => ysrqd);
  
  -- Single-driven assignments
  ieawmumrg <= ieawmumrg;
  aqbgbuugn <= 16#499.F6#;
  
  -- Multi-driven assignments
  ntb <= 'L';
  oy <= oy;
end fr;

library ieee;
use ieee.std_logic_1164.all;

entity jfh is
  port (c : buffer time_vector(2 to 2); fwjswofnf : in std_logic_vector(2 to 4));
end jfh;

architecture oyoohvp of jfh is
  
begin
  -- Single-driven assignments
  c <= (others => 1.1244 us);
end oyoohvp;



-- Seed after: 2011472872715097474,3863183390627224675
