-- Seed: 15292905686429237273,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity txuohlfc is
  port (j : out std_logic; xvgchfvpce : inout std_logic);
end txuohlfc;

architecture t of txuohlfc is
  
begin
  -- Multi-driven assignments
  xvgchfvpce <= j;
  xvgchfvpce <= 'W';
end t;

library ieee;
use ieee.std_logic_1164.all;

entity dyaofylu is
  port (klrld : in boolean_vector(2 to 1); cgp : buffer std_logic_vector(2 to 4));
end dyaofylu;

architecture qnbgzfxv of dyaofylu is
  
begin
  -- Multi-driven assignments
  cgp <= cgp;
  cgp <= ('U', 'Z', 'Z');
end qnbgzfxv;

library ieee;
use ieee.std_logic_1164.all;

entity aqnfjl is
  port (ss : in std_logic_vector(3 downto 1); vyxd : inout boolean_vector(2 to 1); mv : linkage time);
end aqnfjl;

library ieee;
use ieee.std_logic_1164.all;

architecture g of aqnfjl is
  signal knkt : std_logic_vector(2 to 4);
  signal xdlyy : boolean_vector(2 to 1);
  signal afx : std_logic_vector(2 to 4);
  signal teqpfl : boolean_vector(2 to 1);
begin
  dblyntz : entity work.dyaofylu
    port map (klrld => teqpfl, cgp => afx);
  rsyk : entity work.dyaofylu
    port map (klrld => vyxd, cgp => afx);
  a : entity work.dyaofylu
    port map (klrld => xdlyy, cgp => knkt);
  
  -- Multi-driven assignments
  afx <= ss;
  afx <= ss;
end g;



-- Seed after: 12796924414046488957,4264563900916752515
