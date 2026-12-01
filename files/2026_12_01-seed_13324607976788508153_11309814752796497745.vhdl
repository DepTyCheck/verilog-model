-- Seed: 13324607976788508153,11309814752796497745

library ieee;
use ieee.std_logic_1164.all;

entity bddvvaljw is
  port (vyg : buffer std_logic; widr : buffer boolean_vector(2 to 3); rlsf : inout severity_level; pxrlusyuie : out std_logic_vector(3 downto 1));
end bddvvaljw;

architecture tmbfzeldb of bddvvaljw is
  
begin
  -- Single-driven assignments
  rlsf <= rlsf;
  widr <= widr;
  
  -- Multi-driven assignments
  pxrlusyuie <= ('Z', 'U', '0');
  pxrlusyuie <= pxrlusyuie;
  vyg <= vyg;
end tmbfzeldb;

entity wspqi is
  port (cdvf : linkage boolean_vector(3 to 3); d : in time; dzspcsu : buffer time_vector(2 to 4));
end wspqi;

library ieee;
use ieee.std_logic_1164.all;

architecture oyutj of wspqi is
  signal lcrzygps : severity_level;
  signal jlizw : boolean_vector(2 to 3);
  signal mzfzb : severity_level;
  signal nobgko : boolean_vector(2 to 3);
  signal g : severity_level;
  signal seexxzpb : boolean_vector(2 to 3);
  signal n : std_logic;
  signal zcrbhv : std_logic_vector(3 downto 1);
  signal lbqx : severity_level;
  signal vm : boolean_vector(2 to 3);
  signal borlfljxbp : std_logic;
begin
  owjd : entity work.bddvvaljw
    port map (vyg => borlfljxbp, widr => vm, rlsf => lbqx, pxrlusyuie => zcrbhv);
  hxz : entity work.bddvvaljw
    port map (vyg => n, widr => seexxzpb, rlsf => g, pxrlusyuie => zcrbhv);
  xjzviuer : entity work.bddvvaljw
    port map (vyg => borlfljxbp, widr => nobgko, rlsf => mzfzb, pxrlusyuie => zcrbhv);
  jmgfg : entity work.bddvvaljw
    port map (vyg => borlfljxbp, widr => jlizw, rlsf => lcrzygps, pxrlusyuie => zcrbhv);
  
  -- Single-driven assignments
  dzspcsu <= (0 sec, 1 min, 4_2_4_1 ns);
  
  -- Multi-driven assignments
  borlfljxbp <= '1';
end oyutj;



-- Seed after: 16251364437384378683,11309814752796497745
