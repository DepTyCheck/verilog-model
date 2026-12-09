-- Seed: 673717194891799931,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity dirt is
  port (mgr : out time; xj : buffer std_logic_vector(4 downto 3); stokgit : buffer std_logic_vector(3 downto 0));
end dirt;

architecture ruley of dirt is
  
begin
  -- Single-driven assignments
  mgr <= mgr;
  
  -- Multi-driven assignments
  stokgit <= "1XHZ";
  stokgit <= stokgit;
end ruley;

entity zzxlgk is
  port (hoxgsb : linkage real);
end zzxlgk;

library ieee;
use ieee.std_logic_1164.all;

architecture kwzicws of zzxlgk is
  signal kbbzqs : std_logic_vector(3 downto 0);
  signal filxqlusdy : time;
  signal dkelg : std_logic_vector(3 downto 0);
  signal vo : std_logic_vector(4 downto 3);
  signal o : time;
begin
  wzpcs : entity work.dirt
    port map (mgr => o, xj => vo, stokgit => dkelg);
  vr : entity work.dirt
    port map (mgr => filxqlusdy, xj => vo, stokgit => kbbzqs);
  
  -- Multi-driven assignments
  kbbzqs <= "U1H1";
  kbbzqs <= ('U', '1', 'L', 'U');
end kwzicws;

entity xnpqxy is
  port (g : buffer bit_vector(3 to 0));
end xnpqxy;

library ieee;
use ieee.std_logic_1164.all;

architecture xpe of xnpqxy is
  signal pjzvvut : std_logic_vector(3 downto 0);
  signal xyddush : std_logic_vector(4 downto 3);
  signal rdw : time;
  signal f : std_logic_vector(3 downto 0);
  signal gbfwlbu : std_logic_vector(4 downto 3);
  signal dnzruz : time;
begin
  ksriis : entity work.dirt
    port map (mgr => dnzruz, xj => gbfwlbu, stokgit => f);
  dlmnnrpf : entity work.dirt
    port map (mgr => rdw, xj => xyddush, stokgit => pjzvvut);
  
  -- Single-driven assignments
  g <= (others => '0');
end xpe;



-- Seed after: 3358638138257507535,9418493097342925883
