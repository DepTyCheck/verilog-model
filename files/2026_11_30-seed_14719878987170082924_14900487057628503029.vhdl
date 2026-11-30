-- Seed: 14719878987170082924,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity bivnfpcqx is
  port (yelnf : linkage std_logic_vector(3 downto 3); ojsektgaqn : linkage std_logic; zlu : in std_logic);
end bivnfpcqx;

architecture wzoljjyqpo of bivnfpcqx is
  
begin
  
end wzoljjyqpo;

library ieee;
use ieee.std_logic_1164.all;

entity hxf is
  port (yc : buffer bit; t : inout bit; skmaglbqrp : buffer boolean_vector(2 to 1); fr : in std_logic_vector(2 to 2));
end hxf;

library ieee;
use ieee.std_logic_1164.all;

architecture r of hxf is
  signal khtsdbqiz : std_logic;
  signal qr : std_logic_vector(3 downto 3);
  signal rze : std_logic_vector(3 downto 3);
  signal nnmb : std_logic;
  signal jqcwtox : std_logic_vector(3 downto 3);
begin
  jfogqu : entity work.bivnfpcqx
    port map (yelnf => jqcwtox, ojsektgaqn => nnmb, zlu => nnmb);
  w : entity work.bivnfpcqx
    port map (yelnf => rze, ojsektgaqn => nnmb, zlu => nnmb);
  canhtjr : entity work.bivnfpcqx
    port map (yelnf => qr, ojsektgaqn => nnmb, zlu => khtsdbqiz);
  
  -- Single-driven assignments
  t <= t;
  yc <= '0';
  skmaglbqrp <= skmaglbqrp;
  
  -- Multi-driven assignments
  jqcwtox <= fr;
  rze <= "H";
  jqcwtox <= "H";
  nnmb <= 'L';
end r;



-- Seed after: 17260232523771874399,14900487057628503029
