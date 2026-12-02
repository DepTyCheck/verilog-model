-- Seed: 2780470447999395919,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity pu is
  port (xgjih : out std_logic_vector(1 downto 4); uljtwxq : inout std_logic_vector(0 downto 0); gide : in std_logic);
end pu;

architecture lkor of pu is
  
begin
  -- Multi-driven assignments
  xgjih <= "";
  xgjih <= xgjih;
  uljtwxq <= uljtwxq;
end lkor;

library ieee;
use ieee.std_logic_1164.all;

entity kzvzagco is
  port (nveurhqbt : linkage std_logic_vector(3 to 4); fqyyqcdt : out boolean_vector(3 to 0); bxxmsnmu : in integer; ugfn : in character);
end kzvzagco;

library ieee;
use ieee.std_logic_1164.all;

architecture ohk of kzvzagco is
  signal attz : std_logic;
  signal uuojw : std_logic_vector(0 downto 0);
  signal fvcwqfgmcd : std_logic;
  signal i : std_logic_vector(1 downto 4);
  signal ajvca : std_logic_vector(0 downto 0);
  signal gjfjzn : std_logic_vector(1 downto 4);
  signal vaccgir : std_logic;
  signal giensohg : std_logic_vector(0 downto 0);
  signal uyto : std_logic_vector(1 downto 4);
begin
  szjnxczgqs : entity work.pu
    port map (xgjih => uyto, uljtwxq => giensohg, gide => vaccgir);
  beudpzxbpc : entity work.pu
    port map (xgjih => gjfjzn, uljtwxq => ajvca, gide => vaccgir);
  mekaew : entity work.pu
    port map (xgjih => i, uljtwxq => ajvca, gide => fvcwqfgmcd);
  k : entity work.pu
    port map (xgjih => gjfjzn, uljtwxq => uuojw, gide => attz);
  
  -- Single-driven assignments
  fqyyqcdt <= (others => TRUE);
  
  -- Multi-driven assignments
  i <= uyto;
  uyto <= "";
  attz <= 'Z';
  i <= uyto;
end ohk;

library ieee;
use ieee.std_logic_1164.all;

entity latag is
  port (umdyqdtdgb : in std_logic_vector(1 to 4); itmt : inout severity_level; bqfs : out real);
end latag;

library ieee;
use ieee.std_logic_1164.all;

architecture q of latag is
  signal c : std_logic;
  signal w : std_logic;
  signal qtjppwjhv : std_logic_vector(0 downto 0);
  signal psxt : std_logic_vector(1 downto 4);
begin
  vx : entity work.pu
    port map (xgjih => psxt, uljtwxq => qtjppwjhv, gide => w);
  nnzxdlmz : entity work.pu
    port map (xgjih => psxt, uljtwxq => qtjppwjhv, gide => c);
  
  -- Single-driven assignments
  bqfs <= 16#8_6_E_F_3.EF86C#;
  itmt <= WARNING;
  
  -- Multi-driven assignments
  w <= 'U';
end q;

entity vsa is
  port (obcgdon : linkage time; mkz : in real);
end vsa;

architecture nuzgvvkig of vsa is
  
begin
  
end nuzgvvkig;



-- Seed after: 3230541199157062498,2259663154338362583
