-- Seed: 8939358071279308600,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity cjyjzac is
  port (janlgqiunu : linkage std_logic_vector(0 to 3); ipglyprbr : in real; oyv : inout integer; rcrqaxaes : out time_vector(0 downto 2));
end cjyjzac;

architecture d of cjyjzac is
  
begin
  
end d;

library ieee;
use ieee.std_logic_1164.all;

entity hfpjgducr is
  port (ahabled : inout bit_vector(4 downto 0); ftfpdc : linkage integer; smzo : buffer std_logic_vector(2 downto 0));
end hfpjgducr;

architecture qxm of hfpjgducr is
  
begin
  -- Single-driven assignments
  ahabled <= ('0', '1', '0', '1', '0');
end qxm;

library ieee;
use ieee.std_logic_1164.all;

entity eagvmzrz is
  port (hyrjvr : inout std_logic; m : linkage time);
end eagvmzrz;

architecture xbujsuewka of eagvmzrz is
  
begin
  
end xbujsuewka;

library ieee;
use ieee.std_logic_1164.all;

entity nkbzrega is
  port (sqmizeroki : linkage boolean; v : out std_logic_vector(1 to 0));
end nkbzrega;

library ieee;
use ieee.std_logic_1164.all;

architecture w of nkbzrega is
  signal pjwhvtiha : time;
  signal h : std_logic;
  signal hbczawjxa : time_vector(0 downto 2);
  signal obaiglcmzn : integer;
  signal ueb : real;
  signal gzr : time_vector(0 downto 2);
  signal qbdy : integer;
  signal xj : real;
  signal lppdjizsmg : std_logic_vector(0 to 3);
  signal gcxxq : std_logic_vector(2 downto 0);
  signal sbpcca : integer;
  signal chvl : bit_vector(4 downto 0);
begin
  faujbkkuo : entity work.hfpjgducr
    port map (ahabled => chvl, ftfpdc => sbpcca, smzo => gcxxq);
  y : entity work.cjyjzac
    port map (janlgqiunu => lppdjizsmg, ipglyprbr => xj, oyv => qbdy, rcrqaxaes => gzr);
  gktno : entity work.cjyjzac
    port map (janlgqiunu => lppdjizsmg, ipglyprbr => ueb, oyv => obaiglcmzn, rcrqaxaes => hbczawjxa);
  hx : entity work.eagvmzrz
    port map (hyrjvr => h, m => pjwhvtiha);
  
  -- Single-driven assignments
  xj <= xj;
  ueb <= xj;
  
  -- Multi-driven assignments
  v <= (others => '0');
  h <= 'L';
  v <= "";
  v <= v;
end w;



-- Seed after: 18272233925499397422,7238686350823622105
