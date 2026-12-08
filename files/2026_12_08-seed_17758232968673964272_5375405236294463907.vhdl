-- Seed: 17758232968673964272,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity jiqzchxtpc is
  port (benksfnc : in std_logic; stpi : in time_vector(4 downto 2));
end jiqzchxtpc;

architecture ffnoxda of jiqzchxtpc is
  
begin
  
end ffnoxda;

entity rvjynl is
  port (tbw : inout bit; pgx : out time_vector(2 downto 4));
end rvjynl;

library ieee;
use ieee.std_logic_1164.all;

architecture ccxczhcvoc of rvjynl is
  signal vmqwoi : time_vector(4 downto 2);
  signal gmfeyya : std_logic;
begin
  lspyug : entity work.jiqzchxtpc
    port map (benksfnc => gmfeyya, stpi => vmqwoi);
  nlumxapcw : entity work.jiqzchxtpc
    port map (benksfnc => gmfeyya, stpi => vmqwoi);
  
  -- Single-driven assignments
  pgx <= (others => 0 ns);
  vmqwoi <= vmqwoi;
  tbw <= tbw;
  
  -- Multi-driven assignments
  gmfeyya <= 'U';
  gmfeyya <= '0';
end ccxczhcvoc;

entity mhmxbrjha is
  port (bdrbwlj : out severity_level);
end mhmxbrjha;

library ieee;
use ieee.std_logic_1164.all;

architecture exncpuxxs of mhmxbrjha is
  signal jolisfbij : time_vector(2 downto 4);
  signal tqpgkbw : bit;
  signal akzdrjchab : std_logic;
  signal yzprpbercx : time_vector(4 downto 2);
  signal dng : std_logic;
begin
  wem : entity work.jiqzchxtpc
    port map (benksfnc => dng, stpi => yzprpbercx);
  pttwjcwpes : entity work.jiqzchxtpc
    port map (benksfnc => akzdrjchab, stpi => yzprpbercx);
  okyeqe : entity work.rvjynl
    port map (tbw => tqpgkbw, pgx => jolisfbij);
  
  -- Single-driven assignments
  bdrbwlj <= bdrbwlj;
  yzprpbercx <= yzprpbercx;
  
  -- Multi-driven assignments
  dng <= dng;
  dng <= akzdrjchab;
  akzdrjchab <= dng;
  dng <= '1';
end exncpuxxs;

library ieee;
use ieee.std_logic_1164.all;

entity vldhi is
  port (txrbsatts : inout real; izrn : in std_logic_vector(1 downto 2));
end vldhi;

library ieee;
use ieee.std_logic_1164.all;

architecture ikj of vldhi is
  signal pausfthzt : time_vector(2 downto 4);
  signal lhhqulqyg : bit;
  signal wkjvnge : severity_level;
  signal pvjha : time_vector(4 downto 2);
  signal zl : std_logic;
begin
  fxflw : entity work.jiqzchxtpc
    port map (benksfnc => zl, stpi => pvjha);
  llj : entity work.mhmxbrjha
    port map (bdrbwlj => wkjvnge);
  q : entity work.rvjynl
    port map (tbw => lhhqulqyg, pgx => pausfthzt);
  
  -- Single-driven assignments
  txrbsatts <= 16#9.B_9_B_2_E#;
  pvjha <= (8#1.225# fs, 43.2_4_2_2 fs, 221 ps);
  
  -- Multi-driven assignments
  zl <= '1';
  zl <= 'H';
  zl <= 'L';
end ikj;



-- Seed after: 5454568924049453949,5375405236294463907
