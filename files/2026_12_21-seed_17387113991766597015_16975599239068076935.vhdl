-- Seed: 17387113991766597015,16975599239068076935

library ieee;
use ieee.std_logic_1164.all;

entity gd is
  port (hrsbvt : linkage integer_vector(2 to 3); vbnrdghtpb : in std_logic_vector(0 downto 4));
end gd;

architecture xvjedh of gd is
  
begin
  
end xvjedh;

entity reux is
  port (mlunmkmwd : out real);
end reux;

library ieee;
use ieee.std_logic_1164.all;

architecture mlxhbjg of reux is
  signal miagsuh : std_logic_vector(0 downto 4);
  signal wgamrevpho : integer_vector(2 to 3);
  signal dvivfbgc : std_logic_vector(0 downto 4);
  signal f : integer_vector(2 to 3);
begin
  tmdcuwbdh : entity work.gd
    port map (hrsbvt => f, vbnrdghtpb => dvivfbgc);
  rjo : entity work.gd
    port map (hrsbvt => wgamrevpho, vbnrdghtpb => miagsuh);
  
  -- Multi-driven assignments
  dvivfbgc <= dvivfbgc;
end mlxhbjg;

entity wbxj is
  port (fjzfnieva : in time; dp : in integer);
end wbxj;

library ieee;
use ieee.std_logic_1164.all;

architecture vqhuxgx of wbxj is
  signal pvj : std_logic_vector(0 downto 4);
  signal lqj : integer_vector(2 to 3);
  signal mohzqpq : std_logic_vector(0 downto 4);
  signal jnodwljgon : integer_vector(2 to 3);
begin
  iuxieypd : entity work.gd
    port map (hrsbvt => jnodwljgon, vbnrdghtpb => mohzqpq);
  qrtdbzqtah : entity work.gd
    port map (hrsbvt => lqj, vbnrdghtpb => pvj);
end vqhuxgx;

library ieee;
use ieee.std_logic_1164.all;

entity ulctuhfs is
  port (elgbiail : inout real; iqrklshk : in boolean; rkeuhyc : out std_logic_vector(2 to 1));
end ulctuhfs;

architecture kedkgb of ulctuhfs is
  signal bc : integer;
  signal qfgpaujoc : integer_vector(2 to 3);
  signal pkqjkptkor : integer;
  signal c : time;
begin
  rgpwjb : entity work.wbxj
    port map (fjzfnieva => c, dp => pkqjkptkor);
  zgknbfyeko : entity work.wbxj
    port map (fjzfnieva => c, dp => pkqjkptkor);
  w : entity work.gd
    port map (hrsbvt => qfgpaujoc, vbnrdghtpb => rkeuhyc);
  jcbchftr : entity work.wbxj
    port map (fjzfnieva => c, dp => bc);
  
  -- Single-driven assignments
  elgbiail <= elgbiail;
  pkqjkptkor <= 8#2_0_5#;
  bc <= 41341;
  c <= 16#C_1_8_3.1_D# us;
  
  -- Multi-driven assignments
  rkeuhyc <= (others => '0');
end kedkgb;



-- Seed after: 5436147980307120089,16975599239068076935
