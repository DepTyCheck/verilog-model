-- Seed: 15294468449051859860,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity keywx is
  port (qrdxkew : in std_logic_vector(4 to 2); vqsqrtm : linkage real_vector(3 to 2); wnfyeb : in integer_vector(2 downto 2); lu : inout std_logic);
end keywx;

architecture nhogwr of keywx is
  
begin
  
end nhogwr;

library ieee;
use ieee.std_logic_1164.all;

entity rqqu is
  port (txih : linkage real; smuuwvkf : inout real; xho : linkage std_logic; nohxjft : buffer integer);
end rqqu;

library ieee;
use ieee.std_logic_1164.all;

architecture xpy of rqqu is
  signal eiaxu : std_logic;
  signal gfebc : real_vector(3 to 2);
  signal wps : integer_vector(2 downto 2);
  signal xjbysbwx : real_vector(3 to 2);
  signal bcssyvarq : std_logic;
  signal yc : integer_vector(2 downto 2);
  signal rpy : real_vector(3 to 2);
  signal oaoz : std_logic_vector(4 to 2);
begin
  xegpk : entity work.keywx
    port map (qrdxkew => oaoz, vqsqrtm => rpy, wnfyeb => yc, lu => bcssyvarq);
  hadsr : entity work.keywx
    port map (qrdxkew => oaoz, vqsqrtm => xjbysbwx, wnfyeb => wps, lu => bcssyvarq);
  pwnzrfsncn : entity work.keywx
    port map (qrdxkew => oaoz, vqsqrtm => gfebc, wnfyeb => yc, lu => eiaxu);
  
  -- Single-driven assignments
  wps <= (others => 4030);
  smuuwvkf <= 2_4.4_3;
  nohxjft <= 16#5_5_0_A_0#;
  
  -- Multi-driven assignments
  oaoz <= oaoz;
  eiaxu <= bcssyvarq;
  bcssyvarq <= eiaxu;
end xpy;



-- Seed after: 10674563965422331963,1238525327552258959
