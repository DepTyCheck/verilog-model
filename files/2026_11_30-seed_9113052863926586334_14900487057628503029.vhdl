-- Seed: 9113052863926586334,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity azhvgfsrv is
  port (zxojxu : inout time; ocxowju : linkage std_logic_vector(1 to 1); xacjysm : out integer; gls : linkage std_logic);
end azhvgfsrv;

architecture nmjbpo of azhvgfsrv is
  
begin
  -- Single-driven assignments
  xacjysm <= xacjysm;
  zxojxu <= zxojxu;
end nmjbpo;

entity us is
  port (tmq : in integer_vector(2 downto 3));
end us;

library ieee;
use ieee.std_logic_1164.all;

architecture aadrayvynl of us is
  signal reocwmdaao : std_logic;
  signal l : integer;
  signal tamdfdq : time;
  signal v : std_logic;
  signal jzbecivrd : integer;
  signal zxaqj : std_logic_vector(1 to 1);
  signal kxrejjg : time;
begin
  bz : entity work.azhvgfsrv
    port map (zxojxu => kxrejjg, ocxowju => zxaqj, xacjysm => jzbecivrd, gls => v);
  xdkgglzp : entity work.azhvgfsrv
    port map (zxojxu => tamdfdq, ocxowju => zxaqj, xacjysm => l, gls => reocwmdaao);
  
  -- Multi-driven assignments
  reocwmdaao <= 'X';
end aadrayvynl;

library ieee;
use ieee.std_logic_1164.all;

entity sfok is
  port (siklp : linkage integer; aq : out std_logic_vector(2 downto 3));
end sfok;

library ieee;
use ieee.std_logic_1164.all;

architecture wpovxgvp of sfok is
  signal cc : integer_vector(2 downto 3);
  signal doywyqipws : std_logic;
  signal wvtkeafmye : integer;
  signal kojoej : std_logic_vector(1 to 1);
  signal oulpkojxk : time;
begin
  briwhgerf : entity work.azhvgfsrv
    port map (zxojxu => oulpkojxk, ocxowju => kojoej, xacjysm => wvtkeafmye, gls => doywyqipws);
  sqoj : entity work.us
    port map (tmq => cc);
  
  -- Single-driven assignments
  cc <= cc;
  
  -- Multi-driven assignments
  aq <= aq;
end wpovxgvp;



-- Seed after: 3463461170738466936,14900487057628503029
