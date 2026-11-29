-- Seed: 6724266856499081277,13336116871805595947

entity cn is
  port (ug : inout time);
end cn;

architecture itl of cn is
  
begin
  -- Single-driven assignments
  ug <= 031 fs;
end itl;

library ieee;
use ieee.std_logic_1164.all;

entity hhqy is
  port (hdtnermet : out std_logic_vector(2 to 3); gyklyvtkft : buffer character);
end hhqy;

architecture mbaj of hhqy is
  signal lecwlpafyf : time;
  signal ziasofm : time;
  signal tcy : time;
begin
  rtgf : entity work.cn
    port map (ug => tcy);
  jtpuvk : entity work.cn
    port map (ug => ziasofm);
  dxrtlyvppm : entity work.cn
    port map (ug => lecwlpafyf);
  
  -- Single-driven assignments
  gyklyvtkft <= 'l';
  
  -- Multi-driven assignments
  hdtnermet <= "HZ";
  hdtnermet <= hdtnermet;
  hdtnermet <= ('-', 'X');
end mbaj;

entity rmp is
  port (zss : out time);
end rmp;

library ieee;
use ieee.std_logic_1164.all;

architecture bfnutvzh of rmp is
  signal hv : time;
  signal ka : character;
  signal fygatar : std_logic_vector(2 to 3);
  signal jgmnitwu : time;
begin
  auvbuxh : entity work.cn
    port map (ug => jgmnitwu);
  zytm : entity work.cn
    port map (ug => zss);
  kiglvovwup : entity work.hhqy
    port map (hdtnermet => fygatar, gyklyvtkft => ka);
  lg : entity work.cn
    port map (ug => hv);
  
  -- Multi-driven assignments
  fygatar <= fygatar;
  fygatar <= fygatar;
  fygatar <= "WX";
end bfnutvzh;

library ieee;
use ieee.std_logic_1164.all;

entity bg is
  port (pidczarc : inout real; aaxxnn : buffer std_logic; dg : in integer_vector(4 to 4));
end bg;

architecture bjvosem of bg is
  
begin
  -- Single-driven assignments
  pidczarc <= pidczarc;
  
  -- Multi-driven assignments
  aaxxnn <= 'U';
  aaxxnn <= 'Z';
  aaxxnn <= '1';
end bjvosem;



-- Seed after: 7921861608311778325,13336116871805595947
