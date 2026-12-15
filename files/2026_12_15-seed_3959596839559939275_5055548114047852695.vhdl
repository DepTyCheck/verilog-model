-- Seed: 3959596839559939275,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity fzufps is
  port (m : linkage std_logic_vector(3 to 0); twnuxa : in real; mrnz : out std_logic_vector(3 to 3); wpncmflp : buffer time);
end fzufps;

architecture vknwzdceu of fzufps is
  
begin
  -- Single-driven assignments
  wpncmflp <= 2#11.0_0_1_1_0# ms;
  
  -- Multi-driven assignments
  mrnz <= "Z";
  mrnz <= mrnz;
end vknwzdceu;

library ieee;
use ieee.std_logic_1164.all;

entity rpc is
  port (oisbeboo : out string(4 to 1); hxnye : inout std_logic_vector(1 downto 1); alvv : inout severity_level; tj : inout time);
end rpc;

architecture yi of rpc is
  
begin
  -- Multi-driven assignments
  hxnye <= hxnye;
end yi;

entity cun is
  port (gexceos : buffer boolean_vector(0 to 0); txwszcinmf : out integer; lid : in real; rsungghtp : buffer severity_level);
end cun;

library ieee;
use ieee.std_logic_1164.all;

architecture koa of cun is
  signal hljpoarv : time;
  signal ekqjjszn : std_logic_vector(3 to 3);
  signal ltkvqnycc : real;
  signal glbdotw : std_logic_vector(3 to 0);
  signal etza : time;
  signal kqzkj : severity_level;
  signal lypru : string(4 to 1);
  signal x : time;
  signal yulk : std_logic_vector(1 downto 1);
  signal ncpomngrw : string(4 to 1);
begin
  geg : entity work.rpc
    port map (oisbeboo => ncpomngrw, hxnye => yulk, alvv => rsungghtp, tj => x);
  gpcrejp : entity work.rpc
    port map (oisbeboo => lypru, hxnye => yulk, alvv => kqzkj, tj => etza);
  cbfvbc : entity work.fzufps
    port map (m => glbdotw, twnuxa => ltkvqnycc, mrnz => ekqjjszn, wpncmflp => hljpoarv);
  
  -- Multi-driven assignments
  yulk <= yulk;
end koa;



-- Seed after: 11762070758590967891,5055548114047852695
