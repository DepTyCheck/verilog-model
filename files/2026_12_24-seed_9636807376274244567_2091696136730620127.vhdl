-- Seed: 9636807376274244567,2091696136730620127

entity telp is
  port (pgwt : linkage real);
end telp;

architecture vcayrbmpji of telp is
  
begin
  
end vcayrbmpji;

entity zuveqlwl is
  port (vbcw : in time; vhtblqgsm : inout integer; kkkqn : buffer integer);
end zuveqlwl;

architecture hdqzszun of zuveqlwl is
  signal mqwk : real;
  signal oqywp : real;
begin
  t : entity work.telp
    port map (pgwt => oqywp);
  klnrcvd : entity work.telp
    port map (pgwt => mqwk);
  
  -- Single-driven assignments
  kkkqn <= 0_4_4;
  vhtblqgsm <= 16#A_D_5_E#;
end hdqzszun;

entity vpcgerddt is
  port (sggsnmw : out time);
end vpcgerddt;

architecture ya of vpcgerddt is
  signal wvyksxwn : real;
  signal awab : integer;
  signal zykvdllmgr : integer;
  signal kfmrxjt : real;
begin
  nw : entity work.telp
    port map (pgwt => kfmrxjt);
  gybkwhmacf : entity work.zuveqlwl
    port map (vbcw => sggsnmw, vhtblqgsm => zykvdllmgr, kkkqn => awab);
  dm : entity work.telp
    port map (pgwt => wvyksxwn);
  
  -- Single-driven assignments
  sggsnmw <= sggsnmw;
end ya;

library ieee;
use ieee.std_logic_1164.all;

entity njhwcrdla is
  port (rdgg : inout std_logic_vector(0 downto 0); y : in integer);
end njhwcrdla;

architecture qmqylekb of njhwcrdla is
  signal vjf : real;
  signal lnyskl : time;
begin
  wruczvysxm : entity work.vpcgerddt
    port map (sggsnmw => lnyskl);
  mvzhvh : entity work.telp
    port map (pgwt => vjf);
  
  -- Multi-driven assignments
  rdgg <= rdgg;
  rdgg <= "X";
  rdgg <= rdgg;
end qmqylekb;



-- Seed after: 6107469367243478157,2091696136730620127
