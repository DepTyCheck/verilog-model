-- Seed: 17562897246553582854,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity nweegqw is
  port (ffcb : in boolean_vector(1 downto 4); nsvr : buffer std_logic_vector(1 to 1); wf : inout time);
end nweegqw;

architecture czkdbt of nweegqw is
  
begin
  -- Single-driven assignments
  wf <= 0 sec;
  
  -- Multi-driven assignments
  nsvr <= nsvr;
end czkdbt;

entity wja is
  port (kxyskf : buffer real; hyfg : out string(5 to 2); wh : in time);
end wja;

library ieee;
use ieee.std_logic_1164.all;

architecture grhrptqc of wja is
  signal vuamycoknv : time;
  signal gdgxwq : std_logic_vector(1 to 1);
  signal irw : boolean_vector(1 downto 4);
  signal ioshinj : time;
  signal vhxjs : time;
  signal srn : std_logic_vector(1 to 1);
  signal djedphuwc : time;
  signal lhtlmkbo : std_logic_vector(1 to 1);
  signal fygowjfbcr : boolean_vector(1 downto 4);
begin
  xdqn : entity work.nweegqw
    port map (ffcb => fygowjfbcr, nsvr => lhtlmkbo, wf => djedphuwc);
  t : entity work.nweegqw
    port map (ffcb => fygowjfbcr, nsvr => srn, wf => vhxjs);
  rf : entity work.nweegqw
    port map (ffcb => fygowjfbcr, nsvr => srn, wf => ioshinj);
  vaewomg : entity work.nweegqw
    port map (ffcb => irw, nsvr => gdgxwq, wf => vuamycoknv);
  
  -- Single-driven assignments
  fygowjfbcr <= fygowjfbcr;
  irw <= fygowjfbcr;
  kxyskf <= 3042.4;
  hyfg <= hyfg;
  
  -- Multi-driven assignments
  lhtlmkbo <= gdgxwq;
  srn <= srn;
end grhrptqc;



-- Seed after: 17156691580581630005,9127757137519758991
