-- Seed: 3619684452260625340,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity novx is
  port (ijz : in std_logic_vector(1 downto 2); cld : out real_vector(0 downto 3); bbeghtl : buffer time);
end novx;

architecture hqovt of novx is
  
begin
  
end hqovt;

library ieee;
use ieee.std_logic_1164.all;

entity y is
  port (ziqa : in std_logic_vector(4 to 4); e : linkage integer; qunar : in time; uqbjvco : inout bit);
end y;

library ieee;
use ieee.std_logic_1164.all;

architecture xnc of y is
  signal wvm : time;
  signal b : real_vector(0 downto 3);
  signal tdti : time;
  signal qbbwotbom : real_vector(0 downto 3);
  signal mf : time;
  signal hvvvyny : real_vector(0 downto 3);
  signal syvcke : std_logic_vector(1 downto 2);
begin
  nfo : entity work.novx
    port map (ijz => syvcke, cld => hvvvyny, bbeghtl => mf);
  lfxfsxbyj : entity work.novx
    port map (ijz => syvcke, cld => qbbwotbom, bbeghtl => tdti);
  hrdbbvp : entity work.novx
    port map (ijz => syvcke, cld => b, bbeghtl => wvm);
  
  -- Single-driven assignments
  uqbjvco <= uqbjvco;
  
  -- Multi-driven assignments
  syvcke <= (others => '0');
end xnc;

entity letmhv is
  port (gkdcjht : buffer real_vector(1 downto 0));
end letmhv;

library ieee;
use ieee.std_logic_1164.all;

architecture dwuza of letmhv is
  signal hcruul : bit;
  signal n : integer;
  signal hnqy : std_logic_vector(4 to 4);
  signal libxy : time;
  signal ldtlw : real_vector(0 downto 3);
  signal htnvi : time;
  signal euvtkzcg : real_vector(0 downto 3);
  signal nznkk : std_logic_vector(1 downto 2);
begin
  rrgddst : entity work.novx
    port map (ijz => nznkk, cld => euvtkzcg, bbeghtl => htnvi);
  fi : entity work.novx
    port map (ijz => nznkk, cld => ldtlw, bbeghtl => libxy);
  thwcqm : entity work.y
    port map (ziqa => hnqy, e => n, qunar => htnvi, uqbjvco => hcruul);
  
  -- Single-driven assignments
  gkdcjht <= (8#415.7_7#, 23201.0_0_0);
  
  -- Multi-driven assignments
  nznkk <= nznkk;
  hnqy <= hnqy;
end dwuza;



-- Seed after: 1503016036259890487,15087613411792430773
