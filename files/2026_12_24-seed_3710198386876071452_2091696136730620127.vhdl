-- Seed: 3710198386876071452,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity bdxelub is
  port (ab : out std_logic_vector(0 downto 2); pldq : in time; lybjmsouw : out std_logic_vector(1 downto 4));
end bdxelub;

architecture bifammn of bdxelub is
  
begin
  -- Multi-driven assignments
  ab <= "";
  ab <= lybjmsouw;
end bifammn;

library ieee;
use ieee.std_logic_1164.all;

entity asmkcocnf is
  port (dfddn : out real; klsgepsn : inout real; pdfdq : in std_logic_vector(4 downto 3));
end asmkcocnf;

architecture iuyhywgr of asmkcocnf is
  
begin
  -- Single-driven assignments
  klsgepsn <= 43.124;
  dfddn <= klsgepsn;
end iuyhywgr;

library ieee;
use ieee.std_logic_1164.all;

entity ruai is
  port (vzt : inout real; sllxdwut : buffer std_logic_vector(3 downto 1));
end ruai;

library ieee;
use ieee.std_logic_1164.all;

architecture lhnxftavv of ruai is
  signal fhlrk : std_logic_vector(1 downto 4);
  signal d : time;
  signal ficahscav : std_logic_vector(0 downto 2);
  signal vzejext : std_logic_vector(4 downto 3);
  signal lvrnqt : real;
  signal pf : time;
  signal dhpbyaf : std_logic_vector(1 downto 4);
begin
  lcxz : entity work.bdxelub
    port map (ab => dhpbyaf, pldq => pf, lybjmsouw => dhpbyaf);
  tzgp : entity work.asmkcocnf
    port map (dfddn => lvrnqt, klsgepsn => vzt, pdfdq => vzejext);
  sia : entity work.bdxelub
    port map (ab => ficahscav, pldq => d, lybjmsouw => fhlrk);
  
  -- Multi-driven assignments
  sllxdwut <= sllxdwut;
end lhnxftavv;



-- Seed after: 12010819107315479742,2091696136730620127
