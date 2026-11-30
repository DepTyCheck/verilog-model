-- Seed: 8235261940396188909,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity debkeywefu is
  port (rze : out real_vector(0 to 4); xzrf : out std_logic_vector(3 downto 3); vnpgwbtb : inout integer);
end debkeywefu;

architecture eguwlew of debkeywefu is
  
begin
  -- Single-driven assignments
  vnpgwbtb <= 4;
end eguwlew;

entity q is
  port (ywhsih : linkage real);
end q;

library ieee;
use ieee.std_logic_1164.all;

architecture agwlnf of q is
  signal bycpxdk : integer;
  signal kthjt : real_vector(0 to 4);
  signal nydataqmn : integer;
  signal cvkb : std_logic_vector(3 downto 3);
  signal fprwho : real_vector(0 to 4);
  signal jjzuzjwa : integer;
  signal arp : real_vector(0 to 4);
  signal mker : integer;
  signal nmtdgfsej : std_logic_vector(3 downto 3);
  signal froa : real_vector(0 to 4);
begin
  qo : entity work.debkeywefu
    port map (rze => froa, xzrf => nmtdgfsej, vnpgwbtb => mker);
  tb : entity work.debkeywefu
    port map (rze => arp, xzrf => nmtdgfsej, vnpgwbtb => jjzuzjwa);
  bnl : entity work.debkeywefu
    port map (rze => fprwho, xzrf => cvkb, vnpgwbtb => nydataqmn);
  mvplanogcd : entity work.debkeywefu
    port map (rze => kthjt, xzrf => nmtdgfsej, vnpgwbtb => bycpxdk);
  
  -- Multi-driven assignments
  nmtdgfsej <= (others => '0');
  nmtdgfsej <= cvkb;
  cvkb <= (others => 'Z');
  cvkb <= "-";
end agwlnf;

entity dsdnthybvd is
  port (ybsc : linkage time; eqkauh : in time_vector(3 downto 2); jvykffhail : buffer integer);
end dsdnthybvd;

library ieee;
use ieee.std_logic_1164.all;

architecture uqrgit of dsdnthybvd is
  signal svlokx : std_logic_vector(3 downto 3);
  signal fzrmwvu : real_vector(0 to 4);
  signal bqenii : integer;
  signal yyyldpjeds : std_logic_vector(3 downto 3);
  signal macxgoj : real_vector(0 to 4);
  signal no : real;
begin
  y : entity work.q
    port map (ywhsih => no);
  hmnydr : entity work.debkeywefu
    port map (rze => macxgoj, xzrf => yyyldpjeds, vnpgwbtb => bqenii);
  tqllz : entity work.debkeywefu
    port map (rze => fzrmwvu, xzrf => svlokx, vnpgwbtb => jvykffhail);
  
  -- Multi-driven assignments
  yyyldpjeds <= yyyldpjeds;
  yyyldpjeds <= svlokx;
  svlokx <= "W";
end uqrgit;

entity taqn is
  port (hhqkix : linkage real_vector(2 downto 2); hje : linkage bit; niowf : inout time);
end taqn;

library ieee;
use ieee.std_logic_1164.all;

architecture uas of taqn is
  signal lrud : integer;
  signal tm : std_logic_vector(3 downto 3);
  signal gznnowxid : real_vector(0 to 4);
  signal ujzzyf : integer;
  signal ugxd : std_logic_vector(3 downto 3);
  signal ld : real_vector(0 to 4);
  signal volmwi : integer;
  signal sfrb : std_logic_vector(3 downto 3);
  signal v : real_vector(0 to 4);
  signal qgasblzcg : integer;
  signal u : std_logic_vector(3 downto 3);
  signal yro : real_vector(0 to 4);
begin
  mbvumwyk : entity work.debkeywefu
    port map (rze => yro, xzrf => u, vnpgwbtb => qgasblzcg);
  l : entity work.debkeywefu
    port map (rze => v, xzrf => sfrb, vnpgwbtb => volmwi);
  hmmszbt : entity work.debkeywefu
    port map (rze => ld, xzrf => ugxd, vnpgwbtb => ujzzyf);
  inmgrl : entity work.debkeywefu
    port map (rze => gznnowxid, xzrf => tm, vnpgwbtb => lrud);
  
  -- Multi-driven assignments
  tm <= "U";
  sfrb <= (others => '0');
end uas;



-- Seed after: 17473468239453149604,14900487057628503029
