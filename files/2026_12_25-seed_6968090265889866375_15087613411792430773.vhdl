-- Seed: 6968090265889866375,15087613411792430773

entity r is
  port (rvseprhn : out integer; hghrb : out bit; iylg : linkage boolean_vector(1 downto 1); ocousida : linkage time);
end r;

architecture druwrzvs of r is
  
begin
  -- Single-driven assignments
  rvseprhn <= rvseprhn;
  hghrb <= '0';
end druwrzvs;

library ieee;
use ieee.std_logic_1164.all;

entity swoqts is
  port (knjx : out std_logic; cvrnhymnjd : in bit_vector(4 downto 4));
end swoqts;

architecture fpeugkte of swoqts is
  signal oxhi : time;
  signal ekcdqy : boolean_vector(1 downto 1);
  signal ilvzxtegrw : bit;
  signal egzxqzcph : integer;
begin
  gfttguhw : entity work.r
    port map (rvseprhn => egzxqzcph, hghrb => ilvzxtegrw, iylg => ekcdqy, ocousida => oxhi);
  
  -- Multi-driven assignments
  knjx <= 'X';
end fpeugkte;

entity ic is
  port (tz : in real; pn : in time);
end ic;

architecture mvsfrbyhhn of ic is
  signal rdc : time;
  signal ynadaqzbr : boolean_vector(1 downto 1);
  signal xvrnieuvg : bit;
  signal qr : integer;
  signal cldcvwel : time;
  signal vaatqle : boolean_vector(1 downto 1);
  signal wuhrudka : bit;
  signal enthnoi : integer;
  signal xvyor : time;
  signal kdudvvgysx : boolean_vector(1 downto 1);
  signal gqv : bit;
  signal yx : integer;
begin
  oy : entity work.r
    port map (rvseprhn => yx, hghrb => gqv, iylg => kdudvvgysx, ocousida => xvyor);
  gjeevawfr : entity work.r
    port map (rvseprhn => enthnoi, hghrb => wuhrudka, iylg => vaatqle, ocousida => cldcvwel);
  duhxjsa : entity work.r
    port map (rvseprhn => qr, hghrb => xvrnieuvg, iylg => ynadaqzbr, ocousida => rdc);
end mvsfrbyhhn;

library ieee;
use ieee.std_logic_1164.all;

entity iwln is
  port (kopb : buffer bit_vector(1 to 0); wosedfds : in time; kzfpewlf : buffer std_logic);
end iwln;

architecture zrgk of iwln is
  signal imddblbbqm : time;
  signal cvymvfgoo : real;
  signal vgjt : bit_vector(4 downto 4);
begin
  slzgrsaewu : entity work.swoqts
    port map (knjx => kzfpewlf, cvrnhymnjd => vgjt);
  irlsaicmws : entity work.ic
    port map (tz => cvymvfgoo, pn => imddblbbqm);
  fpok : entity work.ic
    port map (tz => cvymvfgoo, pn => wosedfds);
  
  -- Multi-driven assignments
  kzfpewlf <= kzfpewlf;
  kzfpewlf <= '0';
  kzfpewlf <= kzfpewlf;
end zrgk;



-- Seed after: 9346930511489126457,15087613411792430773
