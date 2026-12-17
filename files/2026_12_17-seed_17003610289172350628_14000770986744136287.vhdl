-- Seed: 17003610289172350628,14000770986744136287

entity olxe is
  port (wn : buffer real; nzralgrl : buffer integer_vector(2 downto 4));
end olxe;

architecture vtm of olxe is
  
begin
  -- Single-driven assignments
  nzralgrl <= nzralgrl;
  wn <= 30.10;
end vtm;

entity fr is
  port (qmxkiva : in time; ar : out integer_vector(1 to 1); vvtmdjkwnq : inout real; xny : inout boolean);
end fr;

architecture dqrnu of fr is
  signal bubxendtz : integer_vector(2 downto 4);
  signal jzb : integer_vector(2 downto 4);
  signal u : real;
  signal imgvaksp : integer_vector(2 downto 4);
  signal eajrhym : real;
begin
  a : entity work.olxe
    port map (wn => eajrhym, nzralgrl => imgvaksp);
  ydepbo : entity work.olxe
    port map (wn => u, nzralgrl => jzb);
  ldxjpirsy : entity work.olxe
    port map (wn => vvtmdjkwnq, nzralgrl => bubxendtz);
end dqrnu;

library ieee;
use ieee.std_logic_1164.all;

entity lbil is
  port (jxg : buffer time; opsypbvb : in integer; c : in std_logic_vector(3 downto 1); vramzhrfcs : inout std_logic_vector(3 to 0));
end lbil;

architecture nkhxzuj of lbil is
  signal evmym : integer_vector(2 downto 4);
  signal mamwlr : real;
  signal zxlllwitiq : integer_vector(2 downto 4);
  signal rftnvuway : real;
  signal isi : integer_vector(2 downto 4);
  signal eiymaddejc : real;
begin
  yyhmxq : entity work.olxe
    port map (wn => eiymaddejc, nzralgrl => isi);
  jyoktlpfcc : entity work.olxe
    port map (wn => rftnvuway, nzralgrl => zxlllwitiq);
  fmhheefg : entity work.olxe
    port map (wn => mamwlr, nzralgrl => evmym);
  
  -- Single-driven assignments
  jxg <= jxg;
  
  -- Multi-driven assignments
  vramzhrfcs <= "";
  vramzhrfcs <= vramzhrfcs;
end nkhxzuj;

entity rnmlqspbup is
  port (b : out time);
end rnmlqspbup;

architecture bxbdxzpjox of rnmlqspbup is
  signal ejhqo : boolean;
  signal zhmmv : real;
  signal sj : integer_vector(1 to 1);
  signal byhvzwiryk : boolean;
  signal rfllinwhhn : real;
  signal hculmmmdym : integer_vector(1 to 1);
  signal bhktkq : integer_vector(2 downto 4);
  signal w : real;
begin
  kjhpigeva : entity work.olxe
    port map (wn => w, nzralgrl => bhktkq);
  sliffcjzz : entity work.fr
    port map (qmxkiva => b, ar => hculmmmdym, vvtmdjkwnq => rfllinwhhn, xny => byhvzwiryk);
  yqbv : entity work.fr
    port map (qmxkiva => b, ar => sj, vvtmdjkwnq => zhmmv, xny => ejhqo);
  
  -- Single-driven assignments
  b <= 2#00001.1_0_0# ns;
end bxbdxzpjox;



-- Seed after: 11387655621678270772,14000770986744136287
