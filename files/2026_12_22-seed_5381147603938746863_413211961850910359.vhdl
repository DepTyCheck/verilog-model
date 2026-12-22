-- Seed: 5381147603938746863,413211961850910359

entity rimvargonr is
  port (wpuojupy : out integer; iaicsfby : linkage time);
end rimvargonr;

architecture lqhtcf of rimvargonr is
  
begin
  -- Single-driven assignments
  wpuojupy <= 1_0_1_2;
end lqhtcf;

library ieee;
use ieee.std_logic_1164.all;

entity nemna is
  port (skzrko : out std_logic; xrjpldvgt : linkage std_logic; yamddz : out std_logic_vector(3 to 4); blnejof : in integer);
end nemna;

architecture s of nemna is
  signal gmeymgf : time;
  signal pqniemmui : integer;
  signal jaegvrfeyn : time;
  signal amf : integer;
begin
  erbwp : entity work.rimvargonr
    port map (wpuojupy => amf, iaicsfby => jaegvrfeyn);
  lnreofptkp : entity work.rimvargonr
    port map (wpuojupy => pqniemmui, iaicsfby => gmeymgf);
  
  -- Multi-driven assignments
  yamddz <= ('U', '0');
  yamddz <= yamddz;
end s;

entity ezmglbe is
  port (wjkrxjj : inout time; iwdgbatitw : in real);
end ezmglbe;

library ieee;
use ieee.std_logic_1164.all;

architecture lslo of ezmglbe is
  signal hefkt : std_logic_vector(3 to 4);
  signal kixzbeqp : std_logic;
  signal arpihho : integer;
begin
  eytynopkpe : entity work.rimvargonr
    port map (wpuojupy => arpihho, iaicsfby => wjkrxjj);
  frz : entity work.nemna
    port map (skzrko => kixzbeqp, xrjpldvgt => kixzbeqp, yamddz => hefkt, blnejof => arpihho);
  
  -- Multi-driven assignments
  hefkt <= "XW";
  kixzbeqp <= 'X';
  hefkt <= ('W', '0');
  kixzbeqp <= kixzbeqp;
end lslo;

entity gzxhxun is
  port (gvqrtj : inout integer);
end gzxhxun;

library ieee;
use ieee.std_logic_1164.all;

architecture iykjhly of gzxhxun is
  signal tmyhcx : std_logic_vector(3 to 4);
  signal tzlskyei : std_logic;
  signal eyfkuxp : time;
begin
  dwanypvk : entity work.rimvargonr
    port map (wpuojupy => gvqrtj, iaicsfby => eyfkuxp);
  v : entity work.nemna
    port map (skzrko => tzlskyei, xrjpldvgt => tzlskyei, yamddz => tmyhcx, blnejof => gvqrtj);
end iykjhly;



-- Seed after: 3053149749259135251,413211961850910359
