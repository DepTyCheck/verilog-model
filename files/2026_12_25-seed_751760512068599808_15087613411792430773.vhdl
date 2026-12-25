-- Seed: 751760512068599808,15087613411792430773

entity q is
  port (jitp : buffer real; dochj : out integer);
end q;

architecture ofnz of q is
  
begin
  -- Single-driven assignments
  dochj <= dochj;
  jitp <= 2#1_0_1.1_0_0_1_0#;
end ofnz;

library ieee;
use ieee.std_logic_1164.all;

entity ou is
  port (kouprr : buffer std_logic; xu : inout boolean_vector(4 downto 4); buftkensq : inout boolean; lfruzxt : inout time);
end ou;

architecture lw of ou is
  signal twkgpfszq : integer;
  signal qyl : real;
  signal mkkkmxe : integer;
  signal kkjwijke : real;
  signal ubjbsaotym : integer;
  signal dyhrmypgoy : real;
  signal alpd : integer;
  signal cbvhnak : real;
begin
  mv : entity work.q
    port map (jitp => cbvhnak, dochj => alpd);
  bbtfay : entity work.q
    port map (jitp => dyhrmypgoy, dochj => ubjbsaotym);
  fdsjdld : entity work.q
    port map (jitp => kkjwijke, dochj => mkkkmxe);
  sdjuz : entity work.q
    port map (jitp => qyl, dochj => twkgpfszq);
  
  -- Single-driven assignments
  buftkensq <= buftkensq;
  xu <= xu;
  lfruzxt <= lfruzxt;
  
  -- Multi-driven assignments
  kouprr <= kouprr;
  kouprr <= 'X';
  kouprr <= 'X';
  kouprr <= 'L';
end lw;



-- Seed after: 119242469736604325,15087613411792430773
