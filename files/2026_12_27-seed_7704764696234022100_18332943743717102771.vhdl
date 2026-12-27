-- Seed: 7704764696234022100,18332943743717102771

entity afdfl is
  port (nwyenr : out time; fzis : buffer real_vector(4 to 1); fdmy : in boolean_vector(4 downto 1));
end afdfl;

architecture qosoewc of afdfl is
  
begin
  -- Single-driven assignments
  fzis <= (others => 0.0);
  nwyenr <= nwyenr;
end qosoewc;

library ieee;
use ieee.std_logic_1164.all;

entity vtdrl is
  port (ugecj : in boolean; h : out std_logic; og : out std_logic);
end vtdrl;

architecture xunpqv of vtdrl is
  
begin
  -- Multi-driven assignments
  h <= 'X';
  og <= '-';
end xunpqv;

entity mmdzdzztb is
  port (qolzbkdxo : in integer_vector(4 downto 3); txo : inout boolean);
end mmdzdzztb;

architecture zrfoqgs of mmdzdzztb is
  signal lqzeyffo : boolean_vector(4 downto 1);
  signal kahcc : real_vector(4 to 1);
  signal jpecjoeth : time;
  signal f : boolean_vector(4 downto 1);
  signal rhlvnhuuwb : real_vector(4 to 1);
  signal zwbzlp : time;
  signal dtqgxutqja : real_vector(4 to 1);
  signal ouszaj : time;
  signal jdhxo : boolean_vector(4 downto 1);
  signal rt : real_vector(4 to 1);
  signal pyqryyrmny : time;
begin
  sgcoyhajnl : entity work.afdfl
    port map (nwyenr => pyqryyrmny, fzis => rt, fdmy => jdhxo);
  rbvkj : entity work.afdfl
    port map (nwyenr => ouszaj, fzis => dtqgxutqja, fdmy => jdhxo);
  xwumq : entity work.afdfl
    port map (nwyenr => zwbzlp, fzis => rhlvnhuuwb, fdmy => f);
  d : entity work.afdfl
    port map (nwyenr => jpecjoeth, fzis => kahcc, fdmy => lqzeyffo);
  
  -- Single-driven assignments
  txo <= txo;
  lqzeyffo <= jdhxo;
  jdhxo <= (FALSE, FALSE, TRUE, FALSE);
  f <= (TRUE, TRUE, TRUE, TRUE);
end zrfoqgs;



-- Seed after: 6191602453810263323,18332943743717102771
