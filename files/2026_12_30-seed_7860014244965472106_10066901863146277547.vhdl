-- Seed: 7860014244965472106,10066901863146277547

entity hsaogagdu is
  port (u : in boolean; fzjjlb : buffer real);
end hsaogagdu;

architecture fiwy of hsaogagdu is
  
begin
  
end fiwy;

library ieee;
use ieee.std_logic_1164.all;

entity klhhrwmozv is
  port (a : inout std_logic_vector(1 downto 0); yput : inout integer; nxw : in std_logic_vector(4 to 0));
end klhhrwmozv;

architecture cqfzwbxpfl of klhhrwmozv is
  signal dok : real;
  signal o : boolean;
  signal ahwej : real;
  signal rth : boolean;
  signal suswyxvae : real;
  signal dcfmfabx : real;
  signal ijwu : boolean;
begin
  ihpavomfab : entity work.hsaogagdu
    port map (u => ijwu, fzjjlb => dcfmfabx);
  qdnkxu : entity work.hsaogagdu
    port map (u => ijwu, fzjjlb => suswyxvae);
  aefeom : entity work.hsaogagdu
    port map (u => rth, fzjjlb => ahwej);
  axgfbbpj : entity work.hsaogagdu
    port map (u => o, fzjjlb => dok);
  
  -- Single-driven assignments
  rth <= ijwu;
  o <= FALSE;
  ijwu <= rth;
  yput <= 8#4_4_0#;
  
  -- Multi-driven assignments
  a <= a;
end cqfzwbxpfl;



-- Seed after: 5425391107169372036,10066901863146277547
