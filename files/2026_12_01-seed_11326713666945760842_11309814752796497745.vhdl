-- Seed: 11326713666945760842,11309814752796497745

entity vvyefja is
  port (b : buffer integer; rgmjtihhv : in real_vector(0 to 1));
end vvyefja;

architecture apjq of vvyefja is
  
begin
  
end apjq;

entity edxkszrbm is
  port (wgzva : out integer; qdsn : out time; gk : in bit_vector(2 to 2); zreni : in real);
end edxkszrbm;

architecture v of edxkszrbm is
  signal yoafdb : real_vector(0 to 1);
  signal qjin : real_vector(0 to 1);
  signal txohdsfn : integer;
begin
  ql : entity work.vvyefja
    port map (b => txohdsfn, rgmjtihhv => qjin);
  yjbf : entity work.vvyefja
    port map (b => wgzva, rgmjtihhv => yoafdb);
  
  -- Single-driven assignments
  yoafdb <= qjin;
  qjin <= qjin;
  qdsn <= 2#1_1_0.1_0# ms;
end v;



-- Seed after: 11430891540452108127,11309814752796497745
