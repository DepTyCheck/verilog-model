-- Seed: 11769780645746302004,10066901863146277547

entity bajj is
  port (wszujcso : out time; nhmpawt : in character; wzyxs : out time);
end bajj;

architecture pz of bajj is
  
begin
  -- Single-driven assignments
  wzyxs <= 0 sec;
  wszujcso <= wzyxs;
end pz;

entity pn is
  port (tnapyvk : buffer character);
end pn;

architecture bjbd of pn is
  signal ifwavbfel : time;
  signal ycxjihdmtf : character;
  signal uuddnkxbu : time;
  signal tprzjkrru : time;
  signal rdvndd : character;
  signal xihbg : time;
  signal kgaxruc : time;
  signal pc : time;
begin
  jmdeulmmb : entity work.bajj
    port map (wszujcso => pc, nhmpawt => tnapyvk, wzyxs => kgaxruc);
  epadrtmsu : entity work.bajj
    port map (wszujcso => xihbg, nhmpawt => rdvndd, wzyxs => tprzjkrru);
  ljzqnjnb : entity work.bajj
    port map (wszujcso => uuddnkxbu, nhmpawt => ycxjihdmtf, wzyxs => ifwavbfel);
  
  -- Single-driven assignments
  tnapyvk <= tnapyvk;
  ycxjihdmtf <= 'g';
  rdvndd <= rdvndd;
end bjbd;

entity zyvoafpa is
  port (geha : inout boolean; wq : out real_vector(0 to 3));
end zyvoafpa;

architecture iyrphnwmc of zyvoafpa is
  
begin
  -- Single-driven assignments
  wq <= (16#5_D_0_7_2.91#, 2#011.010#, 342.42, 8#6_2_4.124#);
end iyrphnwmc;



-- Seed after: 18333716182672988159,10066901863146277547
