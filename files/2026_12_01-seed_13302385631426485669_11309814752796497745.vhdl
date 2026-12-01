-- Seed: 13302385631426485669,11309814752796497745

entity ua is
  port (cpowime : linkage boolean_vector(1 downto 0); aavxdtatk : inout time; tkfewmxj : buffer severity_level; xyztvqao : inout boolean);
end ua;

architecture jtnvgi of ua is
  
begin
  
end jtnvgi;

entity zzfeq is
  port (qkyjat : inout time);
end zzfeq;

architecture wmrrewwx of zzfeq is
  
begin
  -- Single-driven assignments
  qkyjat <= 1 hr;
end wmrrewwx;

entity dy is
  port (uxprzqby : inout boolean_vector(1 to 4));
end dy;

architecture dld of dy is
  signal dcegbkupx : boolean;
  signal fnufr : severity_level;
  signal kqac : time;
  signal hozlmndfc : boolean_vector(1 downto 0);
  signal vlzq : boolean;
  signal wzwwt : severity_level;
  signal eenzsp : time;
  signal lnefhkq : boolean_vector(1 downto 0);
  signal givljgzv : boolean;
  signal wh : severity_level;
  signal reqkaqmf : time;
  signal df : boolean_vector(1 downto 0);
  signal elnsiqaewc : time;
begin
  cpbuned : entity work.zzfeq
    port map (qkyjat => elnsiqaewc);
  buinn : entity work.ua
    port map (cpowime => df, aavxdtatk => reqkaqmf, tkfewmxj => wh, xyztvqao => givljgzv);
  zy : entity work.ua
    port map (cpowime => lnefhkq, aavxdtatk => eenzsp, tkfewmxj => wzwwt, xyztvqao => vlzq);
  gn : entity work.ua
    port map (cpowime => hozlmndfc, aavxdtatk => kqac, tkfewmxj => fnufr, xyztvqao => dcegbkupx);
  
  -- Single-driven assignments
  uxprzqby <= (TRUE, FALSE, FALSE, TRUE);
end dld;

entity l is
  port (tkf : out integer; z : in integer; tozpvxi : in integer; p : inout integer);
end l;

architecture vrmsvjzhnr of l is
  signal o : boolean_vector(1 to 4);
begin
  df : entity work.dy
    port map (uxprzqby => o);
  
  -- Single-driven assignments
  p <= 16#D620#;
end vrmsvjzhnr;



-- Seed after: 1993906048892852616,11309814752796497745
