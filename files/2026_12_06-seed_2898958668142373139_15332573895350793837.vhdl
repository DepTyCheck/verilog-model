-- Seed: 2898958668142373139,15332573895350793837

entity sjhlyfr is
  port (zrl : buffer string(1 downto 4));
end sjhlyfr;

architecture trakkvoa of sjhlyfr is
  
begin
  
end trakkvoa;

entity m is
  port (cmqdjznl : linkage integer_vector(3 downto 3));
end m;

architecture ddixn of m is
  signal oimti : string(1 downto 4);
  signal x : string(1 downto 4);
  signal uoomyj : string(1 downto 4);
begin
  quqxdv : entity work.sjhlyfr
    port map (zrl => uoomyj);
  romapx : entity work.sjhlyfr
    port map (zrl => x);
  kge : entity work.sjhlyfr
    port map (zrl => oimti);
end ddixn;

entity pwhizotv is
  port (vyqicygwyq : out boolean);
end pwhizotv;

architecture yigqtch of pwhizotv is
  signal ffpmty : string(1 downto 4);
  signal e : string(1 downto 4);
  signal sroh : integer_vector(3 downto 3);
begin
  drozudssii : entity work.m
    port map (cmqdjznl => sroh);
  ooa : entity work.sjhlyfr
    port map (zrl => e);
  enbf : entity work.sjhlyfr
    port map (zrl => ffpmty);
  
  -- Single-driven assignments
  vyqicygwyq <= FALSE;
end yigqtch;

entity oybhrxl is
  port (hsppovi : inout real; ijkbyrn : in time_vector(2 downto 0); pjmdx : buffer real; nqmvnvtfb : linkage time);
end oybhrxl;

architecture goqtiz of oybhrxl is
  signal pzjqcktn : string(1 downto 4);
  signal fiqww : string(1 downto 4);
  signal qp : integer_vector(3 downto 3);
begin
  pk : entity work.m
    port map (cmqdjznl => qp);
  zmdxia : entity work.sjhlyfr
    port map (zrl => fiqww);
  hlytvo : entity work.sjhlyfr
    port map (zrl => pzjqcktn);
  
  -- Single-driven assignments
  pjmdx <= 8#5.7_2_6#;
  hsppovi <= pjmdx;
end goqtiz;



-- Seed after: 10823667786087221955,15332573895350793837
