#ifndef ACTOR_TEMPLATES_H
#define ACTOR_TEMPLATES_H

#ifndef SIMULATE_WORKLOAD
#if defined(ACTOR_WORKLOAD) && ACTOR_WORKLOAD > 0
static inline void simulate_workload(void) {
    volatile double acc = 1.0;
    for (int i = 0; i < ACTOR_WORKLOAD; i++) {
        acc = acc * 1.00001 + 0.0001;
    }
    __asm__ __volatile__("" : "+r"(acc)::"memory");
}
#define SIMULATE_WORKLOAD() simulate_workload()
#else
#define SIMULATE_WORKLOAD() ((void)0)
#endif
#endif

#define READ_INPUT(Type, Channel, Array, Rate)                                 \
    for (int sdf_i = 0; sdf_i < (Rate); ++sdf_i)                               \
        Type##buf##_read((Channel), &(Array)[sdf_i]);

#define WRITE_OUTPUT(Type, Channel, Array, Rate)                               \
    for (int sdf_i = 0; sdf_i < (Rate); ++sdf_i)                               \
        Type##buf##_write((Channel), (Array)[sdf_i]);

#define DEFINE_ACTOR_11(Name, InType1, OutType1)                               \
    static void Name##_actor11SDF(                                             \
        int consum1, int prod1, InType1##buf_buffer *ch_in1,                   \
        OutType1##buf_buffer *ch_out1, void (*f)(InType1 *, OutType1 *)) {     \
        InType1 input1[consum1];                                               \
        OutType1 output1[prod1];                                               \
        READ_INPUT(InType1, ch_in1, input1, consum1);                          \
        SIMULATE_WORKLOAD();                                                   \
        f(input1, output1);                                                    \
        WRITE_OUTPUT(OutType1, ch_out1, output1, prod1);                       \
    }

#define DEFINE_ACTOR_12(Name, InType1, OutType1, OutType2)                     \
    static void Name##_actor12SDF(                                             \
        int consum1, int prod1, int prod2, InType1##buf_buffer *ch_in1,        \
        OutType1##buf_buffer *ch_out1, OutType2##buf_buffer *ch_out2,          \
        void (*f)(InType1 *, OutType1 *, OutType2 *)) {                        \
        InType1 input1[consum1];                                               \
        OutType1 output1[prod1];                                               \
        OutType2 output2[prod2];                                               \
        READ_INPUT(InType1, ch_in1, input1, consum1);                          \
        SIMULATE_WORKLOAD();                                                   \
        f(input1, output1, output2);                                           \
        WRITE_OUTPUT(OutType1, ch_out1, output1, prod1);                       \
        WRITE_OUTPUT(OutType2, ch_out2, output2, prod2);                       \
    }

#define DEFINE_ACTOR_13(Name, InType1, OutType1, OutType2, OutType3)           \
    static void Name##_actor13SDF(                                             \
        int consum1, int prod1, int prod2, int prod3,                          \
        InType1##buf_buffer *ch_in1, OutType1##buf_buffer *ch_out1,            \
        OutType2##buf_buffer *ch_out2, OutType3##buf_buffer *ch_out3,          \
        void (*f)(InType1 *, OutType1 *, OutType2 *, OutType3 *)) {            \
        InType1 input1[consum1];                                               \
        OutType1 output1[prod1];                                               \
        OutType2 output2[prod2];                                               \
        OutType3 output3[prod3];                                               \
        READ_INPUT(InType1, ch_in1, input1, consum1);                          \
        SIMULATE_WORKLOAD();                                                   \
        f(input1, output1, output2, output3);                                  \
        WRITE_OUTPUT(OutType1, ch_out1, output1, prod1);                       \
        WRITE_OUTPUT(OutType2, ch_out2, output2, prod2);                       \
        WRITE_OUTPUT(OutType3, ch_out3, output3, prod3);                       \
    }

#define DEFINE_ACTOR_14(Name, InType1, OutType1, OutType2, OutType3, OutType4) \
    static void Name##_actor14SDF(                                             \
        int consum1, int prod1, int prod2, int prod3, int prod4,               \
        InType1##buf_buffer *ch_in1, OutType1##buf_buffer *ch_out1,            \
        OutType2##buf_buffer *ch_out2, OutType3##buf_buffer *ch_out3,          \
        OutType4##buf_buffer *ch_out4,                                         \
        void (*f)(InType1 *, OutType1 *, OutType2 *, OutType3 *,               \
                  OutType4 *)) {                                               \
        InType1 input1[consum1];                                               \
        OutType1 output1[prod1];                                               \
        OutType2 output2[prod2];                                               \
        OutType3 output3[prod3];                                               \
        OutType4 output4[prod4];                                               \
        READ_INPUT(InType1, ch_in1, input1, consum1);                          \
        SIMULATE_WORKLOAD();                                                   \
        f(input1, output1, output2, output3, output4);                         \
        WRITE_OUTPUT(OutType1, ch_out1, output1, prod1);                       \
        WRITE_OUTPUT(OutType2, ch_out2, output2, prod2);                       \
        WRITE_OUTPUT(OutType3, ch_out3, output3, prod3);                       \
        WRITE_OUTPUT(OutType4, ch_out4, output4, prod4);                       \
    }

#define DEFINE_ACTOR_21(Name, InType1, InType2, OutType1)                      \
    static void Name##_actor21SDF(                                             \
        int consum1, int consum2, int prod1, InType1##buf_buffer *ch_in1,      \
        InType2##buf_buffer *ch_in2, OutType1##buf_buffer *ch_out1,            \
        void (*f)(InType1 *, InType2 *, OutType1 *)) {                         \
        InType1 input1[consum1];                                               \
        InType2 input2[consum2];                                               \
        OutType1 output1[prod1];                                               \
        READ_INPUT(InType1, ch_in1, input1, consum1);                          \
        READ_INPUT(InType2, ch_in2, input2, consum2);                          \
        SIMULATE_WORKLOAD();                                                   \
        f(input1, input2, output1);                                            \
        WRITE_OUTPUT(OutType1, ch_out1, output1, prod1);                       \
    }

#define DEFINE_ACTOR_22(Name, InType1, InType2, OutType1, OutType2)            \
    static void Name##_actor22SDF(                                             \
        int consum1, int consum2, int prod1, int prod2,                        \
        InType1##buf_buffer *ch_in1, InType2##buf_buffer *ch_in2,              \
        OutType1##buf_buffer *ch_out1, OutType2##buf_buffer *ch_out2,          \
        void (*f)(InType1 *, InType2 *, OutType1 *, OutType2 *)) {             \
        InType1 input1[consum1];                                               \
        InType2 input2[consum2];                                               \
        OutType1 output1[prod1];                                               \
        OutType2 output2[prod2];                                               \
        READ_INPUT(InType1, ch_in1, input1, consum1);                          \
        READ_INPUT(InType2, ch_in2, input2, consum2);                          \
        SIMULATE_WORKLOAD();                                                   \
        f(input1, input2, output1, output2);                                   \
        WRITE_OUTPUT(OutType1, ch_out1, output1, prod1);                       \
        WRITE_OUTPUT(OutType2, ch_out2, output2, prod2);                       \
    }

#define DEFINE_ACTOR_23(Name, InType1, InType2, OutType1, OutType2, OutType3)  \
    static void Name##_actor23SDF(                                             \
        int consum1, int consum2, int prod1, int prod2, int prod3,             \
        InType1##buf_buffer *ch_in1, InType2##buf_buffer *ch_in2,              \
        OutType1##buf_buffer *ch_out1, OutType2##buf_buffer *ch_out2,          \
        OutType3##buf_buffer *ch_out3,                                         \
        void (*f)(InType1 *, InType2 *, OutType1 *, OutType2 *, OutType3 *)) { \
        InType1 input1[consum1];                                               \
        InType2 input2[consum2];                                               \
        OutType1 output1[prod1];                                               \
        OutType2 output2[prod2];                                               \
        OutType3 output3[prod3];                                               \
        READ_INPUT(InType1, ch_in1, input1, consum1);                          \
        READ_INPUT(InType2, ch_in2, input2, consum2);                          \
        SIMULATE_WORKLOAD();                                                   \
        f(input1, input2, output1, output2, output3);                          \
        WRITE_OUTPUT(OutType1, ch_out1, output1, prod1);                       \
        WRITE_OUTPUT(OutType2, ch_out2, output2, prod2);                       \
        WRITE_OUTPUT(OutType3, ch_out3, output3, prod3);                       \
    }

#define DEFINE_ACTOR_24(Name, InType1, InType2, OutType1, OutType2, OutType3,  \
                        OutType4)                                              \
    static void Name##_actor24SDF(                                             \
        int consum1, int consum2, int prod1, int prod2, int prod3, int prod4,  \
        InType1##buf_buffer *ch_in1, InType2##buf_buffer *ch_in2,              \
        OutType1##buf_buffer *ch_out1, OutType2##buf_buffer *ch_out2,          \
        OutType3##buf_buffer *ch_out3, OutType4##buf_buffer *ch_out4,          \
        void (*f)(InType1 *, InType2 *, OutType1 *, OutType2 *, OutType3 *,    \
                  OutType4 *)) {                                               \
        InType1 input1[consum1];                                               \
        InType2 input2[consum2];                                               \
        OutType1 output1[prod1];                                               \
        OutType2 output2[prod2];                                               \
        OutType3 output3[prod3];                                               \
        OutType4 output4[prod4];                                               \
        READ_INPUT(InType1, ch_in1, input1, consum1);                          \
        READ_INPUT(InType2, ch_in2, input2, consum2);                          \
        SIMULATE_WORKLOAD();                                                   \
        f(input1, input2, output1, output2, output3, output4);                 \
        WRITE_OUTPUT(OutType1, ch_out1, output1, prod1);                       \
        WRITE_OUTPUT(OutType2, ch_out2, output2, prod2);                       \
        WRITE_OUTPUT(OutType3, ch_out3, output3, prod3);                       \
        WRITE_OUTPUT(OutType4, ch_out4, output4, prod4);                       \
    }

#define DEFINE_ACTOR_31(Name, InType1, InType2, InType3, OutType1)             \
    static void Name##_actor31SDF(                                             \
        int consum1, int consum2, int consum3, int prod1,                      \
        InType1##buf_buffer *ch_in1, InType2##buf_buffer *ch_in2,              \
        InType3##buf_buffer *ch_in3, OutType1##buf_buffer *ch_out1,            \
        void (*f)(InType1 *, InType2 *, InType3 *, OutType1 *)) {              \
        InType1 input1[consum1];                                               \
        InType2 input2[consum2];                                               \
        InType3 input3[consum3];                                               \
        OutType1 output1[prod1];                                               \
        READ_INPUT(InType1, ch_in1, input1, consum1);                          \
        READ_INPUT(InType2, ch_in2, input2, consum2);                          \
        READ_INPUT(InType3, ch_in3, input3, consum3);                          \
        SIMULATE_WORKLOAD();                                                   \
        f(input1, input2, input3, output1);                                    \
        WRITE_OUTPUT(OutType1, ch_out1, output1, prod1);                       \
    }

#define DEFINE_ACTOR_32(Name, InType1, InType2, InType3, OutType1, OutType2)   \
    static void Name##_actor32SDF(                                             \
        int consum1, int consum2, int consum3, int prod1, int prod2,           \
        InType1##buf_buffer *ch_in1, InType2##buf_buffer *ch_in2,              \
        InType3##buf_buffer *ch_in3, OutType1##buf_buffer *ch_out1,            \
        OutType2##buf_buffer *ch_out2,                                         \
        void (*f)(InType1 *, InType2 *, InType3 *, OutType1 *, OutType2 *)) {  \
        InType1 input1[consum1];                                               \
        InType2 input2[consum2];                                               \
        InType3 input3[consum3];                                               \
        OutType1 output1[prod1];                                               \
        OutType2 output2[prod2];                                               \
        READ_INPUT(InType1, ch_in1, input1, consum1);                          \
        READ_INPUT(InType2, ch_in2, input2, consum2);                          \
        READ_INPUT(InType3, ch_in3, input3, consum3);                          \
        SIMULATE_WORKLOAD();                                                   \
        f(input1, input2, input3, output1, output2);                           \
        WRITE_OUTPUT(OutType1, ch_out1, output1, prod1);                       \
        WRITE_OUTPUT(OutType2, ch_out2, output2, prod2);                       \
    }

#define DEFINE_ACTOR_33(Name, InType1, InType2, InType3, OutType1, OutType2,   \
                        OutType3)                                              \
    static void Name##_actor33SDF(                                             \
        int consum1, int consum2, int consum3, int prod1, int prod2,           \
        int prod3, InType1##buf_buffer *ch_in1, InType2##buf_buffer *ch_in2,   \
        InType3##buf_buffer *ch_in3, OutType1##buf_buffer *ch_out1,            \
        OutType2##buf_buffer *ch_out2, OutType3##buf_buffer *ch_out3,          \
        void (*f)(InType1 *, InType2 *, InType3 *, OutType1 *, OutType2 *,     \
                  OutType3 *)) {                                               \
        InType1 input1[consum1];                                               \
        InType2 input2[consum2];                                               \
        InType3 input3[consum3];                                               \
        OutType1 output1[prod1];                                               \
        OutType2 output2[prod2];                                               \
        OutType3 output3[prod3];                                               \
        READ_INPUT(InType1, ch_in1, input1, consum1);                          \
        READ_INPUT(InType2, ch_in2, input2, consum2);                          \
        READ_INPUT(InType3, ch_in3, input3, consum3);                          \
        SIMULATE_WORKLOAD();                                                   \
        f(input1, input2, input3, output1, output2, output3);                  \
        WRITE_OUTPUT(OutType1, ch_out1, output1, prod1);                       \
        WRITE_OUTPUT(OutType2, ch_out2, output2, prod2);                       \
        WRITE_OUTPUT(OutType3, ch_out3, output3, prod3);                       \
    }

#define DEFINE_ACTOR_34(Name, InType1, InType2, InType3, OutType1, OutType2,   \
                        OutType3, OutType4)                                    \
    static void Name##_actor34SDF(                                             \
        int consum1, int consum2, int consum3, int prod1, int prod2,           \
        int prod3, int prod4, InType1##buf_buffer *ch_in1,                     \
        InType2##buf_buffer *ch_in2, InType3##buf_buffer *ch_in3,              \
        OutType1##buf_buffer *ch_out1, OutType2##buf_buffer *ch_out2,          \
        OutType3##buf_buffer *ch_out3, OutType4##buf_buffer *ch_out4,          \
        void (*f)(InType1 *, InType2 *, InType3 *, OutType1 *, OutType2 *,     \
                  OutType3 *, OutType4 *)) {                                   \
        InType1 input1[consum1];                                               \
        InType2 input2[consum2];                                               \
        InType3 input3[consum3];                                               \
        OutType1 output1[prod1];                                               \
        OutType2 output2[prod2];                                               \
        OutType3 output3[prod3];                                               \
        OutType4 output4[prod4];                                               \
        READ_INPUT(InType1, ch_in1, input1, consum1);                          \
        READ_INPUT(InType2, ch_in2, input2, consum2);                          \
        READ_INPUT(InType3, ch_in3, input3, consum3);                          \
        SIMULATE_WORKLOAD();                                                   \
        f(input1, input2, input3, output1, output2, output3, output4);         \
        WRITE_OUTPUT(OutType1, ch_out1, output1, prod1);                       \
        WRITE_OUTPUT(OutType2, ch_out2, output2, prod2);                       \
        WRITE_OUTPUT(OutType3, ch_out3, output3, prod3);                       \
        WRITE_OUTPUT(OutType4, ch_out4, output4, prod4);                       \
    }

#define DEFINE_ACTOR_41(Name, InType1, InType2, InType3, InType4, OutType1)    \
    static void Name##_actor41SDF(                                             \
        int consum1, int consum2, int consum3, int consum4, int prod1,         \
        InType1##buf_buffer *ch_in1, InType2##buf_buffer *ch_in2,              \
        InType3##buf_buffer *ch_in3, InType4##buf_buffer *ch_in4,              \
        OutType1##buf_buffer *ch_out1,                                         \
        void (*f)(InType1 *, InType2 *, InType3 *, InType4 *, OutType1 *)) {   \
        InType1 input1[consum1];                                               \
        InType2 input2[consum2];                                               \
        InType3 input3[consum3];                                               \
        InType4 input4[consum4];                                               \
        OutType1 output1[prod1];                                               \
        READ_INPUT(InType1, ch_in1, input1, consum1);                          \
        READ_INPUT(InType2, ch_in2, input2, consum2);                          \
        READ_INPUT(InType3, ch_in3, input3, consum3);                          \
        READ_INPUT(InType4, ch_in4, input4, consum4);                          \
        SIMULATE_WORKLOAD();                                                   \
        f(input1, input2, input3, input4, output1);                            \
        WRITE_OUTPUT(OutType1, ch_out1, output1, prod1);                       \
    }

#define DEFINE_ACTOR_42(Name, InType1, InType2, InType3, InType4, OutType1,    \
                        OutType2)                                              \
    static void Name##_actor42SDF(                                             \
        int consum1, int consum2, int consum3, int consum4, int prod1,         \
        int prod2, InType1##buf_buffer *ch_in1, InType2##buf_buffer *ch_in2,   \
        InType3##buf_buffer *ch_in3, InType4##buf_buffer *ch_in4,              \
        OutType1##buf_buffer *ch_out1, OutType2##buf_buffer *ch_out2,          \
        void (*f)(InType1 *, InType2 *, InType3 *, InType4 *, OutType1 *,      \
                  OutType2 *)) {                                               \
        InType1 input1[consum1];                                               \
        InType2 input2[consum2];                                               \
        InType3 input3[consum3];                                               \
        InType4 input4[consum4];                                               \
        OutType1 output1[prod1];                                               \
        OutType2 output2[prod2];                                               \
        READ_INPUT(InType1, ch_in1, input1, consum1);                          \
        READ_INPUT(InType2, ch_in2, input2, consum2);                          \
        READ_INPUT(InType3, ch_in3, input3, consum3);                          \
        READ_INPUT(InType4, ch_in4, input4, consum4);                          \
        SIMULATE_WORKLOAD();                                                   \
        f(input1, input2, input3, input4, output1, output2);                   \
        WRITE_OUTPUT(OutType1, ch_out1, output1, prod1);                       \
        WRITE_OUTPUT(OutType2, ch_out2, output2, prod2);                       \
    }

#define DEFINE_ACTOR_43(Name, InType1, InType2, InType3, InType4, OutType1,    \
                        OutType2, OutType3)                                    \
    static void Name##_actor43SDF(                                             \
        int consum1, int consum2, int consum3, int consum4, int prod1,         \
        int prod2, int prod3, InType1##buf_buffer *ch_in1,                     \
        InType2##buf_buffer *ch_in2, InType3##buf_buffer *ch_in3,              \
        InType4##buf_buffer *ch_in4, OutType1##buf_buffer *ch_out1,            \
        OutType2##buf_buffer *ch_out2, OutType3##buf_buffer *ch_out3,          \
        void (*f)(InType1 *, InType2 *, InType3 *, InType4 *, OutType1 *,      \
                  OutType2 *, OutType3 *)) {                                   \
        InType1 input1[consum1];                                               \
        InType2 input2[consum2];                                               \
        InType3 input3[consum3];                                               \
        InType4 input4[consum4];                                               \
        OutType1 output1[prod1];                                               \
        OutType2 output2[prod2];                                               \
        OutType3 output3[prod3];                                               \
        READ_INPUT(InType1, ch_in1, input1, consum1);                          \
        READ_INPUT(InType2, ch_in2, input2, consum2);                          \
        READ_INPUT(InType3, ch_in3, input3, consum3);                          \
        READ_INPUT(InType4, ch_in4, input4, consum4);                          \
        SIMULATE_WORKLOAD();                                                   \
        f(input1, input2, input3, input4, output1, output2, output3);          \
        WRITE_OUTPUT(OutType1, ch_out1, output1, prod1);                       \
        WRITE_OUTPUT(OutType2, ch_out2, output2, prod2);                       \
        WRITE_OUTPUT(OutType3, ch_out3, output3, prod3);                       \
    }

#define DEFINE_ACTOR_44(Name, InType1, InType2, InType3, InType4, OutType1,    \
                        OutType2, OutType3, OutType4)                          \
    static void Name##_actor44SDF(                                             \
        int consum1, int consum2, int consum3, int consum4, int prod1,         \
        int prod2, int prod3, int prod4, InType1##buf_buffer *ch_in1,          \
        InType2##buf_buffer *ch_in2, InType3##buf_buffer *ch_in3,              \
        InType4##buf_buffer *ch_in4, OutType1##buf_buffer *ch_out1,            \
        OutType2##buf_buffer *ch_out2, OutType3##buf_buffer *ch_out3,          \
        OutType4##buf_buffer *ch_out4,                                         \
        void (*f)(InType1 *, InType2 *, InType3 *, InType4 *, OutType1 *,      \
                  OutType2 *, OutType3 *, OutType4 *)) {                       \
        InType1 input1[consum1];                                               \
        InType2 input2[consum2];                                               \
        InType3 input3[consum3];                                               \
        InType4 input4[consum4];                                               \
        OutType1 output1[prod1];                                               \
        OutType2 output2[prod2];                                               \
        OutType3 output3[prod3];                                               \
        OutType4 output4[prod4];                                               \
        READ_INPUT(InType1, ch_in1, input1, consum1);                          \
        READ_INPUT(InType2, ch_in2, input2, consum2);                          \
        READ_INPUT(InType3, ch_in3, input3, consum3);                          \
        READ_INPUT(InType4, ch_in4, input4, consum4);                          \
        SIMULATE_WORKLOAD();                                                   \
        f(input1, input2, input3, input4, output1, output2, output3, output4); \
        WRITE_OUTPUT(OutType1, ch_out1, output1, prod1);                       \
        WRITE_OUTPUT(OutType2, ch_out2, output2, prod2);                       \
        WRITE_OUTPUT(OutType3, ch_out3, output3, prod3);                       \
        WRITE_OUTPUT(OutType4, ch_out4, output4, prod4);                       \
    }

#endif
